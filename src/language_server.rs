//! The Kip language server's document lifecycle and LSP requests.
mod index;
mod reorder;
mod uri;

use std::collections::{HashMap, HashSet};
use std::fs;
use std::io;
use std::path::{Path, PathBuf};
use std::time::{Duration, Instant};

use lsp_server::{Connection, Message, Notification, Request, Response};
use serde_json::{Value, json};

use crate::engine::{BUILTIN_ROOT, Engine, ErrorKind, RecoveredSource};
use crate::formatter;
use crate::parser::ParseContext;
use crate::source::{LineIndex, Position, Span};
use crate::typecheck::{CheckUnit, Checker, TypeErrorKind};

use index::Index;
use uri::file_path as uri_path;

type ServerResult<T> = Result<T, Box<dyn std::error::Error + Send + Sync>>;
const DEBOUNCE: Duration = Duration::from_millis(70);
const CACHE_VERSION: &str = concat!("kip-rust-lsp-v5-", env!("CARGO_PKG_VERSION"));

pub fn run() -> ServerResult<()> {
    let (connection, threads) = Connection::stdio();
    connection.initialize(json!({
        "positionEncoding": "utf-16",
        "textDocumentSync": { "openClose": true, "change": 2, "save": true },
        "hoverProvider": true,
        "definitionProvider": true,
        "typeDefinitionProvider": true,
        "documentHighlightProvider": true,
        "documentFormattingProvider": true,
        "codeActionProvider": { "codeActionKinds": ["refactor.rewrite"] },
        "completionProvider": { "triggerCharacters": ["-", "'"] }
    }))?;

    let mut server = Server::new()?;
    loop {
        let message = match connection.receiver.recv_timeout(server.until_update()) {
            Ok(message) => message,
            Err(error) if error.is_timeout() => {
                server.update_due(&connection)?;
                continue;
            }
            Err(_) => break,
        };
        match message {
            Message::Request(request) => {
                if connection.handle_shutdown(&request)? {
                    break;
                }
                server.respond(&connection, request)?;
            }
            Message::Notification(notification) => {
                if notification.method == "exit" {
                    break;
                }
                server.notify(&connection, notification)?;
            }
            Message::Response(_) => (),
        }
        server.update_due(&connection)?;
    }
    // The stdio reader may still be waiting on an idle client until it closes stdin.
    drop(connection);
    drop(threads);
    Ok(())
}

struct Server {
    engine: Engine<io::Empty, io::Sink>,
    prelude_context: ParseContext,
    prelude_checker: Checker,
    prelude: Vec<crate::engine::SourceStatement>,
    standard_library: Index,
    documents: HashMap<String, Document>,
    due: HashMap<String, Instant>,
}

struct Document {
    text: String,
    lines: LineIndex,
    version: Option<i64>,
    index: Index,
    diagnostics: Vec<Value>,
    cacheable: bool,
    dependencies: HashSet<PathBuf>,
    failed_import: bool,
}

impl Document {
    fn open(text: String, version: Option<i64>) -> Self {
        Self {
            lines: LineIndex::new(&text),
            text,
            version,
            index: Index::default(),
            diagnostics: Vec::new(),
            cacheable: false,
            dependencies: HashSet::new(),
            failed_import: false,
        }
    }
}

impl Server {
    fn new() -> ServerResult<Self> {
        let mut engine = Engine::new(io::empty(), io::sink())?;
        let library = engine
            .prepare_prelude()
            .map_err(|error| io::Error::other(error.to_string()))?;
        let mut prelude_checker = Checker::default();
        let checked = library
            .iter()
            .enumerate()
            .map(|(id, unit)| {
                let id = CheckUnit::Indexed(id);
                prelude_checker.predeclare_unit(id, &unit.statement);
                prelude_checker.check_unit(id, &unit.statement).ok()
            })
            .collect::<Vec<_>>();
        let standard_library = Index::build(&library, &mut engine.names, &checked);
        Ok(Self {
            prelude_context: engine.context.clone(),
            engine,
            prelude_checker,
            prelude: library,
            standard_library,
            documents: HashMap::new(),
            due: HashMap::new(),
        })
    }

    fn until_update(&self) -> Duration {
        self.due
            .values()
            .min()
            .map_or(Duration::from_secs(60), |instant| {
                instant.saturating_duration_since(Instant::now())
            })
    }

    fn update_due(&mut self, connection: &Connection) -> ServerResult<()> {
        let now = Instant::now();
        let documents: Vec<_> = self
            .due
            .iter()
            .filter_map(|(uri, &time)| (time <= now).then_some(uri.clone()))
            .collect();
        for uri in documents {
            self.flush_pending(connection, &uri)?;
        }
        Ok(())
    }

    fn flush_pending(&mut self, connection: &Connection, uri: &str) -> ServerResult<()> {
        if self.due.remove(uri).is_some() {
            self.analyze(uri);
            self.publish(connection, uri)?;
        }
        Ok(())
    }

    fn respond(&mut self, connection: &Connection, request: Request) -> ServerResult<()> {
        let response = if request.method == "textDocument/formatting" {
            self.formatting(request)
        } else {
            self.update_due(connection)?;
            if let Some(uri) = request.params["textDocument"]["uri"].as_str() {
                self.flush_pending(connection, uri)?;
            }
            self.request(request)
        };
        connection.sender.send(response.into())?;
        Ok(())
    }

    fn notify(&mut self, connection: &Connection, notification: Notification) -> ServerResult<()> {
        let params = notification.params;
        if notification.method == "workspace/didChangeWatchedFiles" {
            if let Some(changes) = params["changes"].as_array() {
                let paths = changes
                    .iter()
                    .filter_map(|change| uri_path(change["uri"].as_str()?))
                    .map(|path| path.canonicalize().unwrap_or(path))
                    .collect();
                self.schedule_importers(&paths);
            }
            return Ok(());
        }
        let Some(uri) = params["textDocument"]["uri"].as_str() else {
            return Ok(());
        };
        match notification.method.as_str() {
            "textDocument/didOpen" => {
                if let Some(text) = params["textDocument"]["text"].as_str() {
                    let version = params["textDocument"]["version"].as_i64();
                    let mut document = Document::open(text.to_owned(), version);
                    if let Some(index) = read_cache(uri, text) {
                        document.index = index;
                        document.cacheable = true;
                    }
                    let needs_analysis = !document.cacheable;
                    self.documents.insert(uri.to_owned(), document);
                    if needs_analysis {
                        self.analyze(uri);
                    }
                    self.publish(connection, uri)?;
                }
            }
            "textDocument/didChange" => {
                if let Some(document) = self.documents.get_mut(uri)
                    && let Some(changes) = params["contentChanges"].as_array()
                {
                    document.version = params["textDocument"]["version"].as_i64();
                    for change in changes {
                        let Some(text) = change["text"].as_str() else {
                            continue;
                        };
                        if let (Some(start), Some(end)) = (
                            position(&change["range"]["start"]),
                            position(&change["range"]["end"]),
                        ) {
                            let start = document.lines.offset(&document.text, start);
                            let end = document.lines.offset(&document.text, end);
                            if start <= end {
                                document.text.replace_range(start..end, text);
                            }
                        } else {
                            document.text = text.to_owned();
                        }
                        document.lines = LineIndex::new(&document.text);
                    }
                    self.due.insert(uri.to_owned(), Instant::now() + DEBOUNCE);
                }
            }
            "textDocument/didClose" => {
                self.documents.remove(uri);
                self.due.remove(uri);
                self.publish(connection, uri)?;
            }
            "textDocument/didSave" => {
                self.flush_pending(connection, uri)?;
                if let Some(document) = self.documents.get(uri)
                    && document.cacheable
                {
                    let _ = write_cache(uri, document);
                }
                if let Some(path) = uri_path(uri) {
                    self.schedule_importers(&HashSet::from([path.canonicalize().unwrap_or(path)]));
                }
            }
            _ => (),
        }
        Ok(())
    }

    fn schedule_importers(&mut self, paths: &HashSet<PathBuf>) {
        if !paths.is_empty() {
            let due = Instant::now() + DEBOUNCE;
            for (uri, document) in &self.documents {
                if document.failed_import || !document.dependencies.is_disjoint(paths) {
                    self.due.insert(uri.clone(), due);
                }
            }
        }
    }

    fn publish(&self, connection: &Connection, uri: &str) -> ServerResult<()> {
        let diagnostics = self
            .documents
            .get(uri)
            .map_or(&[][..], |doc| doc.diagnostics.as_slice());
        let params = json!({
            "uri": uri,
            "version": self.documents.get(uri).and_then(|document| document.version),
            "diagnostics": diagnostics,
        });
        connection
            .sender
            .send(Notification::new("textDocument/publishDiagnostics".into(), params).into())?;
        Ok(())
    }

    fn analyze(&mut self, uri: &str) {
        let Some(document) = self.documents.get_mut(uri) else {
            return;
        };
        document.diagnostics.clear();
        document.cacheable = false;
        let path = uri_path(uri).unwrap_or_else(|| PathBuf::from("<kip-document>"));
        self.engine.reset_parser(self.prelude_context.clone());
        let RecoveredSource {
            statements,
            issues,
            imports,
        } = self.engine.prepare_source_recovering(&document.text, &path);
        document.dependencies = self
            .engine
            .modules()
            .into_iter()
            .filter(|path| !path.starts_with(BUILTIN_ROOT))
            .map(std::path::Path::to_path_buf)
            .collect();
        document.failed_import = false;
        for issue in issues {
            let error = issue.error;
            if issue.import_span.is_some() {
                if error.path != path {
                    document.dependencies.insert(error.path.clone());
                }
                document.failed_import = true;
            }
            let span = issue
                .import_span
                .or_else(|| error.span())
                .unwrap_or_default();
            let message = match &error.kind {
                ErrorKind::Parse(error) => format!("Sözdizim hatası: {error}"),
                _ => error.to_string(),
            };
            let mut item = diagnostic(document, span, message);
            if issue.import_span.is_some()
                && let Some((source, span)) = error.source.as_deref().zip(error.span())
            {
                item["relatedInformation"] =
                    related_information(&error.path, source, span, &error.to_string());
            }
            document.diagnostics.push(item);
        }
        let mut checker = self.prelude_checker.clone();
        for (id, unit) in statements.iter().enumerate() {
            checker.predeclare_unit(CheckUnit::Indexed(self.prelude.len() + id), &unit.statement);
        }
        let mut checked = Vec::with_capacity(statements.len());
        for (id, unit) in statements.iter().enumerate() {
            let id = CheckUnit::Indexed(self.prelude.len() + id);
            let result = match checker.check_unit(id, &unit.statement) {
                Ok(result) => Some(result),
                Err(error) => {
                    let message = match &error.kind {
                        TypeErrorKind::UnknownName(name) => format!(
                            "'{name}' is not recognized.
{error}"
                        ),
                        _ => error.to_string(),
                    };
                    if unit.primary {
                        document
                            .diagnostics
                            .push(diagnostic(document, error.span, message));
                    } else if let Some(&import) = imports.get(&unit.path) {
                        let mut item = diagnostic(document, import, message.clone());
                        item["relatedInformation"] =
                            related_information(&unit.path, &unit.source, error.span, &message);
                        document.diagnostics.push(item);
                    }
                    None
                }
            };
            checked.push(result);
        }
        document.index = Index::build_with_base(
            &statements,
            &mut self.engine.names,
            &checked,
            &self.standard_library,
            self.prelude.len(),
            Some(uri),
        );
        document.cacheable = document.diagnostics.is_empty() && document.dependencies.is_empty();
    }

    fn request(&mut self, request: Request) -> Response {
        if request.method == "textDocument/codeAction" {
            let result = self
                .reorder_action(&request.params)
                .map_or_else(|| json!([]), |action| json!([action]));
            return Response::new_ok(request.id, result);
        }
        let uri = request.params["textDocument"]["uri"]
            .as_str()
            .unwrap_or_default();
        let Some(document) = self.documents.get(uri) else {
            return Response::new_ok(request.id, Value::Null);
        };
        let position = position(&request.params["position"]).unwrap_or_default();
        let offset = document.lines.offset(&document.text, position);
        let at = document.index.at(uri, offset);
        let result = match request.method.as_str() {
            "textDocument/hover" => at.and_then(|item| item.hover.as_ref()).map_or(
                Value::Null,
                |hover| json!({ "contents": { "kind": "markdown", "value": hover } }),
            ),
            "textDocument/definition" => at
                .and_then(|item| item.definition.as_ref())
                .map_or_else(|| json!([]), |definition| json!([definition])),
            "textDocument/typeDefinition" => at
                .and_then(|item| item.type_name.as_ref())
                .and_then(|name| {
                    document
                        .index
                        .type_location(name)
                        .or_else(|| self.standard_library.type_location(name))
                })
                .map_or_else(|| json!([]), |definition| json!([definition])),
            "textDocument/documentHighlight" => {
                let mut ranges = Vec::new();
                if let Some(definition) = at.and_then(|item| item.definition.as_ref()) {
                    let mut seen = HashSet::new();
                    for other in document.index.occurrences(uri) {
                        if !other.binding && other.definition.as_ref() == Some(definition) {
                            let start = document.lines.position(&document.text, other.span.start);
                            let end = document.lines.position(&document.text, other.span.end);
                            if seen.insert((start, end)) {
                                ranges.push(json!({ "range": range_json(start, end), "kind": 1 }));
                            }
                        }
                    }
                }
                json!(ranges)
            }
            "textDocument/completion" => {
                json!(
                    document
                        .index
                        .completions()
                        .map(|label| json!({ "label": label }))
                        .collect::<Vec<_>>()
                )
            }
            _ => return Response::new_err(request.id, -32601, "Method not found".into()),
        };
        Response::new_ok(request.id, result)
    }

    fn formatting(&self, request: Request) -> Response {
        let document = request.params["textDocument"]["uri"]
            .as_str()
            .and_then(|uri| self.documents.get(uri));
        let result = document.map_or(Value::Null, |document| {
            // Edits are applied to the buffer on receipt. Formatting has no
            // dependency on the later type-check and index rebuild.
            if let Ok(formatted) = formatter::format(&document.text)
                && document.text != formatted
            {
                json!([{
                    "range": range(document, Span::new(0, document.text.len())),
                    "newText": formatted
                }])
            } else {
                json!([])
            }
        });
        Response::new_ok(request.id, result)
    }
}

fn editor_cache_path(source: &Path) -> Option<PathBuf> {
    let cache = crate::cache::sidecar_path(source)?;
    source.symlink_metadata().ok()?.is_file().then_some(cache)
}

fn read_cache(uri: &str, source: &str) -> Option<Index> {
    let path = editor_cache_path(&uri_path(uri)?)?;
    restore_index(uri, &path, source)
}

fn restore_index(uri: &str, cache: &Path, source: &str) -> Option<Index> {
    let editor = crate::cache::read_editor(cache)?;
    if editor.version != CACHE_VERSION || editor.source != source {
        return None;
    }
    Index::restore(uri.to_owned(), source, editor.index)
}

fn write_cache(uri: &str, document: &Document) -> io::Result<()> {
    let Some(path) = uri_path(uri) else {
        return Ok(());
    };
    let Some(cache) = editor_cache_path(&path) else {
        return Ok(());
    };
    if restore_index(uri, &cache, &document.text).is_some() {
        return Ok(());
    }
    // A cache must correspond to the saved bytes rather than an unsaved buffer.
    if fs::read_to_string(&path)? != document.text {
        return Ok(());
    }
    crate::cache::write_editor(
        &cache,
        crate::cache::EditorSnapshot {
            version: CACHE_VERSION.into(),
            source: document.text.clone(),
            index: document.index.snapshot(uri),
        },
    )
}

fn diagnostic(document: &Document, span: Span, message: String) -> Value {
    json!({ "range": range(document, span), "source": "kip", "severity": 1, "message": message })
}

fn related_information(path: &Path, source: &str, span: Span, message: &str) -> Value {
    let lines = LineIndex::new(source);
    json!([{
        "location": { "uri": index::path_uri(path), "range": source_range(&lines, source, span) },
        "message": message,
    }])
}

fn range(document: &Document, span: Span) -> Value {
    source_range(&document.lines, &document.text, span)
}

fn source_range(lines: &LineIndex, text: &str, span: Span) -> Value {
    range_json(
        lines.position(text, span.start),
        lines.position(text, span.end),
    )
}

fn range_json(start: Position, end: Position) -> Value {
    json!({
        "start": position_json(start),
        "end": position_json(end),
    })
}

fn position(value: &Value) -> Option<Position> {
    Some(Position {
        line: usize::try_from(value["line"].as_u64()?).ok()?,
        character: usize::try_from(value["character"].as_u64()?).ok()?,
    })
}

fn position_json(position: Position) -> Value {
    json!({"line": position.line, "character": position.character})
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn hover_publishes_pending_diagnostics() -> ServerResult<()> {
        let (server_connection, client) = Connection::memory();
        let mut server = Server::new()?;
        let uri = "file:///diagnostics.kip";
        let source = "5'i yaz.\n";
        server.notify(
            &server_connection,
            Notification::new(
                "textDocument/didOpen".into(),
                json!({ "textDocument": { "uri": uri, "version": 1, "text": source } }),
            ),
        )?;
        client.receiver.try_recv()?;

        for (version, text, errors) in [(2, "5'i yaz.\nuydurmak.\n", 1), (3, source, 0)] {
            server.notify(
                &server_connection,
                Notification::new(
                    "textDocument/didChange".into(),
                    json!({
                        "textDocument": { "uri": uri, "version": version },
                        "contentChanges": [{ "text": text }]
                    }),
                ),
            )?;
            server.respond(
                &server_connection,
                Request::new(
                    version.into(),
                    "textDocument/hover".into(),
                    json!({ "textDocument": { "uri": uri }, "position": { "line": 0, "character": 5 } }),
                ),
            )?;
            let Message::Notification(notification) = client.receiver.try_recv()? else {
                panic!("expected diagnostics before the hover response");
            };
            assert_eq!(notification.method, "textDocument/publishDiagnostics");
            assert_eq!(notification.params["version"], version);
            assert_eq!(
                notification.params["diagnostics"].as_array().unwrap().len(),
                errors
            );
            let Message::Response(response) = client.receiver.try_recv()? else {
                panic!("expected a hover response");
            };
            assert!(response.result.is_some_and(|value| value.is_object()));
            assert!(!server.due.contains_key(uri));
        }

        Ok(())
    }

    #[test]
    fn formatting_reads_the_new_buffer_without_flushing_pending_analysis() -> ServerResult<()> {
        let (connection, client) = Connection::memory();
        let mut server = Server::new()?;
        let uri = "untitled:Untitled-1";
        server
            .documents
            .insert(uri.into(), Document::open("5'i yaz.\n".into(), Some(1)));
        server.notify(
            &connection,
            Notification::new(
                "textDocument/didChange".into(),
                json!({
                    "textDocument": { "uri": uri, "version": 2 },
                    "contentChanges": [
                        {
                            "range": {
                                "start": { "line": 0, "character": 0 },
                                "end": { "line": 0, "character": 1 }
                            },
                            "text": "   1"
                        },
                        {
                            "range": {
                                "start": { "line": 1, "character": 0 },
                                "end": { "line": 1, "character": 0 }
                            },
                            "text": "  2'yi  yaz.\n"
                        }
                    ]
                }),
            ),
        )?;
        server.respond(
            &connection,
            Request::new(
                1.into(),
                "textDocument/formatting".into(),
                json!({ "textDocument": { "uri": uri } }),
            ),
        )?;
        let Message::Response(response) = client.receiver.try_recv()? else {
            panic!("expected formatting response before diagnostics");
        };
        assert_eq!(
            response.result.unwrap()[0]["newText"],
            "1'i yaz.\n2'yi yaz.\n"
        );
        assert!(server.due.contains_key(uri));

        server.flush_pending(&connection, uri)?;
        let Message::Notification(notification) = client.receiver.try_recv()? else {
            panic!("expected diagnostics after pending analysis");
        };
        assert_eq!(notification.params["version"], 2);
        Ok(())
    }

    #[test]
    fn incomplete_edits_keep_preceding_editor_information() -> ServerResult<()> {
        let mut server = Server::new()?;
        let uri = "file:///recovery.kip";
        for suffix in ["(", "\""] {
            let text = format!("(5'le 2'nin toplamını) yaz.\n{suffix}");
            server
                .documents
                .insert(uri.into(), Document::open(text, None));
            server.analyze(uri);
            let document = &server.documents[uri];
            assert_eq!(document.diagnostics.len(), 1, "{suffix:?}");
            assert!(document.index.at(uri, 22).is_some(), "{suffix:?}");
            assert!(document.index.completions().any(|label| label == "toplam"));
        }
        Ok(())
    }

    #[test]
    fn untitled_definitions_use_the_client_uri() -> ServerResult<()> {
        let mut server = Server::new()?;
        let uri = "untitled:Untitled-1";
        let text = "merhaba, 7'dir.\nmerhabayı yaz.\n";
        server
            .documents
            .insert(uri.into(), Document::open(text.into(), None));
        server.analyze(uri);

        let document = &server.documents[uri];
        let offset = text.rfind("merhabayı").unwrap() + 1;
        let occurrence = document.index.at(uri, offset).unwrap();
        assert_eq!(occurrence.definition.as_ref().unwrap()["uri"], uri);
        assert!(document.diagnostics.is_empty());
        Ok(())
    }

    #[test]
    fn cyclic_import_does_not_reload_the_open_buffer_from_disk() -> ServerResult<()> {
        let directory = tempfile::tempdir()?;
        let path = directory.path().join("örnek.kip");
        let dependency = directory.path().join("deniz.kip");
        fs::write(&path, "denizi yükle.\n1'i yaz.\n")?;
        fs::write(&dependency, "örneği yükle.\n")?;

        let uri = uri::file_uri(&path);
        let text = concat!(
            "denizi yükle.\n\n",
            "(bu doğruluğun) durumu,\n  bu doğruysa, 5;\n  değilse, 7.\n",
            "(doğrunun durumunu) yaz.\n",
        );
        let mut server = Server::new()?;
        server
            .documents
            .insert(uri.clone(), Document::open(text.into(), Some(1)));
        server.analyze(&uri);

        let document = &server.documents[&uri];
        assert!(
            document.diagnostics.is_empty(),
            "{:?}",
            document.diagnostics
        );
        assert_eq!(
            document.dependencies,
            HashSet::from([dependency.canonicalize()?])
        );
        let reference = text.find("durumunu").unwrap();
        let definition = document
            .index
            .at(&uri, reference)
            .and_then(|occurrence| occurrence.definition.as_ref())
            .expect("definition from the unsaved buffer");
        assert_eq!(definition["uri"], uri);
        assert_eq!(definition["range"]["start"]["line"], 2);
        Ok(())
    }

    #[test]
    fn imported_type_error_points_to_root_import_and_actual_source() -> ServerResult<()> {
        let directory = tempfile::tempdir()?;
        let root = directory.path().join("örnek.kip");
        let imported = directory.path().join("göl.kip");
        fs::write(directory.path().join("deniz.kip"), "gölü yükle.\n")?;
        fs::write(&imported, "\n\ndizge olarak 5'i yaz.\n")?;
        let uri = uri::file_uri(&root);
        let text = "denizi yükle.\n1'i yaz.\n";
        let mut server = Server::new()?;
        server
            .documents
            .insert(uri.clone(), Document::open(text.into(), Some(1)));
        server.analyze(&uri);

        let diagnostics = &server.documents[&uri].diagnostics;
        assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
        assert_eq!(diagnostics[0]["range"]["start"]["line"], 0);
        assert_eq!(diagnostics[0]["range"]["end"]["character"], 6);
        let location = &diagnostics[0]["relatedInformation"][0]["location"];
        assert_eq!(location["uri"], uri::file_uri(&imported.canonicalize()?));
        assert_eq!(location["range"]["start"]["line"], 2);

        fs::write(&imported, "5'i yaz.\n")?;
        server.analyze(&uri);
        assert!(server.documents[&uri].diagnostics.is_empty());
        Ok(())
    }

    #[test]
    fn editor_save_preserves_the_module_cache() -> ServerResult<()> {
        let directory = tempfile::tempdir()?;
        let path = directory.path().join("program.kip");
        let text = "5'i yaz.\n";
        fs::write(&path, text)?;
        let cache = path.with_extension("iz");
        let build = || -> ServerResult<()> {
            let mut engine = Engine::new(io::empty(), io::sink())?;
            let library = engine.prepare_prelude()?;
            engine.check_statements(&library)?;
            engine.build_file(&path)?;
            Ok(())
        };
        build()?;
        let before: Value = serde_json::from_reader(fs::File::open(&cache)?)?;
        assert!(before["statements"].is_array());

        let mut server = Server::new()?;
        let uri = uri::file_uri(&path);
        server
            .documents
            .insert(uri.clone(), Document::open(text.into(), None));
        server.analyze(&uri);
        write_cache(&uri, &server.documents[&uri])?;
        let after: Value = serde_json::from_reader(fs::File::open(&cache)?)?;
        assert_eq!(after["key"], before["key"]);
        assert_eq!(after["dependencies"], before["dependencies"]);
        assert_eq!(after["statements"], before["statements"]);
        assert!(read_cache(&uri, text).is_some());
        build()?;
        assert!(read_cache(&uri, text).is_some());
        Ok(())
    }

    #[test]
    fn editor_save_does_not_cache_non_kip_source_paths() -> ServerResult<()> {
        let directory = tempfile::tempdir()?;
        let path = directory.path().join("program.iz");
        let text = "5'i yaz.\n";
        fs::write(&path, text)?;
        let document = Document::open(text.into(), None);
        write_cache(&uri::file_uri(&path), &document)?;

        let extensionless = directory.path().join("program");
        fs::write(&extensionless, text)?;
        write_cache(&uri::file_uri(&extensionless), &document)?;
        assert_eq!(fs::read_to_string(&path)?, text);
        assert_eq!(fs::read_to_string(&extensionless)?, text);
        Ok(())
    }

    #[cfg(unix)]
    #[test]
    fn editor_save_does_not_replace_a_symlink_target_with_a_sidecar() -> ServerResult<()> {
        let directory = tempfile::tempdir()?;
        let target = directory.path().join("program.iz");
        let path = directory.path().join("program.kip");
        let text = "5'i yaz.\n";
        fs::write(&target, text)?;
        std::os::unix::fs::symlink(&target, &path)?;

        let document = Document::open(text.into(), None);
        write_cache(&uri::file_uri(&path), &document)?;
        assert_eq!(fs::read_to_string(&target)?, text);
        Ok(())
    }

    #[test]
    fn watched_files_refresh_imported_definitions() -> ServerResult<()> {
        let directory = tempfile::tempdir()?;
        let uri = uri::file_uri(&directory.path().join("program.kip"));
        let imported = directory.path().join("işaret.kip");
        let declaration = "(bu tam-sayıyla) işareti, 7'dir.\n";
        fs::write(&imported, declaration)?;

        let text = "işareti yükle.\n(5'le işaretini) yaz.\n";
        let offset = text.find("işaretini").unwrap() + 1;
        let definition_line = |server: &Server| {
            server.documents[&uri]
                .index
                .at(&uri, offset)
                .unwrap()
                .definition
                .as_ref()
                .unwrap()["range"]["start"]["line"]
                .as_u64()
                .unwrap()
        };
        let (connection, _client) = Connection::memory();
        let mut server = Server::new()?;
        server
            .documents
            .insert(uri.clone(), Document::open(text.into(), None));
        server.analyze(&uri);
        assert_eq!(definition_line(&server), 0);

        fs::write(&imported, format!("\n{declaration}"))?;
        server.notify(
            &connection,
            Notification::new(
                "workspace/didChangeWatchedFiles".into(),
                json!({ "changes": [{ "uri": uri::file_uri(&imported), "type": 2 }] }),
            ),
        )?;
        assert!(server.due.contains_key(&uri));
        server.flush_pending(&connection, &uri)?;
        assert_eq!(definition_line(&server), 1);
        Ok(())
    }
}
