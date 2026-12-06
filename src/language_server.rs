//! The Kip language server's document lifecycle and LSP requests.
mod index;

use std::collections::HashMap;
use std::fs;
use std::io;
use std::path::PathBuf;
use std::time::{Duration, Instant};

use lsp_server::{Connection, Message, Notification, Request, Response};
use serde_json::{Value, json};

use crate::engine::{Engine, ErrorKind};
use crate::parser::ParseContext;
use crate::source::{LineIndex, Position, Span, format_document};
use crate::typecheck::{Checker, TypeErrorKind};

use index::Index;

type ServerResult<T> = Result<T, Box<dyn std::error::Error + Send + Sync>>;
const DEBOUNCE: Duration = Duration::from_millis(70);
const CACHE_VERSION: &str = concat!("kip-rust-lsp-v3-", env!("CARGO_PKG_VERSION"));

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
                server.update_due(&connection)?;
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
    prelude_units: usize,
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
                prelude_checker.predeclare_unit(Some(id), &unit.statement);
                prelude_checker.check_unit(Some(id), &unit.statement).ok()
            })
            .collect::<Vec<_>>();
        let standard_library = Index::build(&library, &mut engine.names, &checked);
        Ok(Self {
            prelude_context: engine.context.clone(),
            engine,
            prelude_checker,
            prelude_units: library.len(),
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
        if let Some(uri) = request.params["textDocument"]["uri"].as_str() {
            self.flush_pending(connection, uri)?;
        }
        connection.sender.send(self.request(request).into())?;
        Ok(())
    }

    fn notify(&mut self, connection: &Connection, notification: Notification) -> ServerResult<()> {
        let params = notification.params;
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
            }
            _ => (),
        }
        Ok(())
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
        let (statements, issues) = self.engine.prepare_source_recovering(&document.text, &path);
        for issue in issues {
            let error = issue.error;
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
                let lines = LineIndex::new(source);
                item["relatedInformation"] = json!([{
                    "location": { "uri": index::path_uri(&error.path), "range": source_range(&lines, source, span) },
                    "message": error.to_string(),
                }]);
            }
            document.diagnostics.push(item);
        }
        let mut checker = self.prelude_checker.clone();
        for (id, unit) in statements.iter().enumerate() {
            checker.predeclare_unit(Some(self.prelude_units + id), &unit.statement);
        }
        let mut checked = Vec::with_capacity(statements.len());
        for (id, unit) in statements.iter().enumerate() {
            let result = match checker.check_unit(Some(self.prelude_units + id), &unit.statement) {
                Ok(result) => Some(result),
                Err(error) if unit.path.as_path() == path => {
                    let message = match &error.kind {
                        TypeErrorKind::UnknownName(name) => format!(
                            "'{name}' is not recognized.
{error}"
                        ),
                        _ => error.to_string(),
                    };
                    document
                        .diagnostics
                        .push(diagnostic(document, error.span, message));
                    None
                }
                Err(_) => None,
            };
            checked.push(result);
        }
        document.index = Index::build_with_base(
            &statements,
            &mut self.engine.names,
            &checked,
            &self.standard_library,
            self.prelude_units,
        );
        document.cacheable =
            document.diagnostics.is_empty() && statements.iter().all(|unit| unit.primary);
    }

    fn request(&self, request: Request) -> Response {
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
                    for other in document.index.occurrences(uri) {
                        if !other.binding && other.definition.as_ref() == Some(definition) {
                            let highlight =
                                json!({ "range": range(document, other.span), "kind": 1 });
                            if !ranges.contains(&highlight) {
                                ranges.push(highlight);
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
            "textDocument/formatting" => {
                let formatted = format_document(&document.text);
                if document.text == formatted {
                    json!([])
                } else {
                    json!([{
                        "range": range(document, Span::new(0, document.text.len())),
                        "newText": formatted
                    }])
                }
            }
            _ => return Response::new_err(request.id, -32601, "Method not found".into()),
        };
        Response::new_ok(request.id, result)
    }
}

fn read_cache(uri: &str, source: &str) -> Option<Index> {
    let path = uri_path(uri)?.with_extension("iz");
    let file = fs::File::open(path).ok()?;
    let value: Value = serde_json::from_reader(io::BufReader::new(file)).ok()?;
    if value.get("version")?.as_str()? != CACHE_VERSION || value.get("source")?.as_str()? != source
    {
        return None;
    }
    Index::restore(uri.to_owned(), source, value.get("index")?.clone())
}

fn write_cache(uri: &str, document: &Document) -> io::Result<()> {
    if read_cache(uri, &document.text).is_some() {
        return Ok(());
    }
    let Some(path) = uri_path(uri) else {
        return Ok(());
    };
    // A cache must correspond to the saved bytes rather than an unsaved buffer.
    if fs::read_to_string(&path)? != document.text {
        return Ok(());
    }
    let path = path.with_extension("iz");
    let record = json!({
        "version": CACHE_VERSION,
        "source": document.text,
        "index": document.index.snapshot(uri),
    });
    crate::cache::write_json(&path, &record)
}

fn diagnostic(document: &Document, span: Span, message: String) -> Value {
    json!({ "range": range(document, span), "source": "kip", "severity": 1, "message": message })
}

fn range(document: &Document, span: Span) -> Value {
    source_range(&document.lines, &document.text, span)
}

fn source_range(lines: &LineIndex, text: &str, span: Span) -> Value {
    json!({
        "start": position_json(lines.position(text, span.start)),
        "end": position_json(lines.position(text, span.end)),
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

fn uri_path(uri: &str) -> Option<PathBuf> {
    let path = uri.strip_prefix("file://")?.as_bytes();
    let mut decoded = Vec::with_capacity(path.len());
    let mut index = 0;
    while index < path.len() {
        if path[index] == b'%' && index + 2 < path.len() {
            let a = char::from(path[index + 1]).to_digit(16)?;
            let b = char::from(path[index + 2]).to_digit(16)?;
            decoded.push((a * 16 + b) as u8);
            index += 3;
        } else {
            decoded.push(path[index]);
            index += 1;
        }
    }
    #[cfg(windows)]
    if decoded.get(2) == Some(&b':') && decoded.first() == Some(&b'/') {
        decoded.remove(0);
    }
    String::from_utf8(decoded).ok().map(PathBuf::from)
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
}
