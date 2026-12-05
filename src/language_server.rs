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
const CACHE_VERSION: &str = concat!("kip-rust-lsp-v2-", env!("CARGO_PKG_VERSION"));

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
                connection.sender.send(server.request(request).into())?;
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
        for unit in &library {
            prelude_checker.predeclare(&unit.statement);
            let _ = prelude_checker.check(&unit.statement);
        }
        let standard_library = Index::build(&library, &mut engine.names, &[]);
        Ok(Self {
            prelude_context: engine.context.clone(),
            engine,
            prelude_checker,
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
            self.due.remove(&uri);
            self.analyze(&uri);
            self.publish(connection, &uri)?;
        }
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
                if self.due.remove(uri).is_some() {
                    self.analyze(uri);
                    self.publish(connection, uri)?;
                }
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
        let statements = match self.engine.prepare_source(&document.text, &path) {
            Ok(statements) => statements,
            Err(error) => {
                document.index = Index::default();
                let (span, message) = match error.kind {
                    ErrorKind::Parse(error) => (error.span, format!("Sözdizim hatası: {error}")),
                    _ => (Span::default(), error.to_string()),
                };
                document
                    .diagnostics
                    .push(diagnostic(document, span, message));
                return;
            }
        };
        let mut checker = self.prelude_checker.clone();
        for unit in &statements {
            checker.predeclare(&unit.statement);
        }
        let mut references = Vec::new();
        for unit in &statements {
            match checker.check(&unit.statement) {
                Ok(result) => references.extend(result.references),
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
                }
                Err(_) => (),
            }
        }
        document.index = Index::build_with_base(
            &statements,
            &mut self.engine.names,
            &references,
            &self.standard_library,
        );
        document.cacheable =
            document.diagnostics.is_empty() && statements.iter().all(|unit| unit.primary);
    }

    fn request(&mut self, request: Request) -> Response {
        let uri = request.params["textDocument"]["uri"]
            .as_str()
            .unwrap_or_default();
        if self.due.remove(uri).is_some() {
            self.analyze(uri);
        }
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
    json!({
        "start": position_json(document.lines.position(&document.text, span.start)),
        "end": position_json(document.lines.position(&document.text, span.end)),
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
