//! Rewrite literal calls whose argument bindings can be verified after reparsing.

use std::path::PathBuf;

use serde::{Deserialize, Serialize};
use serde_json::{Value, json};

use crate::ast::{Case, Expression, ExpressionKind, Identifier, Parameter, Statement};
use crate::engine::SourceStatement;
use crate::lexer::{TokenKind, tokenize};
use crate::names::reference_names;
use crate::source::Span;
use crate::typecheck::{CallTarget, CheckUnit, Checked, Checker};

use super::{Server, position, range, uri_path};

const KIND: &str = "refactor.rewrite";
type Declaration<'a> = (usize, Span, &'a Identifier);

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub(super) struct ReorderSite {
    pub span: Span,
    head: Span,
}

impl ReorderSite {
    pub fn valid_for(self, source: &str) -> bool {
        self.span.start < self.head.start
            && self.head.start < self.head.end
            && self.head.end < self.span.end
            && source.get(self.span.range()).is_some()
            && source.get(self.head.range()).is_some()
    }
}

pub(super) fn flat_call(
    source: &str,
    function: &Expression,
    arguments: &[Expression],
    order: &[Option<usize>],
) -> Option<ReorderSite> {
    // Distinct primary cases force the same one-to-one runtime assignment in
    // either source order. These cases have no cross-case literal fallback.
    if arguments.len() != order.len()
        || !(2..=5).contains(&arguments.len())
        || order.iter().enumerate().all(|(i, &slot)| slot == Some(i))
    {
        return None;
    }
    let mut cases = 0u16;
    let mut slots = 0u16;
    let head = function.annotation.span;
    for (index, argument) in arguments.iter().enumerate() {
        let case = argument.annotation.case;
        let case_bit = 1 << case as u8;
        let slot = order[index]?;
        if !matches!(argument.kind, ExpressionKind::Literal(_))
            || !matches!(
                case,
                Case::Genitive
                    | Case::Instrumental
                    | Case::Dative
                    | Case::Locative
                    | Case::Ablative
            )
            || cases & case_bit != 0
            || slot >= arguments.len()
            || slots & (1 << slot) != 0
        {
            return None;
        }
        cases |= case_bit;
        slots |= 1 << slot;
        let next = arguments
            .get(index + 1)
            .map_or(head, |arg| arg.annotation.span);
        let gap = source.get(argument.annotation.span.end..next.start)?;
        if gap.is_empty() || !gap.bytes().all(|byte| matches!(byte, b' ' | b'\t')) {
            return None;
        }
    }

    let before = source
        .get(..arguments[0].annotation.span.start)?
        .trim_end_matches([' ', '\t']);
    let after = source.get(head.end..)?.trim_start_matches([' ', '\t']);
    if !before.ends_with('(') || !after.starts_with(')') {
        return None;
    }
    Some(ReorderSite {
        span: Span::new(before.len() - 1, source.len() - after.len() + 1),
        head,
    })
}

impl Server {
    pub(super) fn reorder_action(&mut self, params: &Value) -> Option<Value> {
        if params["context"]["only"].as_array().is_some_and(|kinds| {
            !kinds.iter().any(|kind| {
                kind.as_str()
                    .is_some_and(|kind| matches!(kind, "" | "refactor" | KIND))
            })
        }) {
            return None;
        }
        let uri = params["textDocument"]["uri"].as_str()?;
        let document = self.documents.get(uri)?;
        let version = document.version?;
        let start = position(&params["range"]["start"])?;
        let end = position(&params["range"]["end"])?;
        if !document.diagnostics.is_empty() || start > end {
            return None;
        }
        let selection = Span::new(
            document.lines.offset(&document.text, start),
            document.lines.offset(&document.text, end),
        );
        let path = uri_path(uri).unwrap_or_else(|| PathBuf::from("<kip-document>"));
        let site = document.index.reorder_site(uri, &path, selection)?;

        self.engine.reset_parser(self.prelude_context.clone());
        let mut original = self.engine.prepare_source(&document.text, &path).ok()?;
        let checked = check(&self.prelude_checker, self.prelude.len(), &original)?;
        let statement = original
            .iter_mut()
            .enumerate()
            .filter(|(_, unit)| unit.primary)
            .find_map(|(id, unit)| {
                find_call(&mut unit.statement, site.head).map(|expr| (id, expr))
            })?;
        let (id, expression) = statement;
        let ExpressionKind::Apply {
            function,
            arguments,
        } = &mut expression.kind
        else {
            return None;
        };
        let (target, order) = resolved_target(&checked[id], function)?;
        if flat_call(&document.text, function, arguments, order) != Some(site) {
            return None;
        }
        let head = function.as_ref().clone();
        let mut reordered = arguments.clone();
        let (span, replacement) = rearrange(&document.text, &mut reordered, order)?;
        let mut text = document.text.clone();
        text.replace_range(span.range(), &replacement);

        // Check other visible declarations before changing the expected AST.
        // Constructor dispatch can depend on position and partials can retain order.
        let names = reference_names(&head);
        let parameters = exact_parameters(
            self.prelude.iter().chain(&original),
            &names,
            target,
            reordered.len(),
        )?;
        if !parameters
            .iter()
            .zip(&reordered)
            .all(|(parameter, argument)| parameter.ty.annotation.case == argument.annotation.case)
        {
            return None;
        }
        let expected = find_call(&mut original[id].statement, site.head)?;
        let ExpressionKind::Apply { arguments, .. } = &mut expected.kind else {
            return None;
        };
        *arguments = reordered;

        self.engine.reset_parser(self.prelude_context.clone());
        let mut edited = self.engine.prepare_source(&text, &path).ok()?;
        if edited.len() != original.len()
            || edited.iter().zip(&original).any(|(edited, original)| {
                edited.path != original.path
                    || edited.primary != original.primary
                    || edited.statement != original.statement
                    || (!edited.primary && edited.source != original.source)
            })
        {
            return None;
        }
        let checked = check(&self.prelude_checker, self.prelude.len(), &edited)?;
        let expression = find_call(&mut edited[id].statement, site.head)?;
        let ExpressionKind::Apply { function, .. } = &expression.kind else {
            return None;
        };
        let (edited_target, edited_order) = resolved_target(&checked[id], function)?;
        if edited_target != target
            || edited_order.len() != order.len()
            || !edited_order
                .iter()
                .enumerate()
                .all(|(i, slot)| *slot == Some(i))
        {
            return None;
        }
        Some(json!({
            "title": "Argümanları tanımdaki sıraya diz",
            "kind": KIND,
            "edit": {
                "documentChanges": [{
                    "textDocument": { "uri": uri, "version": version },
                    "edits": [{ "range": range(document, span), "newText": replacement }],
                }]
            }
        }))
    }
}

fn check(prelude: &Checker, offset: usize, statements: &[SourceStatement]) -> Option<Vec<Checked>> {
    let mut checker = prelude.clone();
    for (index, unit) in statements.iter().enumerate() {
        checker.predeclare_unit(CheckUnit::Indexed(offset + index), &unit.statement);
    }
    statements
        .iter()
        .enumerate()
        .map(|(index, unit)| {
            checker
                .check_unit(CheckUnit::Indexed(offset + index), &unit.statement)
                .ok()
        })
        .collect()
}

fn resolved_target<'a>(
    checked: &'a Checked,
    function: &Expression,
) -> Option<(Declaration<'a>, &'a [Option<usize>])> {
    let call = checked
        .calls
        .iter()
        .find(|call| call.site == std::ptr::from_ref(function).addr())?;
    let CallTarget::Definition {
        unit,
        declaration,
        name,
        order,
    } = &call.target
    else {
        return None;
    };
    Some(((*unit, *declaration, name), order))
}

fn exact_parameters<'a>(
    statements: impl Iterator<Item = &'a SourceStatement>,
    names: &[Identifier],
    selected: Declaration<'_>,
    arity: usize,
) -> Option<&'a [Parameter]> {
    let mut matched = None;
    for (index, unit) in statements.enumerate() {
        match &unit.statement {
            Statement::Function {
                name, parameters, ..
            }
            | Statement::PrimitiveFunction {
                name, parameters, ..
            } if names.contains(&name.identifier) => {
                if parameters.len() > arity {
                    return None;
                }
                if (index, name.annotation.span, &name.identifier) == selected
                    && parameters.len() == arity
                {
                    matched = Some(parameters.as_slice());
                }
            }
            Statement::Value { name, .. } if names.contains(&name.identifier) => return None,
            Statement::Type { constructors, .. }
                if constructors
                    .iter()
                    .any(|constructor| names.contains(&constructor.name.identifier)) =>
            {
                return None;
            }
            _ => (),
        }
    }
    matched
}

fn rearrange(
    source: &str,
    literals: &mut [Expression],
    order: &[Option<usize>],
) -> Option<(Span, String)> {
    let span = literals
        .first()?
        .annotation
        .span
        .cover(literals.last()?.annotation.span);
    let mut edited = String::with_capacity(span.end - span.start);
    let original = literals.to_vec();
    for (slot, &index) in order.iter().enumerate() {
        let index = index?;
        let mut argument = original[index].clone();
        let text = source.get(argument.annotation.span.range())?;
        let tokens = tokenize(text).ok()?;
        let [token, _end] = tokens.as_slice() else {
            return None;
        };
        let TokenKind::Literal(literal, case) = &token.kind else {
            return None;
        };
        if token.span != Span::new(0, text.len())
            || *case != argument.annotation.case
            || argument.kind != ExpressionKind::Literal(literal.clone())
        {
            return None;
        }
        let start = span.start + edited.len();
        edited.push_str(text);
        argument.annotation.span = Span::new(start, span.start + edited.len());
        literals[slot] = argument;
        if let Some(next) = original.get(slot + 1) {
            edited.push_str(
                source.get(original[slot].annotation.span.end..next.annotation.span.start)?,
            );
        }
    }
    Some((span, edited))
}

fn find_call(statement: &mut Statement, head: Span) -> Option<&mut Expression> {
    match statement {
        Statement::Expression(expression)
        | Statement::Value {
            value: expression, ..
        } => find_expression(expression, head),
        Statement::Function { clauses, .. } => clauses
            .iter_mut()
            .find_map(|clause| find_expression(&mut clause.body, head)),
        _ => None,
    }
}

fn find_expression(expression: &mut Expression, head: Span) -> Option<&mut Expression> {
    if matches!(&expression.kind, ExpressionKind::Apply { function, .. } if function.annotation.span == head && function.reference_name().is_some())
    {
        return Some(expression);
    }
    match &mut expression.kind {
        ExpressionKind::Apply {
            function,
            arguments,
        } => find_expression(function, head).or_else(|| {
            arguments
                .iter_mut()
                .find_map(|arg| find_expression(arg, head))
        }),
        ExpressionKind::List(items) => items
            .iter_mut()
            .find_map(|item| find_expression(item, head)),
        ExpressionKind::Bind { value, .. } | ExpressionKind::Ascribe(_, value) => {
            find_expression(value, head)
        }
        ExpressionKind::Sequence(left, right) => {
            find_expression(left, head).or_else(|| find_expression(right, head))
        }
        ExpressionKind::Match { scrutinee, clauses } => {
            find_expression(scrutinee, head).or_else(|| {
                clauses
                    .iter_mut()
                    .find_map(|clause| find_expression(&mut clause.body, head))
            })
        }
        ExpressionKind::Reference { .. } | ExpressionKind::Literal(_) => None,
    }
}

#[cfg(test)]
mod tests {
    use std::{fs, io, path::Path};

    use lsp_server::{Connection, Message, Notification, Request};

    use crate::engine::Engine;
    use crate::source::LineIndex;

    use super::*;
    use crate::language_server::position_json;

    fn notify(server: &mut Server, connection: &Connection, method: &str, params: Value) {
        server
            .notify(connection, Notification::new(method.into(), params))
            .unwrap();
    }

    fn open(
        server: &mut Server,
        connection: &Connection,
        client: &Connection,
        uri: &str,
        version: i32,
        text: &str,
    ) {
        notify(
            server,
            connection,
            "textDocument/didOpen",
            json!({
                "textDocument": { "uri": uri, "version": version, "languageId": "kip", "text": text }
            }),
        );
        let Message::Notification(notification) = client.receiver.try_recv().unwrap() else {
            panic!("expected diagnostics");
        };
        assert_eq!(notification.params["diagnostics"], json!([]), "{text}");
    }

    fn action(server: &mut Server, uri: &str, source: &str, at: &str, kinds: Value) -> Value {
        let index = LineIndex::new(source);
        let pos = position_json(index.position(source, source.find(at).unwrap()));
        server
            .request(Request::new(
                1.into(),
                "textDocument/codeAction".into(),
                json!({
                    "textDocument": { "uri": uri },
                    "range": { "start": pos, "end": pos },
                    "context": { "diagnostics": [], "only": kinds }
                }),
            ))
            .result
            .unwrap()
    }

    fn output(source: &str) -> String {
        let mut engine = Engine::new(io::empty(), Vec::<u8>::new()).unwrap();
        engine.prelude().unwrap();
        engine
            .statements(source, Path::new("reorder.kip"), false)
            .unwrap();
        String::from_utf8(engine.runtime.output().clone()).unwrap()
    }

    fn test_uri(path: &Path) -> String {
        let path = path.to_string_lossy().replace('\\', "/");
        if path.starts_with('/') {
            format!("file://{path}")
        } else {
            format!("file:///{path}")
        }
    }

    #[test]
    fn reorders_utf16_literal_arguments_and_preserves_result_after_cache_reopen() {
        let (connection, client) = Connection::memory();
        let mut server = Server::new().unwrap();
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("reorder.kip");
        let uri = test_uri(&path);
        let source = "(* 🙂 *) (3'ün 50'yle farkını) yaz.\n";
        fs::write(&path, source).unwrap();
        open(&mut server, &connection, &client, &uri, 1, source);
        notify(
            &mut server,
            &connection,
            "textDocument/didSave",
            json!({ "textDocument": { "uri": uri } }),
        );
        assert!(super::super::read_cache(&uri, source).is_some());
        notify(
            &mut server,
            &connection,
            "textDocument/didClose",
            json!({ "textDocument": { "uri": uri } }),
        );
        client.receiver.try_recv().unwrap();
        open(&mut server, &connection, &client, &uri, 7, source);

        assert_eq!(
            action(&mut server, &uri, source, "farkını", json!(["quickfix"])),
            json!([])
        );
        let actions = action(&mut server, &uri, source, "farkını", json!(["refactor"]));
        assert_eq!(actions.as_array().unwrap().len(), 1);
        assert_eq!(actions[0]["kind"], "refactor.rewrite");
        assert_eq!(
            actions[0]["edit"]["documentChanges"],
            json!([{
                "textDocument": { "uri": uri, "version": 7 },
                "edits": [{
                    "range": {
                        "start": { "line": 0, "character": 10 },
                        "end": { "line": 0, "character": 21 }
                    },
                    "newText": "50'yle 3'ün"
                }]
            }])
        );
        let edit = &actions[0]["edit"]["documentChanges"][0]["edits"][0];
        let range = &edit["range"];
        let lines = LineIndex::new(source);
        let start = lines.offset(source, position(&range["start"]).unwrap());
        let end = lines.offset(source, position(&range["end"]).unwrap());
        let mut rewritten = source.to_owned();
        rewritten.replace_range(start..end, edit["newText"].as_str().unwrap());
        assert_eq!(output(source), "47\n");
        assert_eq!(output(&rewritten), output(source));
        open(&mut server, &connection, &client, &uri, 8, &rewritten);
        assert_eq!(
            action(&mut server, &uri, &rewritten, "farkını", Value::Null),
            json!([])
        );
    }

    #[test]
    fn rechecks_the_imported_definition_before_offering_an_edit() {
        let (connection, client) = Connection::memory();
        let mut server = Server::new().unwrap();
        let directory = tempfile::tempdir().unwrap();
        let module = directory.path().join("işaret.kip");
        let uri = test_uri(&directory.path().join("reorder.kip"));
        let source = "işareti yükle.\n(3'ün 5'le işaretini) yaz.\n";
        fs::write(&module, "(bu tam-sayıyla) (şu tam-sayının) işareti, bu.\n").unwrap();
        open(&mut server, &connection, &client, &uri, 1, source);
        let actions = action(&mut server, &uri, source, "işaretini", Value::Null);
        assert_eq!(
            actions[0]["edit"]["documentChanges"][0]["edits"][0]["newText"],
            "5'le 3'ün"
        );
        fs::write(&module, "(şu tam-sayının) (bu tam-sayıyla) işareti, bu.\n").unwrap();
        assert_eq!(
            action(&mut server, &uri, source, "işaretini", Value::Null),
            json!([])
        );
    }

    #[test]
    fn leaves_trivia_nonliteral_evaluation_and_ambiguous_calls_in_place() {
        let (connection, client) = Connection::memory();
        let mut server = Server::new().unwrap();
        let uri = "file:///reorder.kip";
        for (source, head) in [
            ("(3'ün (* öğe *) 5'le farkını) yaz.", "farkını"),
            ("((3'ün) 5'le farkını) yaz.", "farkını"),
            (
                "(kancanın sepetle farkını) yaz.\nkanca, 1'dir.\nsepet, 2'dir.",
                "farkını",
            ),
            (
                "(bu tam-sayıyla) (şu tam-sayının) (o tam-sayıda) farkı, 9'dur.\n(3'ün 5'le farkını) yaz.",
                "farkını",
            ),
            (
                "(bu tam-sayıyla) (şu tam-sayının) (o tam-sayının) işareti, 9'dur.\n(3'ün 5'le 4'ün işaretini) yaz.",
                "işaretini",
            ),
        ] {
            open(&mut server, &connection, &client, uri, 1, source);
            assert_eq!(
                action(&mut server, uri, source, head, Value::Null),
                json!([]),
                "{source}"
            );
        }
    }
}
