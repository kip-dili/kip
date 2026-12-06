mod client;

use std::fs;
use std::path::Path;
use std::time::Duration;

use kip::source::LineIndex;
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};

use self::client::{Client, RESPONSE_TIMEOUT};
use super::{Suite, TestResult, project_root, read_optional};

#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Spec {
    diagnostics_at_least: usize,
    diagnostics_after_change_at_most: Option<usize>,
    diagnostics_after_append_at_least: Option<usize>,
    diagnostics_after_revert_at_most: Option<usize>,
    diagnostic_message_contains: Vec<String>,
    formatting_edits: bool,
    formatting_noop: bool,
    hover: bool,
    hover_at: Option<Position>,
    hover_contains: Vec<String>,
    hover_equals: Option<String>,
    hover_not_contains: Vec<String>,
    hover_checks: Vec<HoverCheck>,
    completion_includes: Vec<String>,
    completion_at: Option<Position>,
    cache: bool,
    cache_reuse: bool,
    did_change_append: Option<String>,
    did_change_revert_to_original: bool,
    did_change_append_charwise: bool,
    definition_at: Option<DefinitionQuery>,
    type_definition_at: Option<DefinitionQuery>,
    document_highlight_at: Option<HighlightQuery>,
}

#[derive(Clone, Copy, Debug, Default, Deserialize, Serialize)]
struct Position {
    line: usize,
    character: usize,
}

#[derive(Deserialize)]
struct HoverCheck {
    at: Position,
    #[serde(default)]
    contains: Vec<String>,
    equals: Option<String>,
    #[serde(default, rename = "notContains")]
    not_contains: Vec<String>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct DefinitionQuery {
    #[serde(flatten)]
    at: Position,
    at_least: Option<usize>,
    expected_line: Option<u64>,
    expected_character: Option<u64>,
    uri_contains: Option<String>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct HighlightQuery {
    #[serde(flatten)]
    at: Position,
    expected_ranges: Vec<[u64; 3]>,
}

pub fn fixture(suite: &Suite, path: &Path) -> TestResult {
    let source = fs::read_to_string(project_root().join(path))?;
    let spec_path = project_root().join(path.with_extension("json"));
    let spec: Spec = match read_optional(&spec_path)? {
        // Decode the object first to accept the repeated keys in existing fixtures.
        Some(json) => serde_json::from_str::<Value>(&json)
            .and_then(serde_json::from_value)
            .map_err(|error| format!("Invalid LSP spec {}: {error}", spec_path.display()))?,
        None => Spec::default(),
    };
    let directory = tempfile::tempdir()?;
    let path = directory
        .path()
        .join(path.file_name().expect("fixture has a filename"));
    fs::write(&path, &source)?;
    let cache = path.with_extension("iz");
    let path = path.to_string_lossy().replace('\\', "/");
    let uri = if path.starts_with('/') {
        format!("file://{path}")
    } else {
        format!("file:///{path}")
    };

    let save = spec.cache || spec.cache_reuse;
    session(suite, &uri, &source, &spec, save)?;
    if save && !cache.is_file() {
        return Err(format!("The server did not write {}", cache.display()).into());
    }
    if spec.cache_reuse {
        let before = fs::metadata(&cache)?.modified()?;
        session(suite, &uri, &source, &spec, false)?;
        let after = fs::metadata(&cache)?.modified()?;
        if before != after {
            return Err("The second LSP session rewrote the cache".into());
        }
    }
    Ok(())
}

fn session(suite: &Suite, uri: &str, source: &str, spec: &Spec, save: bool) -> TestResult {
    let mut client = Client::start(suite, project_root())?;
    client.request(
        "initialize",
        json!({"processId": null, "rootUri": uri, "capabilities": {}, "workspaceFolders": null}),
    )?;
    client.notify("initialized", json!({}))?;
    client.notify(
        "textDocument/didOpen",
        json!({
            "textDocument": {"uri": uri, "languageId": "kip", "version": 1, "text": source}
        }),
    )?;

    let diagnostics = diagnostics_at_least(&mut client, uri, spec.diagnostics_at_least)?;
    for expected in &spec.diagnostic_message_contains {
        if !diagnostics.iter().any(|diagnostic| {
            diagnostic["message"]
                .as_str()
                .is_some_and(|text| text.contains(expected))
        }) {
            return Err(format!(
                "Expected a diagnostic containing {expected:?}, got {diagnostics:?}"
            )
            .into());
        }
    }
    if let Some(suffix) = &spec.did_change_append {
        let mut version = append_text(
            &mut client,
            uri,
            source,
            suffix,
            spec.did_change_append_charwise,
        )?;
        if let Some(expected) = spec.diagnostics_after_append_at_least {
            diagnostics_at_least(&mut client, uri, expected)?;
        }
        if let Some(expected) = spec.diagnostics_after_change_at_most {
            diagnostics_at_most(&mut client, uri, expected, false)?;
        }
        if spec.did_change_revert_to_original {
            version += 1;
            client.notify("textDocument/didChange", json!({
                "textDocument": {"uri": uri, "version": version}, "contentChanges": [{"text": source}]
            }))?;
            if let Some(expected) = spec.diagnostics_after_revert_at_most {
                diagnostics_at_most(&mut client, uri, expected, true)?;
            }
        }
    }

    if spec.formatting_edits {
        formatting(&mut client, uri, false)?;
    }
    if spec.formatting_noop {
        formatting(&mut client, uri, true)?;
    }
    if spec.hover {
        hover(
            &mut client,
            uri,
            spec.hover_at.unwrap_or_default(),
            &spec.hover_contains,
            spec.hover_equals.as_deref(),
            &spec.hover_not_contains,
        )?;
    }
    for check in &spec.hover_checks {
        hover(
            &mut client,
            uri,
            check.at,
            &check.contains,
            check.equals.as_deref(),
            &check.not_contains,
        )?;
    }
    if !spec.completion_includes.is_empty() {
        let response = position_request(
            &mut client,
            "completion",
            uri,
            spec.completion_at.unwrap_or_default(),
        )?;
        let items = response.as_array().or_else(|| response["items"].as_array());
        for expected in &spec.completion_includes {
            if !items
                .is_some_and(|items| items.iter().any(|item| item["label"] == expected.as_str()))
            {
                return Err(format!("Completion omitted {expected:?}: {response}").into());
            }
        }
    }
    if let Some(query) = &spec.definition_at {
        definition(&mut client, "definition", uri, query)?;
    }
    if let Some(query) = &spec.type_definition_at {
        definition(&mut client, "typeDefinition", uri, query)?;
    }
    if let Some(query) = &spec.document_highlight_at {
        highlights(&mut client, uri, query)?;
    }
    if save {
        client.notify(
            "textDocument/didSave",
            json!({"textDocument": {"uri": uri}}),
        )?;
    }
    // The server processes didSave before replying to shutdown.
    client.finish()
}

fn append_text(
    client: &mut Client,
    uri: &str,
    source: &str,
    suffix: &str,
    charwise: bool,
) -> TestResult<usize> {
    let append = |client: &mut Client, version, current: &str, text: &str| -> TestResult {
        let end = LineIndex::new(current).position(current, current.len());
        let end = Position {
            line: end.line,
            character: end.character,
        };
        client.notify("textDocument/didChange", json!({
            "textDocument": {"uri": uri, "version": version},
            "contentChanges": [{"range": {"start": end, "end": end}, "rangeLength": 0, "text": text}]
        }))
    };
    if charwise {
        let mut current = source.to_owned();
        let mut version = 1;
        for ch in suffix.chars() {
            version += 1;
            append(client, version, &current, ch.encode_utf8(&mut [0; 4]))?;
            current.push(ch);
        }
        Ok(version)
    } else {
        append(client, 2, source, suffix)?;
        Ok(2)
    }
}

fn diagnostics_at_least(client: &mut Client, uri: &str, expected: usize) -> TestResult<Vec<Value>> {
    let diagnostics = client
        .diagnostics(uri, RESPONSE_TIMEOUT)?
        .ok_or("Timed out waiting for diagnostics")?;
    if diagnostics.len() < expected {
        return Err(
            format!("Expected at least {expected} diagnostics, got {diagnostics:?}").into(),
        );
    }
    Ok(diagnostics)
}

fn diagnostics_at_most(
    client: &mut Client,
    uri: &str,
    expected: usize,
    required: bool,
) -> TestResult {
    let timeout = Duration::from_secs(if required { 5 } else { 2 });
    match client.diagnostics(uri, timeout)? {
        Some(diagnostics) if diagnostics.len() > expected => {
            Err(format!("Expected at most {expected} diagnostics, got {diagnostics:?}").into())
        }
        None if required => {
            Err("Expected diagnostics notification after reverting the edit".into())
        }
        _ => Ok(()),
    }
}

fn formatting(client: &mut Client, uri: &str, empty: bool) -> TestResult {
    let result = client.request(
        "textDocument/formatting",
        json!({
            "textDocument": {"uri": uri}, "options": {"tabSize": 2, "insertSpaces": true}
        }),
    )?;
    if result
        .as_array()
        .is_none_or(|edits| edits.is_empty() != empty)
    {
        return Err(format!("Unexpected formatting edits: {result}").into());
    }
    Ok(())
}

fn position_request(
    client: &mut Client,
    method: &str,
    uri: &str,
    position: Position,
) -> TestResult<Value> {
    client.request(
        &format!("textDocument/{method}"),
        json!({
            "textDocument": {"uri": uri}, "position": position
        }),
    )
}

fn hover(
    client: &mut Client,
    uri: &str,
    position: Position,
    contains: &[String],
    equals: Option<&str>,
    excludes: &[String],
) -> TestResult {
    let response = position_request(client, "hover", uri, position)?;
    let text = response["contents"]["value"]
        .as_str()
        .ok_or_else(|| format!("Missing hover content: {response}"))?;
    for expected in contains {
        if !text.contains(expected) {
            return Err(format!("Hover omitted {expected:?}: {text}").into());
        }
    }
    for unexpected in excludes {
        if text.contains(unexpected) {
            return Err(format!("Hover contained {unexpected:?}: {text}").into());
        }
    }
    if let Some(expected) = equals
        && text != expected
    {
        return Err(format!("Expected hover {expected:?}, got {text:?}").into());
    }
    Ok(())
}

fn definition(client: &mut Client, method: &str, uri: &str, query: &DefinitionQuery) -> TestResult {
    let response = position_request(client, method, uri, query.at)?;
    let locations = match &response {
        Value::Array(locations) => locations.as_slice(),
        Value::Object(_) => std::slice::from_ref(&response),
        _ => &[],
    };
    let limit = query.at_least.unwrap_or(1);
    if locations.len() < limit {
        return Err(format!("Expected at least {limit} {method} locations, got {response}").into());
    }
    let expected_uri = query.uri_contains.as_deref().unwrap_or(uri);
    if !locations.iter().any(|location| {
        location["uri"]
            .as_str()
            .or_else(|| location["targetUri"].as_str())
            .is_some_and(|actual| actual.contains(expected_uri))
    }) {
        return Err(
            format!("Expected {method} URI containing {expected_uri:?}, got {response}").into(),
        );
    }
    if (query.expected_line.is_some() || query.expected_character.is_some())
        && !locations.iter().any(|location| {
            let range = location.get("range").unwrap_or(&location["targetRange"]);
            query
                .expected_line
                .is_none_or(|line| range["start"]["line"].as_u64() == Some(line))
                && query
                    .expected_character
                    .is_none_or(|character| range["start"]["character"].as_u64() == Some(character))
        })
    {
        return Err(format!(
            "Expected {method} at line {:?}, column {:?}, got {response}",
            query.expected_line, query.expected_character
        )
        .into());
    }
    Ok(())
}

fn highlights(client: &mut Client, uri: &str, query: &HighlightQuery) -> TestResult {
    let response = position_request(client, "documentHighlight", uri, query.at)?;
    let ranges = response
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(|value| {
            let range = &value["range"];
            Some([
                range["start"]["line"].as_u64()?,
                range["start"]["character"].as_u64()?,
                range["end"]["character"].as_u64()?,
            ])
        })
        .collect::<Vec<_>>();
    if ranges.len() != query.expected_ranges.len()
        || query
            .expected_ranges
            .iter()
            .any(|range| !ranges.contains(range))
    {
        return Err(format!(
            "Expected highlights {:?}, got {ranges:?}",
            query.expected_ranges
        )
        .into());
    }
    Ok(())
}
