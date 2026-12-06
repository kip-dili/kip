//! Module loading and the library entry points shared by Kip front ends.
use std::collections::{HashMap, HashSet};
use std::fmt;
use std::fs;
use std::hash::{DefaultHasher, Hash, Hasher};
use std::io::{self, BufRead, Write};
use std::path::{Path, PathBuf};
use std::rc::Rc;

use serde::{Deserialize, Serialize};

use crate::ast::{Expression, Statement};
use crate::morphology::Morphology;
use crate::names::NameResolver;
use crate::parser::{ParseContext, ParseError, Parser};
use crate::render::Renderer;
use crate::runtime::{EvalError, Runtime, Value};
pub use crate::source::Language;
use crate::source::{Span, display_location};
use crate::typecheck::{CheckUnit, Checked, Checker, OverloadFailure, TypeError, TypeErrorKind};

const LIBRARY: &[(&str, &str)] = &[
    ("giriş.kip", include_str!("../lib/giriş.kip")),
    ("temel.kip", include_str!("../lib/temel.kip")),
    (
        "temel/doğruluk.kip",
        include_str!("../lib/temel/doğruluk.kip"),
    ),
    (
        "temel/tam-sayı.kip",
        include_str!("../lib/temel/tam-sayı.kip"),
    ),
    (
        "temel/ondalık-sayı.kip",
        include_str!("../lib/temel/ondalık-sayı.kip"),
    ),
    ("temel/dizge.kip", include_str!("../lib/temel/dizge.kip")),
    (
        "temel/karakter.kip",
        include_str!("../lib/temel/karakter.kip"),
    ),
    ("temel/liste.kip", include_str!("../lib/temel/liste.kip")),
    ("temel/küme.kip", include_str!("../lib/temel/küme.kip")),
    ("temel/sözlük.kip", include_str!("../lib/temel/sözlük.kip")),
    ("temel/etki.kip", include_str!("../lib/temel/etki.kip")),
];
pub(crate) const BUILTIN_ROOT: &str = "<kip>";

#[derive(Debug)]
pub struct Error {
    pub path: PathBuf,
    pub kind: ErrorKind,
    pub source: Option<String>,
}

#[derive(Debug)]
pub enum ErrorKind {
    Io(io::Error),
    Parse(Box<ParseError>),
    Type(Box<TypeError>),
    Evaluate(Box<EvalError>),
    ModuleMissing(PathBuf),
    ImportMissing { relative: PathBuf, span: Span },
}

impl Error {
    pub fn localized(&self, language: Language) -> impl fmt::Display + '_ {
        struct Localized<'a>(&'a Error, Language);
        impl fmt::Display for Localized<'_> {
            fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
                if self.1 == Language::English {
                    let error = self.0;
                    match &error.kind {
                        ErrorKind::Io(io) if io.kind() == io::ErrorKind::NotFound => {
                            return write!(f, "File not found: {}", error.path.display());
                        }
                        ErrorKind::Parse(parse) => {
                            error.display_location(f)?;
                            return write!(f, "Parse error: {}", parse.english());
                        }
                        ErrorKind::Evaluate(eval) => {
                            return f.write_str(&eval.english());
                        }
                        ErrorKind::ModuleMissing(relative)
                        | ErrorKind::ImportMissing { relative, .. } => {
                            return write!(f, "Module not found: {}", relative.display());
                        }
                        _ => (),
                    }
                }
                self.0.fmt(f)
            }
        }
        Localized(self, language)
    }

    pub(crate) fn span(&self) -> Option<Span> {
        match &self.kind {
            ErrorKind::Parse(error) => Some(error.span),
            ErrorKind::Type(error) => Some(error.span),
            ErrorKind::Evaluate(error) => Some(error.span),
            ErrorKind::Io(_) | ErrorKind::ModuleMissing(_) | ErrorKind::ImportMissing { .. } => {
                None
            }
        }
    }

    pub(crate) fn check_span(&self) -> Option<Span> {
        match self.kind {
            ErrorKind::ImportMissing { span, .. } => Some(span),
            _ => self.span(),
        }
    }

    fn display_location(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        display_location(f, &self.path, self.source.as_deref().zip(self.span()))
    }
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.display_location(f)?;
        match &self.kind {
            ErrorKind::Io(error) => error.fmt(f),
            ErrorKind::Parse(error) => write!(f, "Sözdizim hatası: {error}"),
            ErrorKind::Type(error) => {
                error.fmt(f)?;
                if let (Some(source), Some(span)) = (&self.source, error.related) {
                    let line = crate::source::LineIndex::new(source)
                        .position(source, span.start)
                        .line
                        + 1;
                    write!(f, "\nİlgili konum: {}:{line}", self.path.display())?;
                }
                Ok(())
            }
            ErrorKind::Evaluate(error) => error.fmt(f),
            ErrorKind::ModuleMissing(relative) | ErrorKind::ImportMissing { relative, .. } => {
                write!(f, "{} bulunamadı.", relative.display())
            }
        }
    }
}

impl std::error::Error for Error {}

#[derive(Debug, Clone, Deserialize, Serialize)]
pub struct SourceStatement {
    pub path: Rc<PathBuf>,
    pub source: Rc<str>,
    pub statement: Statement,
    pub primary: bool,
}

pub(crate) struct SourceIssue {
    pub error: Error,
    pub import_span: Option<Span>,
}

#[derive(Default)]
pub(crate) struct RecoveredSource {
    pub statements: Vec<SourceStatement>,
    pub issues: Vec<SourceIssue>,
    pub imports: HashMap<Rc<PathBuf>, Span>,
}

pub(crate) struct CheckReport {
    pub checked: Vec<Checked>,
    pub overload_failures: Vec<OverloadFailure>,
    pub error: Option<Error>,
}

#[derive(Deserialize, Serialize)]
struct ModuleCache {
    key: u64,
    graph: ModuleGraph,
    statements: Vec<SourceStatement>,
    #[serde(skip_deserializing, skip_serializing_if = "Option::is_none")]
    editor: Option<crate::cache::EditorSnapshot>,
}

#[derive(Default, Deserialize, Serialize)]
struct ModuleGraph {
    dependencies: Vec<(PathBuf, Rc<str>)>,
    imports: Vec<ModuleImport>,
}

#[derive(Deserialize, Serialize)]
struct ModuleImport {
    importer: PathBuf,
    relative: PathBuf,
    resolved: PathBuf,
}

pub struct Engine<I, O> {
    pub runtime: Runtime<I, O>,
    pub context: ParseContext,
    pub names: NameResolver<'static>,
    pub dictionary: &'static Morphology,
    pub checker: Checker,
    pub include_dirs: Vec<PathBuf>,
    pub language: Language,
    loaded: HashSet<PathBuf>,
    loading: HashSet<PathBuf>,
    building: Option<ModuleGraph>,
}

impl<I: BufRead, O: Write> Engine<I, O> {
    pub fn new(input: I, output: O) -> io::Result<Self> {
        let dictionary = Morphology::bundled()?;
        Ok(Self {
            runtime: Runtime::new(input, output),
            context: ParseContext::default(),
            names: NameResolver::new(dictionary),
            dictionary,
            checker: Checker::default(),
            include_dirs: Vec::new(),
            language: Language::default(),
            loaded: HashSet::new(),
            loading: HashSet::new(),
            building: None,
        })
    }

    pub fn prelude(&mut self) -> Result<(), Error> {
        let statements = self.prepare_prelude()?;
        self.execute(statements, false).map(|_| ())
    }

    pub fn prepare_prelude(&mut self) -> Result<Vec<SourceStatement>, Error> {
        let entry = Path::new(BUILTIN_ROOT).join("giriş.kip");
        if self.loaded.contains(&entry) {
            return Ok(Vec::new());
        }
        // Only replay this snapshot into a fresh scope. Parsing a prelude into
        // an existing scope can change how ambiguous names are read.
        let cache = if self.context.names.is_empty() {
            prelude_cache_path()
        } else {
            None
        };
        if let Some(statements) = cache
            .as_deref()
            .and_then(|cache| restore_prelude(cache, &entry))
        {
            for unit in &statements {
                self.context.insert(&unit.statement);
            }
            self.loaded.extend(
                LIBRARY
                    .iter()
                    .map(|(path, _)| Path::new(BUILTIN_ROOT).join(path)),
            );
            return Ok(statements);
        }
        let mut statements = Vec::new();
        self.load_resolved_file(entry, true, &mut statements)?;
        if let Some(cache) = cache
            && let Some(parent) = cache.parent()
            && fs::create_dir_all(parent).is_ok()
        {
            let parsed = statements
                .iter()
                .map(|unit| (&unit.path, &unit.statement))
                .collect::<Vec<_>>();
            let _ = crate::cache::write_json(&cache, &parsed);
        }
        Ok(statements)
    }

    pub fn file(&mut self, path: &Path, show_definitions: bool) -> Result<(), Error> {
        let statements = self.prepare_file(path)?;
        self.execute(statements, show_definitions).map(|_| ())
    }

    /// Type-check a source file and persist its parsed module graph for later runs.
    pub fn build_file(&mut self, path: &Path) -> Result<(), Error> {
        let path =
            module_path(path).map_err(|error| source_error(path, "", ErrorKind::Io(error)))?;
        let key = self.module_key();
        self.building = Some(ModuleGraph::default());
        let statements = self.prepare_file(&path);
        let mut graph = self.building.take().unwrap();
        let statements = statements?;
        self.check_statements(&statements)?;
        if !graph.dependencies.is_empty()
            && let Some(cache_path) = crate::cache::sidecar_path(&path)
        {
            graph.dependencies.sort_unstable_by(|a, b| a.0.cmp(&b.0));
            crate::cache::with_module_lock(&cache_path, || {
                let editor = crate::cache::read_editor(&cache_path).filter(|editor| {
                    graph
                        .dependencies
                        .iter()
                        .any(|(file, source)| *file == path && source.as_ref() == editor.source)
                });
                let cache = ModuleCache {
                    key,
                    graph,
                    statements,
                    editor,
                };
                crate::cache::write_json(&cache_path, &cache)
            })
            .map_err(|error| source_error(&path, "", ErrorKind::Io(error)))?;
        }
        Ok(())
    }

    pub fn prepare_file(&mut self, path: &Path) -> Result<Vec<SourceStatement>, Error> {
        if path.file_name().is_some_and(|name| name == "giriş.kip")
            && path.parent().is_some_and(|directory| {
                LIBRARY.iter().all(|(name, expected)| {
                    fs::read_to_string(directory.join(name)).is_ok_and(|file| &file == expected)
                })
            })
        {
            return self.prepare_prelude();
        }
        let mut statements = Vec::new();
        self.load_resolved_file(resolved_module_path(path)?, true, &mut statements)?;
        Ok(statements)
    }

    fn load_resolved_file(
        &mut self,
        path: PathBuf,
        primary: bool,
        statements: &mut Vec<SourceStatement>,
    ) -> Result<(), Error> {
        let built_in = path.strip_prefix(BUILTIN_ROOT).ok();
        if self.loaded.contains(&path) || !self.loading.insert(path.clone()) {
            return Ok(());
        }
        if built_in.is_none()
            && let Some(cache) = self.restore_module(&path)
        {
            for mut unit in cache.statements {
                self.context.insert(&unit.statement);
                unit.primary = primary && *unit.path == path;
                statements.push(unit);
            }
            self.loaded.extend(
                cache
                    .graph
                    .dependencies
                    .iter()
                    .map(|(path, _)| path.clone()),
            );
            self.loaded.extend(
                cache
                    .graph
                    .imports
                    .iter()
                    .map(|import| &import.resolved)
                    .filter(|path| path.starts_with(BUILTIN_ROOT))
                    .cloned(),
            );
            if let Some(build) = &mut self.building {
                build.dependencies.extend(cache.graph.dependencies);
                build.imports.extend(cache.graph.imports);
            }
            self.loading.remove(&path);
            return Ok(());
        }
        let result = self.load_contents(&path, built_in, primary, statements);
        self.loading.remove(&path);
        if result.is_ok() {
            self.loaded.insert(path);
        }
        result
    }

    fn load_contents(
        &mut self,
        path: &Path,
        built_in: Option<&Path>,
        primary: bool,
        statements: &mut Vec<SourceStatement>,
    ) -> Result<(), Error> {
        let source = match built_in {
            Some(relative) => library_contents(relative)
                .ok_or_else(|| Error {
                    path: path.to_owned(),
                    kind: ErrorKind::ModuleMissing(relative.to_owned()),
                    source: None,
                })?
                .into(),
            None => Rc::from(fs::read_to_string(path).map_err(|error| Error {
                path: path.to_owned(),
                kind: ErrorKind::Io(error),
                source: None,
            })?),
        };
        if built_in.is_none()
            && let Some(build) = &mut self.building
        {
            // Bind the cached AST to the bytes supplied to the parser.
            build
                .dependencies
                .push((path.to_owned(), Rc::clone(&source)));
        }
        self.collect_source(source, path, primary, statements)
    }

    pub fn expression(&mut self, source: &str) -> Result<Rc<Value>, Error> {
        let path = Path::new("Kip");
        let parsed = self.parse_repl_expression(source, path)?;
        self.runtime
            .evaluate(&parsed)
            .map_err(|error| source_error(path, source, ErrorKind::Evaluate(Box::new(error))))
    }

    pub fn expression_type(&mut self, source: &str) -> Result<Checked, Error> {
        let path = Path::new("Kip");
        let expression = self.parse_repl_expression(source, path)?;
        self.checker
            .expression(&expression)
            .map_err(|error| source_error(path, source, ErrorKind::Type(error)))
    }

    fn parse_repl_expression(&mut self, source: &str, path: &Path) -> Result<Expression, Error> {
        Parser::new(source)
            .and_then(|parser| parser.repl_expression(&mut self.names, &mut self.context))
            .map_err(|error| source_error(path, source, ErrorKind::Parse(Box::new(error))))
    }

    pub fn statements(
        &mut self,
        source: &str,
        path: &Path,
        show: bool,
    ) -> Result<Option<Rc<Value>>, Error> {
        let statements = self.prepare_source(source, path)?;
        self.execute(statements, show)
    }

    pub fn prepare_source(
        &mut self,
        source: &str,
        path: &Path,
    ) -> Result<Vec<SourceStatement>, Error> {
        self.with_open_source(path, |engine| {
            let mut statements = Vec::new();
            engine.collect_source(source.into(), path, true, &mut statements)?;
            Ok(statements)
        })
    }

    pub(crate) fn prepare_source_recovering(&mut self, text: &str, path: &Path) -> RecoveredSource {
        self.with_open_source(path, |engine| engine.collect_source_recovering(text, path))
    }

    fn with_open_source<T>(&mut self, path: &Path, collect: impl FnOnce(&mut Self) -> T) -> T {
        // A file reached through an import cycle is already being collected
        // from the editor buffer. Loading it again would mix in its disk version.
        let active = module_path(path)
            .ok()
            .filter(|path| self.loading.insert(path.clone()));
        let result = collect(self);
        if let Some(path) = active {
            self.loading.remove(&path);
        }
        result
    }

    fn collect_source_recovering(&mut self, text: &str, path: &Path) -> RecoveredSource {
        let path = Rc::new(path.to_owned());
        let source: Rc<str> = text.into();
        let (mut parser, lex_error) = Parser::new_recovering(&source);
        let mut recovered = RecoveredSource::default();
        let parse_issue = |error| SourceIssue {
            error: Error {
                path: path.as_ref().clone(),
                kind: ErrorKind::Parse(Box::new(error)),
                source: None,
            },
            import_span: None,
        };
        while let Some(statement) = parser.next_recovering(&mut self.names, &mut self.context) {
            match statement {
                Ok(statement) => {
                    let import_span = match &statement {
                        Statement::Import { module, .. } => Some(module.annotation.span),
                        _ => None,
                    };
                    let first = recovered.statements.len();
                    if let Err(error) = self.collect_statement(
                        &source,
                        &path,
                        true,
                        statement,
                        &mut recovered.statements,
                    ) {
                        recovered.issues.push(SourceIssue { error, import_span });
                    }
                    if let Some(span) = import_span {
                        for unit in &recovered.statements[first..] {
                            recovered.imports.entry(unit.path.clone()).or_insert(span);
                        }
                    }
                }
                Err(error) => {
                    let interrupted = lex_error.is_some()
                        && error.span.start == source.len()
                        && matches!(error.kind, crate::parser::ParseErrorKind::Expected("nokta"));
                    if !interrupted {
                        recovered.issues.push(parse_issue(error));
                    }
                }
            }
        }
        recovered.issues.extend(lex_error.map(parse_issue));
        recovered
    }

    fn collect_source(
        &mut self,
        source: Rc<str>,
        path: &Path,
        primary: bool,
        units: &mut Vec<SourceStatement>,
    ) -> Result<(), Error> {
        let path = Rc::new(path.to_owned());
        let mut parser = Parser::new(&source)
            .map_err(|error| source_error(&path, &source, ErrorKind::Parse(Box::new(error))))?;
        loop {
            let Some(statement) = parser
                .next_statement(&mut self.names, &mut self.context)
                .map_err(|error| source_error(&path, &source, ErrorKind::Parse(Box::new(error))))?
            else {
                return Ok(());
            };
            self.collect_statement(&source, &path, primary, statement, units)?;
        }
    }

    fn collect_statement(
        &mut self,
        source: &Rc<str>,
        path: &Rc<PathBuf>,
        primary: bool,
        statement: Statement,
        units: &mut Vec<SourceStatement>,
    ) -> Result<(), Error> {
        if let Statement::Import { directory, module } = &statement {
            let mut relative = PathBuf::new();
            for segment in directory {
                relative.push(segment.as_ref());
            }
            relative.push(format!("{}.kip", module.identifier));
            let imported = self.resolve_module(path, &relative).ok_or_else(|| {
                source_error(
                    path,
                    source,
                    ErrorKind::ImportMissing {
                        relative: relative.clone(),
                        span: module.annotation.span,
                    },
                )
            })?;
            let resolved = resolved_module_path(&imported)?;
            if let Some(build) = &mut self.building {
                build.imports.push(ModuleImport {
                    importer: path.as_ref().clone(),
                    relative,
                    resolved: resolved.clone(),
                });
            }
            self.load_resolved_file(resolved, false, units)?;
        } else {
            units.push(SourceStatement {
                path: Rc::clone(path),
                source: Rc::clone(source),
                statement,
                primary,
            });
        }
        Ok(())
    }

    fn execute(
        &mut self,
        statements: Vec<SourceStatement>,
        show: bool,
    ) -> Result<Option<Rc<Value>>, Error> {
        self.check_statements(&statements)?;
        let previous_file = self.runtime.current_file.clone();
        let result = (|| {
            let mut last = None;
            for unit in statements {
                if !unit.path.starts_with(BUILTIN_ROOT) && unit.path.is_absolute() {
                    self.runtime.current_file = Some(unit.path.as_ref().clone());
                } else {
                    self.runtime.current_file = previous_file.clone();
                }
                let status = (show && unit.primary)
                    .then(|| self.definition_status(&unit.statement))
                    .flatten();
                last = self.runtime.statement(unit.statement).map_err(|error| {
                    source_error(
                        &unit.path,
                        &unit.source,
                        ErrorKind::Evaluate(Box::new(error)),
                    )
                })?;
                if let Some(status) = status {
                    writeln!(self.runtime.output(), "{status}").map_err(|error| {
                        source_error(&unit.path, &unit.source, ErrorKind::Io(error))
                    })?;
                }
            }
            Ok(last)
        })();
        self.runtime.current_file = previous_file;
        result
    }

    pub fn check_statements(&mut self, statements: &[SourceStatement]) -> Result<(), Error> {
        self.check_group(statements, None, |_| {}, None)
    }

    #[cfg(all(target_arch = "x86_64", target_os = "linux"))]
    pub(crate) fn check_with_calls(
        &mut self,
        statements: &[SourceStatement],
        offset: usize,
    ) -> Result<Vec<Checked>, Error> {
        let mut checked = Vec::with_capacity(statements.len());
        self.check_group(statements, Some(offset), |unit| checked.push(unit), None)?;
        Ok(checked)
    }

    pub(crate) fn check_with_report(
        &mut self,
        statements: &[SourceStatement],
        offset: usize,
    ) -> CheckReport {
        let mut checked = Vec::with_capacity(statements.len());
        let mut overload_failures = Vec::new();
        let error = self
            .check_group(
                statements,
                Some(offset),
                |unit| checked.push(unit),
                Some(&mut overload_failures),
            )
            .err();
        CheckReport {
            checked,
            overload_failures,
            error,
        }
    }

    fn check_group(
        &mut self,
        statements: &[SourceStatement],
        offset: Option<usize>,
        mut on_checked: impl FnMut(Checked),
        mut overload_failures: Option<&mut Vec<OverloadFailure>>,
    ) -> Result<(), Error> {
        let mut next = self.checker.clone();
        let (start, unit_at): (usize, fn(usize) -> CheckUnit) = match offset {
            Some(offset) => (offset, CheckUnit::Indexed),
            None => (
                next.reserve_unindexed_units(statements.len()),
                CheckUnit::Unindexed,
            ),
        };
        for (index, unit) in statements.iter().enumerate() {
            next.predeclare_unit(unit_at(start + index), &unit.statement);
        }
        for (index, unit) in statements.iter().enumerate() {
            let unit_id = unit_at(start + index);
            let checked = next
                .check_unit(unit_id, &unit.statement)
                .map_err(|mut error| {
                    if let Some(failures) = overload_failures.as_deref_mut() {
                        // A failed check leaves the predeclared scope intact.
                        next.trace_failed_unit(unit_id, &unit.statement, failures);
                    }
                    match &mut error.kind {
                        TypeErrorKind::NoConstructor(name) => {
                            *name = self.names.normalize_possessive(name)
                        }
                        TypeErrorKind::NoOverload(name) => {
                            if let Some(stem) = name.name.strip_suffix("ne") {
                                if !stem.is_empty() {
                                    *name = name.with_name(format!("{stem}'n"));
                                }
                            } else {
                                let inflected = Renderer::new(&mut self.names)
                                    .inflect_name(name, crate::ast::Case::Genitive);
                                *name = crate::ast::Identifier::simple(inflected);
                            }
                        }
                        _ => (),
                    }
                    source_error(&unit.path, &unit.source, ErrorKind::Type(error))
                })?;
            on_checked(checked);
        }
        self.checker = next;
        Ok(())
    }

    fn resolve_module(&self, path: &Path, relative: &Path) -> Option<PathBuf> {
        if path.starts_with(BUILTIN_ROOT) {
            return library_contents(relative).map(|_| Path::new(BUILTIN_ROOT).join(relative));
        }
        if let Some(candidate) = path
            .parent()
            .into_iter()
            .flat_map(Path::ancestors)
            .map(|parent| parent.join(relative))
            .find(|candidate| candidate.is_file())
        {
            return Some(candidate);
        }
        if library_contents(relative).is_some() {
            return Some(Path::new(BUILTIN_ROOT).join(relative));
        }
        self.include_dirs
            .iter()
            .map(|directory| directory.join(relative))
            .find(|candidate| candidate.is_file())
    }

    fn definition_status(&mut self, statement: &Statement) -> Option<String> {
        let defined = self.language.text("tanımlandı.", "defined.");
        let (name, parameters, infinitive, action) = match statement {
            Statement::Type { name, .. } | Statement::PrimitiveType { name, .. } => {
                let suffix = self.language.text("tipi tanımlandı.", "type defined.");
                return Some(format!("{} {suffix}", name.identifier));
            }
            Statement::Value { name, .. } => return Some(format!("{} {defined}", name.identifier)),
            Statement::Function {
                name,
                parameters,
                infinitive,
                result,
                ..
            } => {
                let action = if result.is_some() {
                    self.language.text("yüklendi.", "loaded.")
                } else {
                    defined
                };
                (name, parameters, infinitive, action)
            }
            Statement::PrimitiveFunction {
                name,
                parameters,
                infinitive,
                ..
            } => (name, parameters, infinitive, defined),
            _ => return None,
        };
        let signature =
            Renderer::new(&mut self.names).signature(&name.identifier, parameters, *infinitive);
        Some(format!("{signature} {action}"))
    }

    pub fn reset_parser(&mut self, context: ParseContext) {
        self.context = context;
        self.loaded.retain(|path| path.starts_with(BUILTIN_ROOT));
    }

    fn module_key(&self) -> u64 {
        let mut hash = DefaultHasher::new();
        parser_fingerprint().hash(&mut hash);
        hash_sorted(self.context.names.iter(), &mut hash);
        hash_sorted(self.context.type_parameters.iter(), &mut hash);
        hash_sorted(self.context.types.iter(), &mut hash);
        hash_sorted(self.context.functions.iter(), &mut hash);
        hash_sorted(self.context.constructors.iter(), &mut hash);
        hash_sorted(self.loaded.iter(), &mut hash);
        self.include_dirs.hash(&mut hash);
        hash.finish()
    }

    fn restore_module(&self, path: &Path) -> Option<ModuleCache> {
        let file = fs::File::open(crate::cache::sidecar_path(path)?).ok()?;
        let cache: ModuleCache = serde_json::from_reader(io::BufReader::new(file)).ok()?;
        if cache.key != self.module_key()
            || !cache
                .graph
                .dependencies
                .iter()
                .any(|(dependency, _)| dependency == path)
        {
            return None;
        }
        for import in &cache.graph.imports {
            let selected = self.resolve_module(&import.importer, &import.relative)?;
            if resolved_module_path(&selected).ok()? != import.resolved {
                return None;
            }
        }
        for (file, previous) in &cache.graph.dependencies {
            if (file != path && self.loading.contains(file))
                || fs::read_to_string(file).ok()?.as_str() != previous.as_ref()
            {
                return None;
            }
        }
        Some(cache)
    }

    pub fn modules(&self) -> Vec<&Path> {
        let mut modules = self.loaded.iter().map(PathBuf::as_path).collect::<Vec<_>>();
        modules.sort_unstable();
        modules
    }
}

fn hash_sorted<T: Hash + Ord>(items: impl Iterator<Item = T>, state: &mut impl Hasher) {
    let mut items = items.collect::<Vec<_>>();
    items.sort_unstable();
    items.hash(state);
}

fn module_path(path: &Path) -> io::Result<PathBuf> {
    match fs::canonicalize(path) {
        // WASI hosts can expose files without supporting canonicalization.
        Err(error) if error.kind() == io::ErrorKind::Unsupported => std::path::absolute(path),
        result => result,
    }
}

fn resolved_module_path(path: &Path) -> Result<PathBuf, Error> {
    if path.starts_with(BUILTIN_ROOT) {
        return Ok(path.to_owned());
    }
    module_path(path).map_err(|error| Error {
        path: path.to_owned(),
        kind: ErrorKind::Io(error),
        source: None,
    })
}

fn prelude_cache_path() -> Option<PathBuf> {
    let directory = std::env::var_os("KIP_CACHE_DIR")
        .map(PathBuf::from)
        .or_else(|| {
            std::env::var_os("XDG_CACHE_HOME")
                .map(PathBuf::from)
                .or_else(|| {
                    std::env::var_os("HOME")
                        .map(|directory| PathBuf::from(directory).join(".cache"))
                })
                .map(|directory| directory.join("kip"))
        })?;
    Some(directory.join(format!("prelude-rust-{:016x}.json", parser_fingerprint())))
}

fn parser_fingerprint() -> u64 {
    use std::sync::OnceLock;
    static FINGERPRINT: OnceLock<u64> = OnceLock::new();
    *FINGERPRINT.get_or_init(|| {
        let mut fingerprint = DefaultHasher::new();
        LIBRARY.hash(&mut fingerprint);
        for source in [
            include_str!("ast.rs"),
            include_str!("lexer.rs"),
            include_str!("morphology.rs"),
            include_str!("morphology/table.rs"),
            include_str!("names.rs"),
            include_str!("parser.rs"),
            include_str!("parser/expressions.rs"),
            include_str!("parser/types.rs"),
            include_str!("engine.rs"),
        ] {
            source.hash(&mut fingerprint);
        }
        env!("KIP_TRMORPH_FINGERPRINT").hash(&mut fingerprint);
        fingerprint.finish()
    })
}

fn restore_prelude(cache: &Path, entry: &Path) -> Option<Vec<SourceStatement>> {
    let file = fs::File::open(cache).ok()?;
    let statements: Vec<(Rc<PathBuf>, Statement)> =
        serde_json::from_reader(io::BufReader::new(file)).ok()?;
    let sources = LIBRARY
        .iter()
        .map(|(name, source)| (Path::new(BUILTIN_ROOT).join(name), Rc::<str>::from(*source)))
        .collect::<HashMap<_, _>>();
    statements
        .into_iter()
        .map(|(path, statement)| {
            Some(SourceStatement {
                source: Rc::clone(sources.get(path.as_path())?),
                primary: path.as_path() == entry,
                path,
                statement,
            })
        })
        .collect()
}

fn library_contents(relative: &Path) -> Option<&'static str> {
    LIBRARY
        .iter()
        .find_map(|(path, source)| (*relative == *Path::new(path)).then_some(*source))
}

fn source_error(path: &Path, source: &str, kind: ErrorKind) -> Error {
    Error {
        path: path.to_owned(),
        kind,
        source: Some(source.into()),
    }
}
