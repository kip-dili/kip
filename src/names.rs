//! Resolve Turkish inflections against a lexical scope.
use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use crate::ast::{Case, Expression, ExpressionKind, Identifier};
use crate::morphology::{Morphology, TraversalScratch, strip_case_tags};

pub type Candidate = (Identifier, Case);

const CONDITIONAL_SUFFIXES: &[&str] = &["ysa", "yse", "sa", "se"];
const CONVERB_SUFFIXES: &[&str] = &["ip", "ıp", "up", "üp"];
const COPULA_SUFFIXES: &[&str] = &["dir", "dır", "dur", "dür", "tir", "tır", "tur", "tür"];
const POSSESSIVE_SUFFIXES: &[&str] = &["si", "sı", "su", "sü"];
const GENITIVE_SUFFIXES: &[&str] = &["nın", "nin", "nun", "nün", "ın", "in", "un", "ün"];
const BUFFERED_ACCUSATIVE_SUFFIXES: &[&str] = &["yi", "yı", "yu", "yü", "ni", "nı", "nu", "nü"];

pub struct NameResolver<'a> {
    dictionary: &'a Morphology,
    scratch: TraversalScratch,
    analyses: HashMap<Box<str>, Arc<[String]>>,
    generated: HashMap<Box<str>, Arc<[String]>>,
    possessives: HashMap<Arc<str>, Arc<str>>,
}

impl<'a> NameResolver<'a> {
    pub fn new(dictionary: &'a Morphology) -> Self {
        Self {
            dictionary,
            scratch: TraversalScratch::default(),
            analyses: HashMap::new(),
            generated: HashMap::new(),
            possessives: HashMap::new(),
        }
    }

    pub fn analyze(&mut self, word: &str) -> Arc<[String]> {
        if let Some(analyses) = self.analyses.get(word) {
            return Arc::clone(analyses);
        }
        let analyses: Arc<[String]> = demonstrative(word).map_or_else(
            || self.scratch.analyze(self.dictionary, word).into(),
            |analysis| Arc::from([analysis.to_owned()]),
        );
        self.analyses.insert(word.into(), Arc::clone(&analyses));
        analyses
    }

    pub fn generate(&mut self, analysis: &str) -> Arc<[String]> {
        if let Some(forms) = self.generated.get(analysis) {
            return Arc::clone(forms);
        }
        let forms: Arc<[String]> = self.scratch.generate(self.dictionary, analysis).into();
        self.generated.insert(analysis.into(), Arc::clone(&forms));
        forms
    }

    pub fn normalize_possessive(&mut self, name: &Identifier) -> Identifier {
        if let Some(base) = self.possessives.get(&name.name) {
            return name.with_name(Arc::clone(base));
        }
        let analysis = self.analyze(&name.name);
        let generated = analysis
            .iter()
            .find(|item| item.contains("<p3s>"))
            .map(|item| (self.generate(strip_case_tags(item)), analysis_root(item)));
        let inferred = generated
            .as_ref()
            .map(|(forms, root)| forms.first().map_or(*root, String::as_str))
            .filter(|&candidate| candidate != name.name.as_ref());
        let base: Arc<str> = inferred
            .or_else(|| strip_suffix(&name.name, POSSESSIVE_SUFFIXES))
            .map_or_else(
                || Arc::clone(&name.name),
                |stem| Arc::from(stem.trim_end_matches('\'')),
            );
        self.possessives
            .insert(Arc::clone(&name.name), Arc::clone(&base));
        name.with_name(base)
    }

    pub fn candidates(
        &mut self,
        name: &Identifier,
        scope: &HashSet<Identifier>,
        contextual: bool,
    ) -> Vec<Candidate> {
        use Case::*;
        if contextual && scope.contains(name) {
            return vec![(name.clone(), Nominative)];
        }
        let surface = &name.name;
        let analyses = self.analyze(surface);
        let converb = strip_suffix(surface, CONVERB_SUFFIXES);
        let fallback = converb.into_iter().flat_map(|stem| {
            std::iter::once(stem).chain(stem.strip_suffix('y').filter(|stem| !stem.is_empty()))
        });
        if contextual
            && let Some(stem) = fallback
                .clone()
                .find(|stem| scope.contains(&name.with_name(*stem)))
        {
            return vec![(name.with_name(stem), Nominative)];
        }

        let lower = surface.to_lowercase();
        let copula = copula_root(&lower)
            .filter(|stem| !stem.is_empty())
            .map(|stem| name.with_name(stem));
        let original = self.surface_candidates(name, scope, contextual, &analyses);
        let filter = |candidates: &[Candidate]| {
            let mut matches = candidates
                .iter()
                .filter(|(root, _)| scope.contains(root))
                .cloned()
                .collect::<Vec<_>>();
            matches.extend(
                candidates
                    .iter()
                    .filter(|(_, case)| *case == Conditional)
                    .cloned(),
            );
            dedup(&mut matches);
            matches
        };
        let mut copula_hits = Vec::new();
        if contextual {
            if let Some(stripped) = &copula {
                let mut matching = vec![stripped.clone(), self.normalize_possessive(stripped)];
                if !stripped.qualifiers.is_empty() {
                    matching.push(Identifier::simple(stripped.to_string()));
                }
                matching.retain(|ident| scope.contains(ident));
                copula_hits.extend(matching.into_iter().map(|ident| (ident, Nominative)));
            }
            if converb.is_none() {
                let mut matches = filter(&original);
                matches.extend(copula_hits.iter().cloned());
                if !matches.is_empty() {
                    dedup(&mut matches);
                    return matches;
                }
            }
            if converb.is_some() {
                let stem = analyses
                    .iter()
                    .filter(|item| item.contains("<cv:ip>"))
                    .map(|item| analysis_root(item))
                    .chain(fallback)
                    .map(|stem| name.with_name(stem))
                    .filter(|stem| scope.contains(stem))
                    .min_by_key(|stem| std::cmp::Reverse(stem.name.chars().count()));
                if let Some(ident) = stem {
                    return vec![(ident, Nominative)];
                }
            }
            if !copula_hits.is_empty() {
                dedup(&mut copula_hits);
                return copula_hits;
            }
        }

        if let Some(stripped) = copula {
            let stripped_analyses = self.analyze(&stripped.name);
            let candidates =
                self.surface_candidates(&stripped, scope, contextual, &stripped_analyses);
            if contextual {
                let matches = filter(&candidates);
                if !matches.is_empty() {
                    return matches;
                }
            }
            if !candidates.is_empty() {
                return candidates;
            }
        }
        original
    }

    fn surface_candidates(
        &mut self,
        name: &Identifier,
        scope: &HashSet<Identifier>,
        contextual: bool,
        analyses: &[String],
    ) -> Vec<Candidate> {
        use Case::*;
        let mut candidates = Vec::new();
        for analysis in analyses {
            let case = Case::from_analysis(analysis);
            let base = name.with_name(analysis_root(analysis));
            let allow_root = !analysis.contains("<lik>");
            if allow_root && scope.contains(&base) {
                candidates.push((base, case));
                continue;
            }
            let stem = strip_case_tags(analysis);
            let generated = self.generate(stem);
            let possessive = analysis
                .contains("<p3s>")
                .then(|| self.generate(&format!("{stem}<p3s>")));
            let forms = generated
                .iter()
                .chain(possessive.iter().flat_map(|list| list.iter()));
            let start = candidates.len();
            candidates.extend(forms.map(|form| (name.with_name(form.as_str()), case)));
            if allow_root || candidates.len() == start {
                candidates.push((base, case));
            }
        }
        if !analyses
            .iter()
            .any(|item| item.contains("<p3s>") && item.contains("<acc>"))
            && candidates.iter().any(|(_, case)| *case == Possessive)
        {
            candidates.sort_by_key(|(_, case)| *case != Possessive);
        }
        if let Some(stem) = strip_suffix(&name.name, GENITIVE_SUFFIXES) {
            let stem = stem.trim_end_matches('\'');
            let candidate = (name.with_name(stem), Genitive);
            if !stem.is_empty()
                && (name.name.contains('\'') || stem.chars().take(3).count() <= 2)
                && !candidates.contains(&candidate)
            {
                candidates.insert(0, candidate);
            }
        }
        let known = |ident: &Identifier| !contextual || scope.contains(ident);
        if let Some((base, case)) = strip_bare_case_suffix(name)
            && !analyses.is_empty()
        {
            if known(&base) {
                candidates.push((base.clone(), case));
                if case == Accusative
                    && strip_suffix(&name.name, BUFFERED_ACCUSATIVE_SUFFIXES).is_none()
                {
                    let possessive = self.normalize_possessive(name);
                    if possessive != *name && known(&possessive) {
                        candidates.push((possessive, Possessive));
                    }
                    candidates.push((base.clone(), Possessive));
                }
            }
            if case == Instrumental {
                let possessive = self.normalize_possessive(&base);
                if possessive != base && known(&possessive) {
                    candidates.push((possessive, Instrumental));
                }
            }
        }
        if let Some((base, suffix)) = name.name.rsplit_once('\'') {
            let case = Case::from_explicit_suffix(suffix);
            if case != Nominative && !base.is_empty() {
                let candidate = (name.with_name(base), case);
                if known(&candidate.0) {
                    candidates.push(candidate);
                }
            }
        }
        if let Some(base) = strip_suffix(&name.name, CONDITIONAL_SUFFIXES) {
            candidates.push((name.with_name(base), Conditional));
        }
        dedup(&mut candidates);
        candidates
    }

    pub fn suggest_spelling(&self, word: &str) -> Vec<String> {
        self.dictionary.suggest_spelling(word)
    }

    pub fn suggest_inflections(&self, word: &str) -> Vec<String> {
        self.dictionary.suggest_shorter_inflections(word)
    }
}

pub fn infinitive_root(name: &Identifier) -> Option<Identifier> {
    infinitive_stem(&name.name).map(|root| name.with_name(root))
}

pub(crate) fn infinitive_stem(word: &str) -> Option<&str> {
    strip_suffix(word, &["mak", "mek"])
}

pub fn converb_suffix(surface: &str) -> Option<&str> {
    strip_suffix(surface, CONVERB_SUFFIXES)
}

pub fn conditional_root(surface: &str) -> Option<&str> {
    strip_suffix(surface, CONDITIONAL_SUFFIXES)
}

pub(crate) fn copula_root(surface: &str) -> Option<&str> {
    COPULA_SUFFIXES
        .iter()
        .find_map(|suffix| surface.strip_suffix(suffix))
}

pub fn select_case(candidates: &[Candidate], allow_possessive: bool) -> Case {
    let mut order: Vec<(Case, &Identifier, bool)> = Vec::new();
    for (name, case) in candidates {
        if !allow_possessive && *case == Case::Possessive {
            continue;
        }
        if let Some((_, first, ambiguous)) = order.iter_mut().find(|(seen, _, _)| seen == case) {
            *ambiguous |= *first != name;
        } else {
            order.push((*case, name, false));
        }
    }
    order
        .iter()
        .find(|(_, _, ambiguous)| *ambiguous)
        .or_else(|| order.iter().find(|(case, _, _)| *case != Case::Nominative))
        .map_or(Case::Nominative, |(case, _, _)| *case)
}

pub fn strip_bare_case_suffix(name: &Identifier) -> Option<Candidate> {
    use Case::*;
    const SUFFIXES: &[(Case, &[&str])] = &[
        (Genitive, GENITIVE_SUFFIXES),
        (Instrumental, &["yla", "yle", "la", "le"]),
        (
            Ablative,
            &["nden", "ndan", "nten", "ntan", "den", "dan", "ten", "tan"],
        ),
        (
            Locative,
            &["nde", "nda", "nte", "nta", "de", "da", "te", "ta"],
        ),
        (Dative, &["ne", "na", "ye", "ya", "e", "a"]),
        (
            Accusative,
            &[
                "ni", "nı", "nu", "nü", "yi", "yı", "yu", "yü", "i", "ı", "u", "ü",
            ],
        ),
    ];
    SUFFIXES
        .iter()
        .flat_map(|&(case, group)| group.iter().map(move |suffix| (case, suffix)))
        .find_map(|(case, suffix)| {
            let base = name.name.strip_suffix(suffix)?;
            (base.chars().take(2).count() > 1).then(|| (name.with_name(base), case))
        })
}

fn strip_suffix<'a>(surface: &'a str, suffixes: &[&str]) -> Option<&'a str> {
    suffixes
        .iter()
        .filter_map(|suffix| surface.strip_suffix(suffix))
        .find(|stem| !stem.is_empty())
}

pub(crate) fn analysis_root(analysis: &str) -> &str {
    analysis.split_once('<').map_or(analysis, |(root, _)| root)
}

fn dedup(candidates: &mut Vec<Candidate>) {
    let mut seen = HashSet::with_capacity(candidates.len());
    candidates.retain(|item| seen.insert(item.clone()));
}

fn demonstrative(word: &str) -> Option<&'static str> {
    Some(match word {
        "bu" => "bu<nom>",
        "bunu" => "bu<acc>",
        "buna" => "bu<dat>",
        "bunda" => "bu<loc>",
        "bundan" => "bu<abl>",
        "bunun" => "bu<gen>",
        "bunla" | "bununla" => "bu<ins>",
        "şu" => "şu<nom>",
        "şunu" => "şu<acc>",
        "şuna" => "şu<dat>",
        "şunda" => "şu<loc>",
        "şundan" => "şu<abl>",
        "şunun" => "şu<gen>",
        "şunla" | "şununla" => "şu<ins>",
        "o" => "o<nom>",
        "onu" => "o<acc>",
        "ona" => "o<dat>",
        "onda" => "o<loc>",
        "ondan" => "o<abl>",
        "onun" => "o<gen>",
        "onunla" => "o<ins>",
        _ => return None,
    })
}

pub fn reference_names(expression: &Expression) -> Vec<Identifier> {
    let ExpressionKind::Reference {
        identifier,
        candidates,
    } = &expression.kind
    else {
        return Vec::new();
    };
    let mut names = vec![identifier.clone()];
    let mut add = |name: &Identifier| {
        if !names.contains(name) {
            names.push(name.clone());
        }
    };
    let case = expression.annotation.case;
    for (name, _) in candidates
        .iter()
        .filter(|(_, candidate)| *candidate == case)
    {
        add(name);
    }
    for (name, _) in candidates {
        add(name);
    }
    if let Some(root) = infinitive_root(identifier) {
        add(&root);
    }
    if let Some(root) = converb_suffix(&identifier.name) {
        add(&identifier.with_name(root));
        if let Some(root) = root.strip_suffix('y').filter(|root| !root.is_empty()) {
            add(&identifier.with_name(root));
        }
    }
    if let Some(base) = copula_root(&identifier.name) {
        let root = identifier.with_name(base.trim_end_matches('\''));
        if let Some(infinitive) = infinitive_root(&root) {
            add(&infinitive);
        }
        add(&root);
    }
    if let Some((name, _)) = strip_bare_case_suffix(identifier) {
        add(&name);
    }
    names
}
