use std::collections::VecDeque;

use rayon::prelude::*;
use rustc_hash::{FxHashMap, FxHashSet};

use super::analysis::Analysis;
use super::constraints::kind_of_type;
use super::each_field_write;
use super::names::shape_of_type;
use super::syntax::is_bounds_test;
use crate::emit::headers::Keeping;
use crate::go_traversal::{self, Walk};
use crate::syntax::{GoDeclaration, GoExpression, GoPackage, GoStatement, GoType};

/// Declarations rewritten while the entries were found, with the entry each was rewritten
/// under: the rewrite stands if that entry is the final one.
type Rewritten = FxHashMap<usize, (Option<Entry>, GoDeclaration)>;

/// What each declaration was seen to write into the fields assumed to fit, by site, while the
/// entries were found, with the entry it was analysed under: it stands if that entry is the
/// final one.
pub(super) type Observed = FxHashMap<usize, (Option<Entry>, FxHashMap<usize, bool>)>;

/// Whether a declaration is worth interpreting: it has a test or a division to prove, or it
/// calls an internal function whose parameters facts can bound. One that is not still calls
/// its internal callees with nothing known.
pub(super) struct Plan {
    pub(super) interpret: bool,
    /// Whether it has a test or a division to rewrite, rather than only calls to give facts.
    pub(super) rewrites: bool,
    callees: Vec<String>,
}

/// The functions of the program, and those whose every call it can see.
pub(super) struct FunctionTable {
    pub(super) signatures: FxHashMap<String, FunctionSignature>,
    pub(super) internal: FxHashSet<String>,
    pub(super) fields: FxHashSet<String>,
}

#[derive(Clone)]
pub(super) struct FunctionSignature {
    pub(super) parameters: Vec<GoType>,
    pub(super) result: Option<GoType>,
}

/// What every call of a function gives its parameters, as constraints between places.
#[derive(Clone, PartialEq, Debug, Default)]
pub(super) struct Entry(pub(super) FxHashMap<(Place, Place), i64>);

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub(super) enum Place {
    Zero,
    Parameter(usize),
    /// The length of an array parameter: `len(xs)`, or `len(*xs)` for a pointer.
    Length(usize),
}

/// How often a function's entry may grow before its changing constraints are dropped.
const WIDEN_ENTRY_AFTER: usize = 3;

/// How many declarations waiting each thread analyses ahead of their turn.
const SPECULATED_PER_THREAD: usize = 4;

/// A declaration's analysis: the facts its calls give, the declaration rewritten when it
/// rewrites, and its field writes when fields are assumed to fit.
struct Analysed {
    calls: FxHashMap<String, Entry>,
    copy: Option<GoDeclaration>,
    observations: Option<FxHashMap<usize, bool>>,
}

/// What the analyses ahead of their turn read.
struct Ahead<'a, 'k> {
    plans: &'a [Plan],
    keeping: &'a Keeping<'k>,
    pending: &'a VecDeque<usize>,
    entries: &'a FxHashMap<String, Entry>,
    ahead: usize,
}

impl FunctionTable {
    pub(super) fn of(
        declarations: &mut [GoDeclaration],
        fields: FxHashSet<String>,
    ) -> FunctionTable {
        Functions::of(declarations).table(fields)
    }

    pub(super) fn plan(&self, declaration: &mut GoDeclaration) -> Plan {
        struct Scan<'p> {
            program: &'p FunctionTable,
            rewrites: bool,
            calls_bounded: bool,
            callees: Vec<String>,
        }
        impl Walk for Scan<'_> {
            fn statement(&mut self, statement: &mut GoStatement) {
                match statement {
                    GoStatement::If { condition, .. } => self.rewrites |= is_bounds_test(condition),
                    GoStatement::Define { values, .. } => {
                        self.rewrites |= values.iter().any(is_bounds_test)
                    }
                    _ => {}
                }
                go_traversal::statement(self, statement);
            }

            fn expression(&mut self, value: &mut GoExpression) {
                if let GoExpression::Call { function, .. } = value {
                    match &**function {
                        GoExpression::Qualified { .. } => {
                            self.rewrites |= matches!(
                                function.name_in(GoPackage::Prim),
                                Some("IntMod" | "IntDiv")
                            )
                        }
                        GoExpression::Identifier(callee)
                            if self.program.internal.contains(callee) =>
                        {
                            let parameters = &self.program.signatures[callee].parameters;
                            let bounded = parameters.iter().any(|type_| {
                                kind_of_type(type_).is_some() || shape_of_type(type_).is_some()
                            });
                            self.calls_bounded |= bounded;
                            self.callees.push(callee.clone());
                        }
                        _ => {}
                    }
                }
                go_traversal::expression(self, value);
            }
        }
        let callees = vec![];
        let mut scan = Scan { program: self, rewrites: false, calls_bounded: false, callees };
        go_traversal::declaration(&mut scan, declaration);
        if !self.fields.is_empty() {
            let mut writes = false;
            each_field_write(declaration, &self.fields, &mut |_, _| writes = true);
            let interpret = scan.calls_bounded || writes;
            return Plan { interpret, rewrites: false, callees: scan.callees };
        }
        let interpret = scan.rewrites || scan.calls_bounded;
        Plan { interpret, rewrites: scan.rewrites, callees: scan.callees }
    }

    /// The facts every call gives each internal function's parameters: a fixpoint over the
    /// calls, starting from the functions anything may call.
    pub(super) fn entries(
        &self,
        declarations: &mut [GoDeclaration],
        plans: &[Plan],
        keeping: &Keeping<'_>,
    ) -> (FxHashMap<String, Entry>, Rewritten, Observed) {
        let numbered = declarations.iter().enumerate();
        let positions = numbered.filter_map(|(position, declaration)| match declaration {
            GoDeclaration::Function { name, .. } => Some((name.clone(), position)),
            _ => None,
        });
        let positions: FxHashMap<String, usize> = positions.collect();
        let mut entries: FxHashMap<String, Entry> = FxHashMap::default();
        // A call from code not interpreted gives nothing: the entry knows nothing either.
        for plan in plans {
            if !plan.interpret {
                for callee in &plan.callees {
                    entries.insert(callee.clone(), Entry::default());
                }
            }
        }
        let mut updates: FxHashMap<String, usize> = FxHashMap::default();
        // Callers first, so that most functions are interpreted once, under their final entry.
        let pending = (0..declarations.len()).filter(|position| plans[*position].interpret);
        let mut pending: VecDeque<usize> = pending.collect();
        pending.make_contiguous().sort_by_key(|position| {
            matches!(&declarations[*position], GoDeclaration::Function { name, .. }
                if self.internal.contains(name.as_str()))
        });
        let mut rewritten = Rewritten::default();
        let mut observed = Observed::default();
        let mut queued: Vec<bool> = plans.iter().map(|plan| plan.interpret).collect();
        let ahead = SPECULATED_PER_THREAD * rayon::current_num_threads();
        let mut analysed: FxHashMap<usize, Analysed> = FxHashMap::default();
        while let Some(&position) = pending.front() {
            let Some(entry) = self.entry_of(&declarations[position], &entries) else {
                pending.pop_front();
                queued[position] = false;
                continue;
            };
            if !analysed.contains_key(&position) {
                let ahead = Ahead { plans, keeping, pending: &pending, entries: &entries, ahead };
                self.analyse_ahead(declarations, ahead, &mut analysed);
            }
            pending.pop_front();
            queued[position] = false;
            let Analysed { calls, copy, observations } =
                analysed.remove(&position).expect("invariant violated: the next one is analysed");
            if let Some(observations) = observations {
                observed.insert(position, (entry.clone(), observations));
            }
            if let Some(copy) = copy {
                rewritten.insert(position, (entry, copy));
            }
            for (callee, facts) in calls {
                let merged = match entries.get(&callee) {
                    None => facts,
                    Some(old) => {
                        let joined = old.join(&facts);
                        if updates.get(&callee).copied().unwrap_or(0) >= WIDEN_ENTRY_AFTER {
                            old.widen(&joined)
                        } else {
                            joined
                        }
                    }
                };
                if entries.get(&callee) == Some(&merged) {
                    continue;
                }
                *updates.entry(callee.clone()).or_default() += 1;
                entries.insert(callee.clone(), merged);
                let Some(&callee_position) = positions.get(&callee) else { continue };
                analysed.remove(&callee_position);
                if plans[callee_position].interpret && !queued[callee_position] {
                    queued[callee_position] = true;
                    pending.push_back(callee_position);
                }
            }
        }
        (entries, rewritten, observed)
    }

    /// The analyses of the next `ahead` declarations waiting, under the entries they have now,
    /// side by side: each stands while its entry stays as it is.
    fn analyse_ahead(
        &self,
        declarations: &mut [GoDeclaration],
        ahead: Ahead<'_, '_>,
        analysed: &mut FxHashMap<usize, Analysed>,
    ) {
        let Ahead { plans, keeping, pending, entries, ahead } = ahead;
        let waiting =
            pending.iter().take(ahead).filter(|position| !analysed.contains_key(position));
        let waiting = waiting.filter_map(|&position| {
            let entry = self.entry_of(&declarations[position], entries)?;
            Some((position, entry))
        });
        let mut waiting: Vec<(usize, Option<Entry>)> = waiting.collect();
        waiting.sort_unstable_by_key(|(position, _)| *position);
        let positions: Vec<usize> = waiting.iter().map(|(position, _)| *position).collect();
        let picked = disjoint(declarations, &positions).into_iter().zip(waiting);
        let picked: Vec<_> = picked.collect();
        let found = picked.into_par_iter().map(|(declaration, (position, entry))| {
            let rewrites = plans[position].rewrites;
            let mut analysis = Analysis::new(self, keeping, rewrites);
            if !self.fields.is_empty() {
                analysis.observations = Some(FxHashMap::default());
            }
            let copy = match rewrites {
                true => {
                    let mut copy = declaration.clone();
                    analysis.declaration(&mut copy, entry);
                    Some(copy)
                }
                false => {
                    analysis.declaration(declaration, entry);
                    None
                }
            };
            let observations = analysis.observations;
            (position, Analysed { calls: analysis.calls, copy, observations })
        });
        let found: Vec<(usize, Analysed)> = found.collect();
        analysed.extend(found);
    }

    /// The facts to analyse a declaration under: none for code anything may run, the calls'
    /// for an internal function, and nothing at all for one no call reaches.
    pub(super) fn entry_of(
        &self,
        declaration: &GoDeclaration,
        entries: &FxHashMap<String, Entry>,
    ) -> Option<Option<Entry>> {
        match declaration {
            GoDeclaration::Function { name, .. } if self.internal.contains(name.as_str()) => {
                entries.get(name).map(|entry| Some(entry.clone()))
            }
            GoDeclaration::Function { .. } | GoDeclaration::Variable { .. } => Some(None),
            _ => None,
        }
    }
}

impl Entry {
    pub(super) fn join(&self, other: &Entry) -> Entry {
        let mut joined = FxHashMap::default();
        for (key, value) in &self.0 {
            if let Some(other) = other.0.get(key) {
                joined.insert(*key, (*value).max(*other));
            }
        }
        Entry(joined)
    }

    /// The constraints of `self` that `joined` keeps as they were.
    fn widen(&self, joined: &Entry) -> Entry {
        let kept = self.0.iter().filter(|(key, value)| joined.0.get(key) == Some(value));
        Entry(kept.map(|(key, value)| (*key, *value)).collect())
    }
}

/// The program's functions, and those that code the analysis does not follow may call: a
/// function declared twice, used as a value or named in a Go text.
pub(super) struct Functions {
    names: Vec<String>,
    signatures: FxHashMap<String, FunctionSignature>,
    called_unseen: FxHashSet<String>,
}

impl Functions {
    pub(super) fn of(declarations: &mut [GoDeclaration]) -> Functions {
        let mut signatures = FxHashMap::default();
        let mut names = vec![];
        for declaration in declarations.iter() {
            if let GoDeclaration::Function { name, parameters, result, .. } = declaration {
                let parameters = parameters.iter().map(|(_, type_)| type_.clone()).collect();
                let signature = FunctionSignature { parameters, result: result.clone() };
                signatures.insert(name.clone(), signature);
                names.push(name.clone());
            }
        }
        let mut counts: FxHashMap<&str, usize> = FxHashMap::default();
        names.iter().for_each(|name| *counts.entry(name).or_default() += 1);
        let twice = counts.into_iter().filter(|&(_, count)| count > 1).map(|(name, _)| name);
        let mut called_unseen: FxHashSet<String> = twice.map(str::to_string).collect();
        called_unseen.extend(mentioned_in_texts(declarations, &names));
        called_unseen.extend(used_as_values(declarations));
        Functions { names, signatures, called_unseen }
    }

    /// The table of the functions, those it can see every call of being internal; with `fields`
    /// assumed to fit, exported functions are internal too.
    pub(super) fn table(&self, fields: FxHashSet<String>) -> FunctionTable {
        let internal = self.names.iter().filter(|name| {
            let unexported = name.chars().next().is_some_and(|first| !first.is_uppercase());
            (unexported || !fields.is_empty())
                && !matches!(name.as_str(), "main" | "init")
                && !self.called_unseen.contains(name.as_str())
        });
        let internal = internal.cloned().collect();
        FunctionTable { signatures: self.signatures.clone(), internal, fields }
    }
}

/// The function names that some Go text of the program contains anywhere, as `contains` finds
/// them: inside another word too.
fn mentioned_in_texts(declarations: &[GoDeclaration], names: &[String]) -> FxHashSet<String> {
    let texts = declarations.par_iter().filter_map(|declaration| match declaration {
        GoDeclaration::Source { template, .. } => Some(*template),
        GoDeclaration::Written { source, .. } => Some(source.as_str()),
        _ => None,
    });
    let texts: Vec<&str> = texts.collect();
    if texts.is_empty() {
        return FxHashSet::default();
    }
    let (words, others): (Vec<&str>, Vec<&str>) =
        names.iter().map(String::as_str).partition(|name| is_word(name));
    let longest = words.iter().map(|name| name.len()).max().unwrap_or(0);
    let words: FxHashSet<&str> = words.into_iter().collect();
    let found = texts.par_iter().map(|text| {
        let mut found: FxHashSet<&str> =
            others.iter().copied().filter(|name| text.contains(name)).collect();
        found.extend(names_inside_words(text, &words, longest));
        found
    });
    let found: Vec<FxHashSet<&str>> = found.collect();
    found.into_iter().flatten().map(str::to_string).collect()
}

/// The `names`, each made of word characters only, that occur in `text`: an occurrence lies
/// inside one run of word characters, so each run's substrings up to the longest name's length
/// are looked up.
fn names_inside_words<'n>(
    text: &str,
    names: &FxHashSet<&'n str>,
    longest: usize,
) -> FxHashSet<&'n str> {
    let runs = text.split(|character: char| !is_word_char(character));
    let runs: FxHashSet<&str> = runs.filter(|run| !run.is_empty()).collect();
    let mut found = FxHashSet::default();
    for run in runs {
        let starts = run.char_indices().map(|(start, _)| start);
        for start in starts {
            let rest = &run[start..];
            let ends = rest.char_indices().map(|(end, character)| end + character.len_utf8());
            for end in ends.take_while(|&end| end <= longest) {
                if let Some(name) = names.get(&rest[..end]) {
                    found.insert(*name);
                }
            }
        }
    }
    found
}

fn is_word_char(character: char) -> bool {
    character.is_alphanumeric() || character == '_'
}

/// Whether the name is a nonempty run of word characters.
fn is_word(name: &str) -> bool {
    !name.is_empty() && name.chars().all(is_word_char)
}

/// The functions some code refers to other than by calling them.
fn used_as_values(declarations: &mut [GoDeclaration]) -> FxHashSet<String> {
    struct Values(FxHashSet<String>);
    impl Walk for Values {
        fn expression(&mut self, value: &mut GoExpression) {
            match value {
                GoExpression::Call { function, arguments } => {
                    if !matches!(&**function, GoExpression::Identifier(_)) {
                        self.expression(function);
                    }
                    arguments.iter_mut().for_each(|argument| self.expression(argument));
                }
                GoExpression::Identifier(name) => {
                    self.0.insert(name.clone());
                }
                _ => go_traversal::expression(self, value),
            }
        }
    }
    let values = declarations.par_iter_mut().map(|declaration| {
        let mut values = Values(FxHashSet::default());
        go_traversal::declaration(&mut values, declaration);
        values.0
    });
    values.reduce(FxHashSet::default, |mut all, some| {
        all.extend(some);
        all
    })
}

/// The declarations at `positions`, in increasing order, each borrowed on its own.
fn disjoint<'d>(
    declarations: &'d mut [GoDeclaration],
    positions: &[usize],
) -> Vec<&'d mut GoDeclaration> {
    let mut picked = Vec::with_capacity(positions.len());
    let mut rest = declarations;
    let mut offset = 0;
    for &position in positions {
        let (_, from) = rest.split_at_mut(position - offset);
        let (first, after) = from.split_at_mut(1);
        picked.push(&mut first[0]);
        rest = after;
        offset = position + 1;
    }
    picked
}
