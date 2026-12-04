//! Which filters and maps of values change the map they are given in place.
//!
//! `Map.filter p m` and `map f m` answer a new map and leave `m` as it is, so that every version
//! of `m` that is still read stays as it was: a Go map's filter copies the entries it keeps. Where
//! the call is the last use of the only version a local holds, of the map or of a record's field
//! that holds it, nothing can tell the two apart, and the filter deletes from `m` instead, the map
//! of values to the same type overwrites them.
//!
//! Such a call is a write, as an `insert` is, to everything that follows ownership: the borrow
//! summaries, whose callers then give the map up, and the webs, which make it a Go map only when
//! its local is linear. So the call is made a call of a copy of the operation that says so
//! ([`MapOperation::in_place`]), before either looks again. The local is found linear here with
//! the summaries of the program as it was, in which the call only read its map: the webs then
//! check it with the summaries of the program as it is.

use rustc_hash::FxHashMap;
use smol_str::SmolStr;

use super::{Readers, is_linear, read_by, runs_callback_now};
use crate::emit::uniqueness::{Scope, Shapes};
use crate::foreign::{Foreign, Iteration};
use crate::maps::MapOperation;
use crate::monomorphic::traversal::{for_each_child, for_each_child_mut};
use crate::monomorphic::{
    Expression, ExpressionKind, Function, FunctionId, Guard, Guarded, LocalId, Program,
};
use crate::monotype::{MonotypeId, Monotypes};
use crate::ownership::Summaries;

/// Makes every filter and map of values that may change its map in place a call of a copy of its
/// operation that does: the copies are added to the program and to `operations`, and answered
/// with the operation each copies.
pub(super) fn mark_in_place(
    program: &mut Program,
    monotypes: &Monotypes,
    operations: &mut FxHashMap<FunctionId, MapOperation>,
    summaries: &Summaries,
) -> FxHashMap<FunctionId, FunctionId> {
    let mut originals = FxHashMap::default();
    if !operations.values().any(|operation| operation.in_place().is_some()) {
        return originals;
    }
    let shapes = super::map_shapes(program, monotypes, operations);
    let readers = super::readers(program, monotypes, operations, &shapes, summaries);
    let calls = in_place_calls(program, operations, &readers);
    if calls.is_empty() {
        return originals;
    }
    let mut callees: Vec<FunctionId> = calls.values().copied().collect();
    callees.sort_unstable();
    callees.dedup();
    let first = program.functions.len() as u32;
    let copies = callees.into_iter().enumerate().map(|(offset, callee)| {
        let copy = FunctionId(first + offset as u32);
        (callee, copy)
    });
    let copies: FxHashMap<FunctionId, FunctionId> = copies.collect();
    // The calls are found by where they stand, so they are retargeted before the program grows.
    for function in &mut program.functions {
        retarget(&mut function.body, &calls, &copies);
    }
    let mut added: Vec<(FunctionId, FunctionId)> = copies.into_iter().collect();
    added.sort_by_key(|&(_, copy)| copy);
    for (callee, copy) in added {
        let mut function = program.function(callee).clone();
        function.name = SmolStr::new(format!("{}InPlace", function.name));
        program.functions.push(function);
        let Some(in_place) = operations[&callee].in_place() else {
            unreachable!("invariant violated: a copy of an operation that has none in place")
        };
        operations.insert(copy, in_place);
        originals.insert(copy, callee);
    }
    originals
}

/// The calls that may change their map in place, by where they stand, with their callees.
fn in_place_calls(
    program: &Program,
    operations: &FxHashMap<FunctionId, MapOperation>,
    readers: &Readers,
) -> FxHashMap<*const Expression, FunctionId> {
    let mut calls = FxHashMap::default();
    for (index, function) in program.functions.iter().enumerate() {
        if operations.contains_key(&FunctionId(index as u32)) {
            continue;
        }
        let mut finder =
            Finder { operations, scopes: FxHashMap::default(), candidates: vec![], fresh: vec![] };
        finder.function(function);
        let Finder { scopes, candidates, fresh, .. } = finder;
        calls.extend(fresh);
        for candidate in candidates {
            let Some(&scope) = scopes.get(&candidate.local) else { continue };
            let mut shapes = Consuming { program, operations, readers, call: candidate.call };
            if is_linear(&mut shapes, candidate.local, &candidate.path, scope) {
                calls.insert(candidate.call, candidate.callee);
            }
        }
    }
    calls
}

struct Candidate {
    call: *const Expression,
    callee: FunctionId,
    local: LocalId,
    path: Vec<SmolStr>,
}

/// The scope of every local a body binds, and the filters and maps of values of a local, or of
/// a field of one, to values of the same type, and of a map that nothing else holds.
struct Finder<'p> {
    operations: &'p FxHashMap<FunctionId, MapOperation>,
    scopes: FxHashMap<LocalId, Scope<'p>>,
    candidates: Vec<Candidate>,
    /// The copies of a map that an operation or a fold has just made, which nothing else holds.
    fresh: Vec<(*const Expression, FunctionId)>,
}

impl<'p> Finder<'p> {
    fn function(&mut self, function: &'p Function) {
        for parameter in &function.parameters {
            self.scopes.insert(parameter.id, Scope::Expression(&function.body));
        }
        self.expression(&function.body);
    }

    fn expression(&mut self, expression: &'p Expression) {
        match &expression.kind {
            ExpressionKind::Let { bindings, .. } => {
                for binding in bindings {
                    self.scopes.insert(binding.local.id, Scope::Expression(expression));
                }
            }
            ExpressionKind::Lambda { parameters, body } => {
                for parameter in parameters {
                    self.scopes.insert(parameter.id, Scope::Expression(body));
                }
            }
            ExpressionKind::EffectBind { local, body, .. } => {
                self.scopes.insert(local.id, Scope::Run(body));
            }
            ExpressionKind::Case { alternatives, .. } => {
                for alternative in alternatives {
                    let mut locals = vec![];
                    for pattern in &alternative.patterns {
                        super::pattern_locals(pattern, &mut locals);
                    }
                    if let Guarded::Guards(branches) = &alternative.body {
                        for guard in branches.iter().flat_map(|branch| &branch.guards) {
                            if let Guard::Pattern { pattern, .. } = guard {
                                super::pattern_locals(pattern, &mut locals);
                            }
                        }
                    }
                    for local in locals {
                        self.scopes.insert(local.id, Scope::Guarded(&alternative.body));
                    }
                }
            }
            ExpressionKind::Apply { function, arguments } => {
                self.call(expression, function, arguments)
            }
            _ => {}
        }
        for_each_child(expression, &mut |child| self.expression(child));
    }

    fn call(&mut self, call: &'p Expression, function: &Expression, arguments: &[Expression]) {
        let ExpressionKind::Function(callee) = function.kind else { return };
        let Some(&operation) = self.operations.get(&callee) else { return };
        let fits = operation.in_place().is_some()
            && arguments.len() == operation.arity()
            && arguments[1].monotype == call.monotype;
        if !fits {
            return;
        }
        let at = std::ptr::from_ref(call);
        match followed(&arguments[1]) {
            Some((local, path)) => {
                self.candidates.push(Candidate { call: at, callee, local, path })
            }
            None if made_anew(self.operations, &arguments[1]) => self.fresh.push((at, callee)),
            None => {}
        }
    }
}

/// Whether an argument is a map just made, which no local holds: what a map operation that writes
/// answers, or a fold that starts from one.
fn made_anew(operations: &FxHashMap<FunctionId, MapOperation>, argument: &Expression) -> bool {
    match &argument.kind {
        ExpressionKind::Apply { function, arguments } => {
            let ExpressionKind::Function(id) = function.kind else { return false };
            operations.get(&id).is_some_and(|operation| {
                !operation.reads() && !operation.walks() && operation.arity() == arguments.len()
            })
        }
        // `empty`, a value rather than a call.
        ExpressionKind::Function(id) => {
            operations.get(id).is_some_and(|operation| *operation == MapOperation::Empty)
        }
        ExpressionKind::Foreign { foreign: Foreign::Call { boundary, .. }, arguments }
            if boundary.iteration == Some(Iteration::FoldLeft) && arguments.len() == 3 =>
        {
            made_anew(operations, &arguments[1])
        }
        _ => false,
    }
}

/// The local an argument reads, and the labels of the fields it reads off it.
fn followed(argument: &Expression) -> Option<(LocalId, Vec<SmolStr>)> {
    match &argument.kind {
        ExpressionKind::Local(id) => Some((*id, vec![])),
        ExpressionKind::Access { record, label } => {
            let (local, mut path) = followed(record)?;
            path.push(label.clone());
            Some((local, path))
        }
        _ => None,
    }
}

fn retarget(
    expression: &mut Expression,
    calls: &FxHashMap<*const Expression, FunctionId>,
    copies: &FxHashMap<FunctionId, FunctionId>,
) {
    if let Some(callee) = calls.get(&std::ptr::from_ref(expression))
        && let ExpressionKind::Apply { function, .. } = &mut expression.kind
    {
        function.kind = ExpressionKind::Function(copies[callee]);
    }
    for_each_child_mut(expression, &mut |child| retarget(child, calls, copies));
}

/// The linearity framework's view of a body as the webs see it, but for the call followed, which
/// consumes its map.
struct Consuming<'o> {
    program: &'o Program,
    operations: &'o FxHashMap<FunctionId, MapOperation>,
    readers: &'o Readers,
    call: *const Expression,
}

impl Consuming<'_> {
    fn reads(&self, call: &Expression, argument: &Expression) -> bool {
        !std::ptr::eq(call, self.call)
            && read_by(self.program, self.operations, self.readers, call, argument)
    }
}

impl Shapes for Consuming<'_> {
    fn inspects(&mut self, call: &Expression, argument: &Expression) -> bool {
        self.reads(call, argument)
    }

    fn is_spine(&mut self, _cell: MonotypeId, _field: MonotypeId) -> bool {
        false
    }

    fn passes_locals_last(&self) -> bool {
        true
    }

    fn runs_now(&mut self, call: &Expression, callback: &Expression) -> bool {
        runs_callback_now(call, callback)
    }

    fn effects_only_peek(&self) -> bool {
        true
    }

    fn closures_keep_what_they_read(&self) -> bool {
        true
    }

    fn closures_only_read(&self) -> bool {
        true
    }

    fn only_reads(&mut self, call: &Expression, argument: &Expression) -> bool {
        self.reads(call, argument)
    }
}
