//! Pure lets moved into the branches that use them. `let error = Left (…)` that a following `if`
//! or `case` returns on its failure paths only is built on those paths: each branch that uses the
//! binding gets its own copy, placed as deep as the paths that do not use it allow, and a path
//! that never uses it builds nothing.
//!
//! Only a value that may be evaluated later or not at all moves ([`is_movable_along_its_path`], running no
//! effect and calling no function that might), and it moves across nothing that runs an effect
//! (an effect's sequence, a binding or a condition that runs one), so no effect is reordered.

use rustc_hash::{FxHashMap, FxHashSet};

use super::Simplifier;
use crate::foreign::{Foreign, Operator};
use crate::monomorphic::traversal::{
    for_each_alternative_child, for_each_child_mut, mentions_local, rename_local, visit,
};
use crate::monomorphic::{Binding, Expression, ExpressionKind, FunctionId, Guarded, LocalId};
use crate::purity::{KnownFunctions, is_movable_along_its_path, is_within_size, runs_effect};

/// A value copied into more than one branch is at most this many nodes.
const COPIED_SIZE: usize = 40;

impl Simplifier<'_> {
    /// Every pure let of the expression moved into the branches that use it. The lets inside go
    /// first, so that a binding an inner one uses is needed only where that one ends up:
    /// `where refused = updated account f ledger { … }` leaves the update on the refusing paths.
    pub(super) fn sink_lets(&mut self, expression: &mut Expression) {
        for_each_child_mut(expression, &mut |child| self.sink_lets(child));
        if let ExpressionKind::Let { bindings, body } = &mut expression.kind
            && !is_recursive_group(bindings)
            && bindings.iter().all(|binding| !runs_effect(self, &binding.value))
        {
            let mut kept = vec![];
            for binding in std::mem::take(bindings).into_iter().rev() {
                match self.sinkable(&binding, body) {
                    true => self.sink(binding, body),
                    false => kept.push(binding),
                }
            }
            kept.reverse();
            *bindings = kept;
            if bindings.is_empty() {
                let monotype = expression.monotype;
                let kind = std::mem::replace(&mut expression.kind, ExpressionKind::Unit);
                let ExpressionKind::Let { body, .. } = kind else {
                    unreachable!("invariant violated: the expression was just matched as a let")
                };
                *expression = *body;
                debug_assert_eq!(expression.monotype, monotype);
            }
        }
    }

    /// Whether the binding is pure, used by the body on some paths only, and small enough for the
    /// copies it would take.
    fn sinkable(&self, binding: &Binding, body: &Expression) -> bool {
        let id = binding.local.id;
        let branching = branching(binding);
        mentions_local(body, id)
            && !needed_on_every_path(self, body, id, branching)
            && is_movable_along_its_path(&binding.value)
            && calls_only_deferrable_functions(self, &binding.value, 4)
            && (places(self, body, id, branching) == 1
                || is_within_size(&binding.value, COPIED_SIZE))
    }

    /// The body with the binding placed at each point that leads only to its uses, or its value
    /// where that point is the use itself. The first copy keeps the binding's local; every other
    /// copy binds fresh locals.
    fn sink(&mut self, binding: Binding, body: &mut Expression) {
        let mut copies = 0;
        self.place(&binding, body, &mut copies);
    }

    fn place(&mut self, binding: &Binding, expression: &mut Expression, copies: &mut usize) {
        let id = binding.local.id;
        if !mentions_local(expression, id) {
            return;
        }
        let branching = branching(binding);
        if needed_on_every_path(self, expression, id, branching) {
            let copy = self.copy(binding, expression, *copies);
            *copies += 1;
            if matches!(expression.kind, ExpressionKind::Local(local) if local == copy.local.id) {
                super::substitute_in_place(expression, copy.local.id, &copy.value, self.monotypes);
                return;
            }
            let monotype = expression.monotype;
            let placeholder = Expression::new(ExpressionKind::Unit, monotype);
            let mut inner = std::mem::replace(expression, placeholder);
            if branching == Branching::PerBranch && is_only_scrutinee(&inner, copy.local.id) {
                super::substitute_in_place(&mut inner, copy.local.id, &copy.value, self.monotypes);
                let fuel = std::mem::replace(&mut self.fuel, 1);
                *expression = self.expression(inner);
                self.fuel = fuel;
                return;
            }
            *expression = Expression::new(
                ExpressionKind::Let { bindings: vec![copy], body: Box::new(inner) },
                monotype,
            );
            return;
        }
        match &mut expression.kind {
            ExpressionKind::If { then, otherwise, .. } => {
                self.place(binding, then, copies);
                self.place(binding, otherwise, copies);
            }
            ExpressionKind::Case { alternatives, .. } => {
                for alternative in alternatives {
                    match &mut alternative.body {
                        Guarded::Unconditional(body) => self.place(binding, body, copies),
                        Guarded::Guards(branches) => {
                            for branch in branches {
                                self.place(binding, &mut branch.body, copies);
                            }
                        }
                    }
                }
            }
            ExpressionKind::Let { body, .. } => self.place(binding, body, copies),
            ExpressionKind::Foreign { foreign, arguments } if is_short_circuit(foreign) => {
                self.place(binding, &mut arguments[1], copies)
            }
            _ => unreachable!("invariant violated: only a branching expression leaves a use out"),
        }
    }

    /// The binding for one more place: after the first, its local and the binders of its value
    /// are fresh, and the place refers to the fresh local.
    fn copy(&mut self, binding: &Binding, place: &mut Expression, copies: usize) -> Binding {
        if copies == 0 {
            return binding.clone();
        }
        let mut renaming = FxHashMap::default();
        let mut value = binding.value.clone();
        self.rename(&mut value, &mut renaming);
        let local = self.fresh(&binding.local);
        rename_local(place, binding.local.id, local.id);
        Binding { local, value }
    }
}

/// Whether every way through the expression uses the local, or reaches a point this pass cannot
/// move it past. A lambda that captures it uses it.
fn needed_on_every_path(
    known: &impl KnownFunctions,
    expression: &Expression,
    id: LocalId,
    branching: Branching,
) -> bool {
    match &expression.kind {
        ExpressionKind::If { condition, then, otherwise } => {
            mentions_local(condition, id)
                || runs_effect(known, condition)
                || (branching == Branching::Shared
                    && needed_on_every_path(known, then, id, branching)
                    && needed_on_every_path(known, otherwise, id, branching))
        }
        ExpressionKind::Case { scrutinees, alternatives } => {
            scrutinees
                .iter()
                .any(|scrutinee| mentions_local(scrutinee, id) || runs_effect(known, scrutinee))
                || alternatives.iter().any(|alternative| match &alternative.body {
                    Guarded::Unconditional(_) => false,
                    Guarded::Guards(branches) => branches.iter().any(|branch| {
                        branch.guards.iter().any(|guard| {
                            mentions_local(guard.value(), id) || runs_effect(known, guard.value())
                        })
                    }),
                })
                || (branching == Branching::Shared
                    && alternatives.iter().all(|alternative| match &alternative.body {
                        Guarded::Unconditional(body) => {
                            needed_on_every_path(known, body, id, branching)
                        }
                        Guarded::Guards(branches) => branches
                            .iter()
                            .all(|branch| needed_on_every_path(known, &branch.body, id, branching)),
                    }))
        }
        ExpressionKind::Let { bindings, body } => {
            is_recursive_group(bindings)
                || bindings.iter().any(|binding| {
                    mentions_local(&binding.value, id) || runs_effect(known, &binding.value)
                })
                || needed_on_every_path(known, body, id, branching)
        }
        ExpressionKind::Foreign { foreign, arguments } if is_short_circuit(foreign) => {
            mentions_local(&arguments[0], id) || runs_effect(known, &arguments[0])
        }
        _ => mentions_local(expression, id),
    }
}

/// The number of copies placing the local's binding in the expression takes.
fn places(
    known: &impl KnownFunctions,
    expression: &Expression,
    id: LocalId,
    branching: Branching,
) -> usize {
    if !mentions_local(expression, id) {
        return 0;
    }
    if needed_on_every_path(known, expression, id, branching) {
        return 1;
    }
    match &expression.kind {
        ExpressionKind::If { then, otherwise, .. } => {
            places(known, then, id, branching) + places(known, otherwise, id, branching)
        }
        ExpressionKind::Case { alternatives, .. } => alternatives
            .iter()
            .map(|alternative| match &alternative.body {
                Guarded::Unconditional(body) => places(known, body, id, branching),
                Guarded::Guards(branches) => {
                    branches.iter().map(|branch| places(known, &branch.body, id, branching)).sum()
                }
            })
            .sum(),
        ExpressionKind::Let { body, .. } => places(known, body, id, branching),
        ExpressionKind::Foreign { foreign, arguments } if is_short_circuit(foreign) => {
            places(known, &arguments[1], id, branching)
        }
        _ => 1,
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Branching {
    Shared,
    PerBranch,
}

fn branching(binding: &Binding) -> Branching {
    match binding.value.kind {
        ExpressionKind::Foreign { foreign: Foreign::MaybeIndex, .. }
            if is_within_size(&binding.value, COPIED_SIZE) =>
        {
            Branching::PerBranch
        }
        _ => Branching::Shared,
    }
}

/// Whether every function the value calls may itself be evaluated later or not at all, looked into
/// `depth` calls deep. A call of a local, or of a recursive function other than a library
/// operation whose recursion ends, might not return. Such an operation's body is looked into as
/// well, for the key comparison and the callbacks it calls: each callback it is passed must
/// return too.
fn calls_only_deferrable_functions(
    known: &impl KnownFunctions,
    expression: &Expression,
    depth: usize,
) -> bool {
    let mut deferral = Deferral { known, entered: vec![], callbacks: FxHashSet::default() };
    deferral.calls_only_deferrable_functions(expression, depth)
}

struct Deferral<'k, K> {
    known: &'k K,
    /// The library operations whose bodies are being looked into, whose calls of themselves end.
    entered: Vec<FunctionId>,
    /// The callback parameters of those operations, whose arguments were seen to return.
    callbacks: FxHashSet<LocalId>,
}

impl<K: KnownFunctions> Deferral<'_, K> {
    fn calls_only_deferrable_functions(&mut self, expression: &Expression, depth: usize) -> bool {
        let defined = locals_bound_in(expression);
        let mut deferrable = true;
        visit(expression, &mut |node| {
            let ExpressionKind::Apply { function, arguments } = &node.kind else { return };
            if !deferrable {
                return;
            }
            deferrable = match &function.kind {
                ExpressionKind::Lambda { .. } => true,
                ExpressionKind::Local(id) => {
                    self.callbacks.contains(id)
                        || (self.known.is_terminating_local(*id) && defined.contains(id))
                }
                ExpressionKind::Function(id) if self.known.is_total_library_operation(*id) => {
                    arguments.iter().all(|argument| self.returns_when_called(argument, depth))
                        && self.library_operation_returns(*id, depth)
                }
                ExpressionKind::Function(id) => self.function_returns(*id, depth),
                _ => false,
            };
        });
        deferrable
    }

    /// Whether the argument, should a library operation call it, returns: a lambda is looked into
    /// where it stands, and a local function passed on is one only an operation's own callback.
    fn returns_when_called(&mut self, argument: &Expression, depth: usize) -> bool {
        if !self.known.is_function_valued(argument.monotype) {
            return true;
        }
        match &argument.kind {
            ExpressionKind::Lambda { .. } => true,
            ExpressionKind::Local(id) => self.callbacks.contains(id),
            ExpressionKind::Function(id) if self.known.is_total_library_operation(*id) => {
                self.library_operation_returns(*id, depth)
            }
            ExpressionKind::Function(id) => self.function_returns(*id, depth),
            _ => false,
        }
    }

    fn function_returns(&mut self, id: FunctionId, depth: usize) -> bool {
        let known = self.known;
        depth > 0
            && !known.is_recursive(id)
            && known.known(id).is_some_and(|callee| {
                is_movable_along_its_path(&callee.body)
                    && self.calls_only_deferrable_functions(&callee.body, depth - 1)
            })
    }

    fn library_operation_returns(&mut self, id: FunctionId, depth: usize) -> bool {
        if self.entered.contains(&id) {
            return true;
        }
        let known = self.known;
        let Some(operation) = known.known(id) else { return false };
        if !is_movable_along_its_path(&operation.body) {
            return false;
        }
        let callbacks: Vec<LocalId> = operation
            .parameters
            .iter()
            .filter(|parameter| known.is_function_valued(parameter.monotype))
            .map(|parameter| parameter.id)
            .collect();
        self.entered.push(id);
        self.callbacks.extend(callbacks.iter().copied());
        let returns = self.calls_only_deferrable_functions(&operation.body, depth);
        self.entered.pop();
        for callback in callbacks {
            self.callbacks.remove(&callback);
        }
        returns
    }
}

/// The locals the expression binds, whose values are therefore looked into with it.
fn locals_bound_in(expression: &Expression) -> FxHashSet<LocalId> {
    let mut bound = FxHashSet::default();
    visit(expression, &mut |node| {
        if let ExpressionKind::Let { bindings, .. } = &node.kind {
            bound.extend(bindings.iter().map(|binding| binding.local.id));
        }
    });
    bound
}

fn is_only_scrutinee(expression: &Expression, id: LocalId) -> bool {
    let ExpressionKind::Case { scrutinees, alternatives } = &expression.kind else { return false };
    let is_local = |scrutinee: &Expression| matches!(scrutinee.kind, ExpressionKind::Local(local) if local == id);
    let mentioning = scrutinees.iter().filter(|scrutinee| mentions_local(scrutinee, id)).count();
    let mut mentioned_in_alternatives = false;
    for_each_alternative_child(alternatives, &mut |child| {
        mentioned_in_alternatives = mentioned_in_alternatives || mentions_local(child, id)
    });
    scrutinees.iter().any(is_local) && mentioning == 1 && !mentioned_in_alternatives
}

fn is_short_circuit(foreign: &Foreign) -> bool {
    matches!(foreign, Foreign::Operator(Operator::BooleanAnd | Operator::BooleanOr))
}

/// A let group whose bindings refer to each other, which the simplifier keeps as written.
fn is_recursive_group(bindings: &[Binding]) -> bool {
    bindings.iter().any(|binding| crate::purity::mentions_any(&binding.value, bindings))
}
