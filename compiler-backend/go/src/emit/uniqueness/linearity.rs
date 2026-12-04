//! Whether a local is the only reference to its cells wherever a body uses it.

use std::cell::Cell;

use rustc_hash::{FxHashMap, FxHashSet};
use smol_str::SmolStr;

use super::paths::{Event, Paths};
use crate::monomorphic::traversal::{for_each_child, for_each_guarded_child, mentions_local};
use crate::monomorphic::{
    Expression, ExpressionKind, Guarded, LocalId, Pattern, PatternKind, RecordUpdate,
};
use crate::monotype::MonotypeId;

/// What the framework asks of the program's data layout and of the functions a body calls.
pub(crate) trait Shapes {
    /// Whether `call` only reads `argument`, a local holding cells, and keeps none of them.
    fn inspects(&mut self, call: &Expression, argument: &Expression) -> bool;
    /// Whether a field of type `field` of a cell of type `cell` is part of its spine: a cell of
    /// the same data that the outer cell's owner owns too.
    fn is_spine(&mut self, cell: MonotypeId, field: MonotypeId) -> bool;
    /// Whether a call hands on the locals it is passed only once every argument is computed, so
    /// that the others may still read them: `f (lookup k m) m`.
    fn passes_locals_last(&self) -> bool {
        false
    }
    /// Whether a call runs a callback it is passed while it runs, any number of times, and keeps
    /// nothing of it: `Array.filter (\x -> member x m) xs`.
    fn runs_now(&mut self, _call: &Expression, _callback: &Expression) -> bool {
        false
    }
    /// Whether an effect that uses a local only to read it peeks at it, as a callback that runs
    /// now does: the effect may run any number of times, but reads nothing that changes.
    fn effects_only_peek(&self) -> bool {
        false
    }
    /// Whether an effect that consumes a local, however often it runs, consumes it once: each run
    /// does again what the first did to a local that nothing in the effect changes, as each
    /// conversion of a map to the tree that it answers again does.
    fn consumes_once_per_run(&self) -> bool {
        false
    }
    /// Whether a call does nothing with a local it is passed that counts as a use.
    fn ignores(&mut self, _call: &Expression, _argument: &Expression) -> bool {
        false
    }
    /// Whether a closure that reads only fields of a record off the followed field's path keeps
    /// nothing of that field.
    fn closures_keep_what_they_read(&self) -> bool {
        false
    }
    /// Whether a closure that only reads a local ([`Shapes::only_reads`]) peeks at it, so that
    /// the local is linear where nothing consumes it.
    fn closures_only_read(&self) -> bool {
        false
    }
    /// Whether such a closure's reads count: a peek that forbids consuming the local anywhere,
    /// as the closure may run after it. Otherwise they are no use of the local at all.
    fn closure_reads_count(&self) -> bool {
        true
    }
    /// Whether `call` only reads `argument` and keeps nothing of it, so that a closure that
    /// uses a local only in such calls reads it whenever it runs, and changes nothing.
    fn only_reads(&mut self, _call: &Expression, _argument: &Expression) -> bool {
        false
    }
    /// Whether a value of the type may hold cells of the followed local.
    fn holds_cells(&mut self, _monotype: MonotypeId) -> bool {
        true
    }
    /// Whether `call` keeps `argument`, the followed value, where anything may see it: a
    /// function it knows nothing of, a cell, a call of another arity than its callee's. The
    /// local is shared then, however often it is used.
    fn shares(&mut self, _call: &Expression, _argument: &Expression) -> bool {
        false
    }
    /// Whether a relative passed to a call that inspects it ([`Shapes::inspects`]) is only
    /// peeked at, as a subtree a search walks down; otherwise it conflicts with the local.
    fn relatives_may_be_inspected(&self) -> bool {
        false
    }
    /// Whether a coercion keeps the cells of the value it coerces where they were, so that the
    /// coerced value is the followed one (a layout it does not change), or shares them; none
    /// where a coercion is used as any other expression is.
    fn coercion_keeps_places(&mut self, _coercion: &Expression) -> Option<bool> {
        None
    }
    /// Whether `call` only reads `argument` and keeps nothing of it on every way it answers a
    /// value of the constructor `constructor`, as a check answers `Left` before it writes.
    fn borrows_answering(
        &mut self,
        _call: &Expression,
        _argument: &Expression,
        _constructor: usize,
    ) -> bool {
        false
    }
}

/// One branch of an `if` (`Then`, `Otherwise`) or of a `case` (the alternative, and the guarded
/// branch within it when it has guards).
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum Branch {
    Then,
    Otherwise,
    Alternative(usize, Option<usize>),
}

/// The branches each conditional is known to take, by its address; a conditional missing from it
/// may take any branch.
pub(crate) type Forced = FxHashMap<*const Expression, Vec<Branch>>;

/// The code a local is used in: an expression or the body of an alternative.
#[derive(Clone, Copy)]
pub(crate) enum Scope<'e> {
    Expression(&'e Expression),
    /// An effect that is performed once where it is written, its binds one after another.
    Run(&'e Expression),
    Guarded(&'e Guarded),
}

impl<'e> Scope<'e> {
    pub(crate) fn expressions(self) -> Vec<&'e Expression> {
        match self {
            Scope::Expression(expression) | Scope::Run(expression) => vec![expression],
            Scope::Guarded(guarded) => guarded_expressions(guarded),
        }
    }
}

/// Whether `target` is unique in `scope`: on every path the scope can take, it is consumed at
/// most once, its relatives (`ancestors`, and the locals that patterns on it bind to its spine)
/// are not used next to that consumption, and it is not read after it.
pub(crate) fn is_unique(
    shapes: &mut impl Shapes,
    target: LocalId,
    ancestors: &[LocalId],
    scope: Scope<'_>,
    forced: &Forced,
) -> bool {
    let relatives = relatives(shapes, target, ancestors, scope);
    let counter = Counter::new(target, None, &relatives, forced);
    let paths = match scope {
        Scope::Expression(expression) => counter.count(shapes, expression),
        Scope::Run(expression) => counter.run(shapes, expression),
        Scope::Guarded(guarded) => counter.guarded(shapes, guarded),
    };
    counter.is_linear(paths)
}

/// Whether the field `label` of the record `record` is unique in `scope`: on every path the
/// field is consumed at most once, by reading it (`record.label`) or by passing on the whole
/// record or an update of it that keeps the field, and read only before that.
pub(crate) fn is_unique_field(
    shapes: &mut impl Shapes,
    record: LocalId,
    label: &str,
    scope: Scope<'_>,
) -> bool {
    is_unique_path(shapes, record, &[SmolStr::new(label)], scope)
}

/// [`is_unique_field`] of a field of fields: `record.outer.inner` is consumed by reading it,
/// or by reading or passing on `record.outer` or `record` whole.
pub(crate) fn is_unique_path(
    shapes: &mut impl Shapes,
    record: LocalId,
    path: &[SmolStr],
    scope: Scope<'_>,
) -> bool {
    let relatives = FxHashSet::default();
    let forced = Forced::default();
    let counter = Counter::new(record, Some(path), &relatives, &forced);
    let paths = match scope {
        Scope::Expression(expression) => counter.count(shapes, expression),
        Scope::Run(expression) => counter.run(shapes, expression),
        Scope::Guarded(guarded) => counter.guarded(shapes, guarded),
    };
    counter.is_linear(paths)
}

/// How a body uses a local, or the field of it a path of labels leads to, from least to most.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) enum Usage {
    /// No order uses it.
    Untouched,
    /// It is only peeked at: read, and nothing of it kept.
    Peeked,
    /// Each order consumes it at most once, and peeks only before that.
    Linear,
    /// Some order consumes it twice, peeks after consuming it, or lets something keep it.
    Shared,
}

/// How `target`, or its field that `path` leads to, is used in `scope`, with `relatives` the
/// locals that share its cells: a use of one conflicts with consuming it.
pub(crate) fn usage(
    shapes: &mut impl Shapes,
    target: LocalId,
    path: Option<&[SmolStr]>,
    relatives: &FxHashSet<LocalId>,
    scope: Scope<'_>,
) -> Usage {
    let forced = Forced::default();
    let counter = Counter::new(target, path, relatives, &forced);
    let paths = match scope {
        Scope::Expression(expression) => counter.count(shapes, expression),
        Scope::Run(expression) => counter.run(shapes, expression),
        Scope::Guarded(guarded) => counter.guarded(shapes, guarded),
    };
    if paths.never_consumed() {
        match paths.peeked() || counter.read_by_closure.get() {
            true => Usage::Peeked,
            false => Usage::Untouched,
        }
    } else if counter.is_linear(paths) {
        Usage::Linear
    } else {
        Usage::Shared
    }
}

/// Whether `body` only peeks at `target`, or its field that `path` leads to, on every way it
/// answers a value of the constructor `constructor`: what a function that checks before it
/// writes does with a parameter where it fails.
pub(crate) fn only_peeks_answering(
    shapes: &mut impl Shapes,
    target: LocalId,
    path: Option<&[SmolStr]>,
    relatives: &FxHashSet<LocalId>,
    body: &Expression,
    constructor: usize,
) -> bool {
    let forced = Forced::default();
    let counter = Counter::new(target, path, relatives, &forced);
    counter.answering(shapes, body, Some(constructor)).never_consumed()
}

/// The locals that share cells with `target` in `scope`: its ancestors, and the locals that
/// patterns on it, or on those locals, bind to its spine.
pub(crate) fn relatives(
    shapes: &mut impl Shapes,
    target: LocalId,
    ancestors: &[LocalId],
    scope: Scope<'_>,
) -> FxHashSet<LocalId> {
    let mut family = FxHashSet::default();
    family.insert(target);
    for expression in scope.expressions() {
        descendants(shapes, expression, &mut family);
    }
    family.remove(&target);
    family.extend(ancestors.iter().copied());
    family
}

fn descendants(shapes: &mut impl Shapes, expression: &Expression, family: &mut FxHashSet<LocalId>) {
    if let ExpressionKind::Case { scrutinees, alternatives } = &expression.kind {
        for (position, scrutinee) in scrutinees.iter().enumerate() {
            let ExpressionKind::Local(id) = scrutinee.kind else { continue };
            if !family.contains(&id) {
                continue;
            }
            for alternative in alternatives {
                spine_locals(shapes, &alternative.patterns[position], family);
            }
        }
    }
    for_each_child(expression, &mut |child| descendants(shapes, child, family));
}

fn spine_locals(shapes: &mut impl Shapes, pattern: &Pattern, family: &mut FxHashSet<LocalId>) {
    match &pattern.kind {
        PatternKind::Variable(local) => {
            family.insert(local.id);
        }
        PatternKind::Named { local, pattern } => {
            family.insert(local.id);
            spine_locals(shapes, pattern, family);
        }
        PatternKind::Constructor { arguments, .. } => {
            for argument in arguments {
                if shapes.is_spine(pattern.monotype, argument.monotype) {
                    spine_locals(shapes, argument, family);
                }
            }
        }
        PatternKind::Wildcard
        | PatternKind::Literal(_)
        | PatternKind::Array(_)
        | PatternKind::Record(_) => {}
    }
}

pub(crate) fn guarded_expressions(guarded: &Guarded) -> Vec<&Expression> {
    let mut expressions = vec![];
    for_each_guarded_child(guarded, &mut |expression| expressions.push(expression));
    expressions
}

struct Counter<'f> {
    target: LocalId,
    /// The field of the record `target`, by the labels that lead to it, that is followed instead
    /// of the whole value.
    field: Option<&'f [SmolStr]>,
    relatives: &'f FxHashSet<LocalId>,
    forced: &'f Forced,
    /// Whether a closure reads the target whenever it runs, which may be after anything.
    read_by_closure: Cell<bool>,
}

impl<'f> Counter<'f> {
    fn new(
        target: LocalId,
        field: Option<&'f [SmolStr]>,
        relatives: &'f FxHashSet<LocalId>,
        forced: &'f Forced,
    ) -> Counter<'f> {
        Counter { target, field, relatives, forced, read_by_closure: Cell::new(false) }
    }

    /// Whether the target is linear on all paths: a closure that reads it may read it after
    /// any of them, so then nothing may consume it.
    fn is_linear(&self, paths: Paths) -> bool {
        let closures_see_it_unchanged = !self.read_by_closure.get() || paths.never_consumed();
        paths.all_linear() && closures_see_it_unchanged
    }
    fn run(&self, shapes: &mut impl Shapes, expression: &Expression) -> Paths {
        match &expression.kind {
            ExpressionKind::EffectBind { action, body, .. } => {
                self.run(shapes, action).then(self.run(shapes, body))
            }
            ExpressionKind::EffectPure(value) => self.count(shapes, value),
            ExpressionKind::Let { bindings, body } => {
                let mut paths = Paths::empty();
                for binding in bindings {
                    paths = paths.then(self.count(shapes, &binding.value));
                }
                paths.then(self.run(shapes, body))
            }
            _ => self.count(shapes, expression),
        }
    }

    fn count(&self, shapes: &mut impl Shapes, expression: &Expression) -> Paths {
        self.answering(shapes, expression, None)
    }

    /// The orders of `expression` on its ways to a value of the constructor `answer`, or on all
    /// of them without one: a construction of another constructor is no such way, and a call
    /// that only reads the target on its ways to that constructor peeks at it.
    fn answering(
        &self,
        shapes: &mut impl Shapes,
        expression: &Expression,
        answer: Option<usize>,
    ) -> Paths {
        stack::guarded(|| self.answering_on_stack(shapes, expression, answer))
    }

    fn answering_on_stack(
        &self,
        shapes: &mut impl Shapes,
        expression: &Expression,
        answer: Option<usize>,
    ) -> Paths {
        if let Some(field) = self.field
            && let Some(paths) = self.count_field(shapes, field, expression)
        {
            return paths;
        }
        match &expression.kind {
            ExpressionKind::Local(id) if *id == self.target => Paths::event(Event::Consume),
            ExpressionKind::Local(id) if self.relatives.contains(id) => {
                Paths::event(Event::Conflict)
            }
            ExpressionKind::Coerce(inner)
                if shapes.coercion_keeps_places(expression) == Some(false)
                    && mentions_local(inner, self.target) =>
            {
                Paths::event(Event::Shared)
            }
            ExpressionKind::EffectPure(_)
            | ExpressionKind::EffectBind { .. }
            | ExpressionKind::EffectEach { .. }
                if shapes.effects_only_peek() =>
            {
                let mut children = vec![];
                for_each_child(expression, &mut |child| children.push(child));
                let mut paths = Paths::empty();
                for child in children {
                    paths = paths.then(self.count(shapes, child));
                }
                let loops = matches!(expression.kind, ExpressionKind::EffectEach { .. });
                if loops || !shapes.consumes_once_per_run() { paths.repeated() } else { paths }
            }
            ExpressionKind::Lambda { .. }
            | ExpressionKind::EffectPure(_)
            | ExpressionKind::EffectBind { .. }
            | ExpressionKind::EffectEach { .. } => {
                let uses = match self.field {
                    Some(path) if shapes.closures_keep_what_they_read() => {
                        uses_followed(expression, self.target, path)
                    }
                    _ => mentions_local(expression, self.target),
                };
                let only_reads = uses
                    && shapes.closures_only_read()
                    && matches!(&expression.kind, ExpressionKind::Lambda { body, .. }
                        if only_read(shapes, self.target, self.field, body));
                if only_reads && !shapes.closure_reads_count() {
                    Paths::empty()
                } else if only_reads {
                    self.read_by_closure.set(true);
                    Paths::event(Event::Peek)
                } else if uses {
                    Paths::event(Event::Shared)
                } else if self
                    .relatives
                    .iter()
                    .any(|&conflict| mentions_local(expression, conflict))
                {
                    Paths::event(Event::Conflict)
                } else {
                    Paths::empty()
                }
            }
            ExpressionKind::Let { bindings, body } => {
                let mut paths = Paths::empty();
                for binding in bindings {
                    paths = paths.then(self.count(shapes, &binding.value));
                }
                paths.then(self.answering(shapes, body, answer))
            }
            ExpressionKind::If { condition, then, otherwise } => {
                let allowed = self.forced.get(&std::ptr::from_ref(expression));
                let taken = |branch: Branch| allowed.is_none_or(|forced| forced.contains(&branch));
                let mut branches = Paths::nothing();
                if taken(Branch::Then) {
                    branches = branches.or(self.answering(shapes, then, answer));
                }
                if taken(Branch::Otherwise) {
                    branches = branches.or(self.answering(shapes, otherwise, answer));
                }
                self.count(shapes, condition).then(branches)
            }
            ExpressionKind::Case { scrutinees, alternatives } => {
                let mut scrutinised = vec![];
                let mut answered = None;
                for (position, scrutinee) in scrutinees.iter().enumerate() {
                    let inspected = alternatives.iter().any(|alternative| {
                        !matches!(alternative.patterns[position].kind, PatternKind::Wildcard)
                    });
                    let paths = match scrutinee.kind {
                        ExpressionKind::Local(id) if id == self.target => {
                            if inspected {
                                Paths::event(Event::Peek)
                            } else {
                                Paths::empty()
                            }
                        }
                        _ => self.count(shapes, scrutinee),
                    };
                    let matched = alternatives.iter().any(|alternative| {
                        matches!(
                            alternative.patterns[position].kind,
                            PatternKind::Constructor { .. }
                        )
                    });
                    if answered.is_none() && matched && !paths.never_consumed() {
                        answered = Some(position);
                    }
                    scrutinised.push(paths);
                }
                let paths =
                    scrutinised.iter().fold(Paths::empty(), |paths, &next| paths.then(next));
                let allowed = self.forced.get(&std::ptr::from_ref(expression));
                let taken = |index: usize, branch: Option<usize>| {
                    allowed.is_none_or(|allowed| {
                        allowed.iter().any(|allowed| match *allowed {
                            Branch::Alternative(alternative, allowed_branch) => {
                                alternative == index
                                    && (allowed_branch.is_none()
                                        || branch.is_none()
                                        || allowed_branch == branch)
                            }
                            Branch::Then | Branch::Otherwise => false,
                        })
                    })
                };
                let mut guards = Paths::empty();
                for alternative in alternatives {
                    let Guarded::Guards(branches) = &alternative.body else { continue };
                    for guard in branches.iter().flat_map(|branch| &branch.guards) {
                        guards = guards.then(self.count(shapes, guard.value()));
                    }
                }
                // A scrutinee that consumes the target on some of its ways is followed into
                // each alternative by the ways that answer what its pattern matches: a check
                // that answers `Left` only having read the target leaves it to that `Left`.
                let mut answers: FxHashMap<usize, Paths> = FxHashMap::default();
                let mut bodies = Paths::nothing();
                for (index, alternative) in alternatives.iter().enumerate() {
                    let matched = match answered {
                        None => Paths::empty(),
                        Some(position) => {
                            let chosen = match alternative.patterns[position].kind {
                                PatternKind::Constructor { constructor, .. } => {
                                    match answers.get(&constructor) {
                                        Some(&paths) => paths,
                                        None => {
                                            let scrutinee = &scrutinees[position];
                                            let paths = self.answering(
                                                shapes,
                                                scrutinee,
                                                Some(constructor),
                                            );
                                            answers.insert(constructor, paths);
                                            paths
                                        }
                                    }
                                }
                                _ => scrutinised[position],
                            };
                            let mut ordered = Paths::empty();
                            for (other, &paths) in scrutinised.iter().enumerate() {
                                let paths = if other == position { chosen } else { paths };
                                ordered = ordered.then(paths);
                            }
                            ordered.then(guards)
                        }
                    };
                    match &alternative.body {
                        Guarded::Unconditional(body) => {
                            if taken(index, None) {
                                let body = self.answering(shapes, body, answer);
                                bodies = bodies.or(matched.then(body));
                            }
                        }
                        Guarded::Guards(branches) => {
                            for (position, branch) in branches.iter().enumerate() {
                                if taken(index, Some(position)) {
                                    let body = self.answering(shapes, &branch.body, answer);
                                    bodies = bodies.or(matched.then(body));
                                }
                            }
                        }
                    }
                }
                let bodies = if alternatives.is_empty() { Paths::empty() } else { bodies };
                match answered {
                    None => paths.then(guards).then(bodies),
                    Some(_) => bodies,
                }
            }
            ExpressionKind::Apply { function, arguments } => {
                let paths = self.count(shapes, function);
                self.call(shapes, expression, arguments, paths, answer)
            }
            ExpressionKind::Foreign { arguments, .. } => {
                self.call(shapes, expression, arguments, Paths::empty(), None)
            }
            ExpressionKind::Construct { constructor, .. }
                if answer.is_some_and(|answer| answer != *constructor) =>
            {
                Paths::nothing()
            }
            ExpressionKind::Construct { arguments, .. } => self.stored(shapes, arguments.iter()),
            ExpressionKind::Record(fields) => {
                self.stored(shapes, fields.iter().map(|(_, value)| value))
            }
            // An update is a construction of the record it copies and of its new fields:
            // `model { todos = todos, open = size todos }` sizes `todos` before storing it.
            ExpressionKind::Update { record, updates } => {
                let mut values = vec![record.as_ref()];
                for update in updates {
                    update_values(update, &mut values);
                }
                self.stored(shapes, values.into_iter())
            }
            _ => {
                let mut children = vec![];
                for_each_child(expression, &mut |child| children.push(child));
                let mut paths = Paths::empty();
                for child in children {
                    paths = paths.unordered(self.count(shapes, child));
                }
                paths
            }
        }
    }

    /// The orders of a call. Where it hands on its locals last, its arguments are computed
    /// first, and then the callee consumes what it is passed and reads what it borrows, or runs
    /// the callbacks it runs now, in any order of its own: `both m m`, where `both` writes its
    /// first map in place and reads its second, may read the map it wrote.
    fn call(
        &self,
        shapes: &mut impl Shapes,
        call: &Expression,
        arguments: &[Expression],
        mut paths: Paths,
        answer: Option<usize>,
    ) -> Paths {
        let last = shapes.passes_locals_last();
        let mut by_callee = Paths::empty();
        for argument in arguments {
            let followed = self.is_followed(shapes, argument);
            if followed && shapes.ignores(call, argument) {
                continue;
            }
            if followed && shapes.shares(call, argument) {
                paths = paths.unordered(Paths::event(Event::Shared));
                continue;
            }
            let borrowed = followed
                && answer.is_some_and(|constructor| {
                    shapes.borrows_answering(call, argument, constructor)
                });
            let relative =
                matches!(argument.kind, ExpressionKind::Local(id) if self.relatives.contains(&id));
            let relative_inspected = relative
                && !borrowed
                && shapes.relatives_may_be_inspected()
                && shapes.inspects(call, argument);
            let inspected = followed && !borrowed && shapes.inspects(call, argument);
            let peeked = borrowed || relative_inspected || inspected;
            let runs_now = !peeked
                && matches!(argument.kind, ExpressionKind::Lambda { .. })
                && shapes.runs_now(call, argument);
            let argument_paths = match &argument.kind {
                _ if peeked => Paths::event(Event::Peek),
                _ if followed && last => Paths::event(Event::Consume),
                ExpressionKind::Lambda { body, .. } if runs_now => {
                    self.count(shapes, body).repeated()
                }
                _ => self.count(shapes, argument),
            };
            match last && (followed || peeked || runs_now) {
                true => by_callee = by_callee.unordered(argument_paths),
                false => paths = paths.unordered(argument_paths),
            }
        }
        paths.then(by_callee)
    }

    /// Whether a call's argument is the followed value: the target, the followed field of it,
    /// or a coercion of either that keeps its places.
    fn is_followed(&self, shapes: &mut impl Shapes, argument: &Expression) -> bool {
        match &argument.kind {
            ExpressionKind::Local(id) => *id == self.target,
            ExpressionKind::Access { .. } => {
                self.field.is_some_and(|path| self.depth(argument) == Some(path.len()))
            }
            ExpressionKind::Coerce(inner) => {
                shapes.coercion_keeps_places(argument) == Some(true)
                    && self.is_followed(shapes, inner)
            }
            _ => false,
        }
    }

    /// How many labels of the followed field's path `expression` reads of the target: none for
    /// the target itself.
    fn depth(&self, expression: &Expression) -> Option<usize> {
        match &expression.kind {
            ExpressionKind::Local(id) if *id == self.target => Some(0),
            ExpressionKind::Access { record, label } => {
                let path = self.field?;
                let depth = self.depth(record)?;
                (depth < path.len() && path[depth] == *label).then_some(depth + 1)
            }
            _ => None,
        }
    }

    /// The uses of the followed field that differ from uses of a local: reading it, reading
    /// another field, updating the record, matching on the field or on the record.
    fn count_field(
        &self,
        shapes: &mut impl Shapes,
        field: &[SmolStr],
        expression: &Expression,
    ) -> Option<Paths> {
        let paths = match &expression.kind {
            ExpressionKind::Access { record, label } => {
                let depth = self.depth(record)?;
                match field.get(depth) == Some(label) {
                    true => Paths::event(Event::Consume),
                    false => Paths::empty(),
                }
            }
            ExpressionKind::Update { record, updates } => {
                let depth = self.depth(record)?;
                let replaced = replaces(updates, &field[depth..]);
                let mut values = vec![];
                for update in updates {
                    update_values(update, &mut values);
                }
                let kept = if replaced { Paths::empty() } else { Paths::event(Event::Consume) };
                let mut computed = Paths::empty();
                for value in values {
                    computed = computed.unordered(self.count(shapes, value));
                }
                // Go computes the new fields before the updated record takes the field on.
                match shapes.passes_locals_last() {
                    true => computed.then(kept),
                    false => kept.unordered(computed),
                }
            }
            ExpressionKind::Case { scrutinees, .. }
                if scrutinees.iter().any(|scrutinee| self.depth(scrutinee).is_some()) =>
            {
                return Some(self.count_field_case(shapes, field, expression));
            }
            _ => return None,
        };
        Some(paths)
    }

    /// A `case` on the followed field only peeks at it when its patterns bind nothing of the
    /// field's spine; one that binds the spine, or matches on the whole record, consumes it.
    fn count_field_case(
        &self,
        shapes: &mut impl Shapes,
        field: &[SmolStr],
        expression: &Expression,
    ) -> Paths {
        let ExpressionKind::Case { scrutinees, alternatives } = &expression.kind else {
            unreachable!("invariant violated: a field case is not a case")
        };
        let mut paths = Paths::empty();
        let mut matched = vec![];
        for (position, scrutinee) in scrutinees.iter().enumerate() {
            let depth = self.depth(scrutinee);
            let scrutinised = match &scrutinee.kind {
                ExpressionKind::Access { .. } if depth == Some(field.len()) => {
                    let mut spine = FxHashSet::default();
                    for alternative in alternatives {
                        spine_locals(shapes, &alternative.patterns[position], &mut spine);
                    }
                    if spine.is_empty() {
                        Paths::event(Event::Peek)
                    } else {
                        Paths::event(Event::Shared)
                    }
                }
                _ if depth.is_some() && self.only_reads_case(shapes, field, expression) => {
                    Paths::event(Event::Peek)
                }
                _ if depth.is_some() => {
                    matched.push(position);
                    Paths::empty()
                }
                _ => self.count(shapes, scrutinee),
            };
            paths = paths.then(scrutinised);
        }
        let mut guards = Paths::empty();
        let mut bodies = Paths::nothing();
        for alternative in alternatives {
            let matching = self.matching(shapes, &matched, &alternative.patterns);
            match &alternative.body {
                Guarded::Unconditional(body) => {
                    bodies = bodies.or(matching.then(self.count(shapes, body)));
                }
                Guarded::Guards(branches) => {
                    for branch in branches {
                        for guard in &branch.guards {
                            guards = guards.then(self.count(shapes, guard.value()));
                        }
                        let body = self.count(shapes, &branch.body);
                        bodies = bodies.or(matching.then(body));
                    }
                }
            }
        }
        let bodies = if alternatives.is_empty() { Paths::empty() } else { bodies };
        paths.then(guards).then(bodies)
    }

    /// What an alternative does to the record or sum that holds the followed field, matched at
    /// the positions `matched`: it consumes it where its patterns bind a local that may hold the
    /// field's cells, and only peeks at it otherwise, as `_ -> state` keeps nothing of it.
    fn matching(&self, shapes: &mut impl Shapes, matched: &[usize], patterns: &[Pattern]) -> Paths {
        if matched.is_empty() {
            return Paths::empty();
        }
        let binds = matched.iter().any(|&position| {
            let mut bound = vec![];
            pattern_locals(&patterns[position], &mut bound);
            bound.iter().any(|local| shapes.holds_cells(local.monotype))
        });
        match binds {
            true => Paths::event(Event::Consume),
            false => Paths::event(Event::Peek),
        }
    }

    fn only_reads_case(
        &self,
        shapes: &mut impl Shapes,
        field: &[SmolStr],
        expression: &Expression,
    ) -> bool {
        self.relatives.is_empty() && only_read(shapes, self.target, Some(field), expression)
    }

    /// The fields of a construction: a field that is a local only stores a reference to it once
    /// the others are computed, and storing changes no cell, so reading the local in another
    /// field (`Node (rank b + 1) x left b`) comes first.
    fn stored<'e>(
        &self,
        shapes: &mut impl Shapes,
        fields: impl Iterator<Item = &'e Expression>,
    ) -> Paths {
        let mut computed = Paths::empty();
        let mut stored = Paths::empty();
        for field in fields {
            match field.kind {
                ExpressionKind::Local(_) => stored = stored.unordered(self.count(shapes, field)),
                _ => computed = computed.unordered(self.count(shapes, field)),
            }
        }
        computed.then(stored)
    }

    fn guarded(&self, shapes: &mut impl Shapes, guarded: &Guarded) -> Paths {
        match guarded {
            Guarded::Unconditional(body) => self.count(shapes, body),
            Guarded::Guards(branches) => {
                let mut guards = Paths::empty();
                let mut bodies = Paths::nothing();
                for branch in branches {
                    for guard in &branch.guards {
                        let value = guard.value();
                        guards = guards.then(self.count(shapes, value));
                    }
                    bodies = bodies.or(self.count(shapes, &branch.body));
                }
                guards.then(bodies)
            }
        }
    }
}

/// Where an expression stands to the followed value of `target`: the depth of an access chain
/// along the followed field's path that it is (`Ok`), or a read of a field off that path
/// (`Err`); `None` for an expression that is neither.
fn followed_depth(
    target: LocalId,
    field: Option<&[SmolStr]>,
    expression: &Expression,
) -> Option<Result<usize, ()>> {
    match &expression.kind {
        ExpressionKind::Local(id) if *id == target => Some(Ok(0)),
        ExpressionKind::Access { record, label } => match followed_depth(target, field, record)? {
            Ok(depth) => match field {
                Some(path) if depth < path.len() && path[depth] != *label => Some(Err(())),
                _ => Some(Ok(depth + 1)),
            },
            Err(()) => Some(Err(())),
        },
        _ => None,
    }
}

/// Whether `expression` uses the followed value of `target` only to read it: as an argument
/// that its call only reads ([`Shapes::only_reads`]), as a scrutinee whose patterns bind locals
/// that, where they may hold its cells, are only read in turn, or by reading another field.
fn only_read(
    shapes: &mut impl Shapes,
    target: LocalId,
    field: Option<&[SmolStr]>,
    expression: &Expression,
) -> bool {
    match followed_depth(target, field, expression) {
        Some(Ok(_)) => return !shapes.holds_cells(expression.monotype),
        Some(Err(())) => return true,
        None => {}
    }
    match &expression.kind {
        ExpressionKind::Apply { arguments, .. } | ExpressionKind::Foreign { arguments, .. } => {
            if let ExpressionKind::Apply { function, .. } = &expression.kind
                && !only_read(shapes, target, field, function)
            {
                return false;
            }
            arguments.iter().all(|argument| match followed_depth(target, field, argument) {
                Some(Ok(_)) => {
                    !shapes.holds_cells(argument.monotype)
                        || shapes.only_reads(expression, argument)
                }
                Some(Err(())) => true,
                None => only_read(shapes, target, field, argument),
            })
        }
        ExpressionKind::Case { scrutinees, alternatives } => {
            for (position, scrutinee) in scrutinees.iter().enumerate() {
                match followed_depth(target, field, scrutinee) {
                    Some(Ok(_)) => {
                        for alternative in alternatives {
                            let mut bound = vec![];
                            pattern_locals(&alternative.patterns[position], &mut bound);
                            for local in bound {
                                if !shapes.holds_cells(local.monotype) {
                                    continue;
                                }
                                let body = guarded_expressions(&alternative.body);
                                let reads = |shapes: &mut _, body: &&Expression| {
                                    only_read(shapes, local.id, None, body)
                                };
                                if !body.iter().all(|body| reads(shapes, body)) {
                                    return false;
                                }
                            }
                        }
                    }
                    Some(Err(())) => {}
                    None => {
                        if !only_read(shapes, target, field, scrutinee) {
                            return false;
                        }
                    }
                }
            }
            alternatives.iter().all(|alternative| {
                let body = guarded_expressions(&alternative.body);
                body.iter().all(|body| only_read(shapes, target, field, body))
            })
        }
        _ => {
            let mut children = vec![];
            for_each_child(expression, &mut |child| children.push(child));
            children.into_iter().all(|child| only_read(shapes, target, field, child))
        }
    }
}

/// The locals a pattern binds, at any depth.
fn pattern_locals<'p>(pattern: &'p Pattern, locals: &mut Vec<&'p crate::monomorphic::Local>) {
    match &pattern.kind {
        PatternKind::Variable(local) => locals.push(local),
        PatternKind::Named { local, pattern } => {
            locals.push(local);
            pattern_locals(pattern, locals);
        }
        PatternKind::Constructor { arguments: patterns, .. } | PatternKind::Array(patterns) => {
            patterns.iter().for_each(|pattern| pattern_locals(pattern, locals));
        }
        PatternKind::Record(fields) => {
            fields.iter().for_each(|(_, pattern)| pattern_locals(pattern, locals));
        }
        PatternKind::Wildcard | PatternKind::Literal(_) => {}
    }
}

/// Whether `expression` uses `target` otherwise than to read a field off the path to the
/// followed one.
fn uses_followed(expression: &Expression, target: LocalId, path: &[SmolStr]) -> bool {
    match &expression.kind {
        ExpressionKind::Access { record, label } if matches!(record.kind, ExpressionKind::Local(id) if id == target) => {
            *label == path[0]
        }
        ExpressionKind::Local(id) => *id == target,
        _ => {
            let mut found = false;
            for_each_child(expression, &mut |child| {
                found = found || uses_followed(child, target, path);
            });
            found
        }
    }
}

/// Whether updates replace the field the labels lead to, or a field that holds it.
fn replaces(updates: &[RecordUpdate], path: &[SmolStr]) -> bool {
    let Some(first) = path.first() else { return true };
    updates.iter().any(|update| match update {
        RecordUpdate::Leaf { label, .. } => label == first,
        RecordUpdate::Branch { label, updates } => label == first && replaces(updates, &path[1..]),
    })
}

fn update_values<'e>(update: &'e RecordUpdate, values: &mut Vec<&'e Expression>) {
    match update {
        RecordUpdate::Leaf { value, .. } => values.push(value),
        RecordUpdate::Branch { updates, .. } => {
            updates.iter().for_each(|update| update_values(update, values))
        }
    }
}

#[cfg(test)]
mod tests {
    use smol_str::SmolStr;

    use super::{Branch, Forced, Scope, Shapes, is_unique};
    use crate::monomorphic::{Binding, Expression, ExpressionKind, FunctionId, Local, LocalId};
    use crate::monotype::MonotypeId;

    const CONSUME: FunctionId = FunctionId(0);
    const INSPECT: FunctionId = FunctionId(1);

    struct Layout;

    impl Shapes for Layout {
        fn inspects(&mut self, call: &Expression, _: &Expression) -> bool {
            let ExpressionKind::Apply { function, .. } = &call.kind else { return false };
            matches!(function.kind, ExpressionKind::Function(INSPECT))
        }

        fn is_spine(&mut self, _: MonotypeId, _: MonotypeId) -> bool {
            true
        }
    }

    fn expression(kind: ExpressionKind) -> Expression {
        Expression::new(kind, MonotypeId::for_tests())
    }

    fn local(id: u32) -> Expression {
        expression(ExpressionKind::Local(LocalId(id)))
    }

    fn call(function: FunctionId, arguments: Vec<Expression>) -> Expression {
        let function = Box::new(expression(ExpressionKind::Function(function)));
        expression(ExpressionKind::Apply { function, arguments })
    }

    fn binding(id: u32, value: Expression, body: Expression) -> Expression {
        let local = Local {
            id: LocalId(id),
            name: SmolStr::new_static("bound"),
            monotype: MonotypeId::for_tests(),
        };
        let bindings = vec![Binding { local, value }];
        expression(ExpressionKind::Let { bindings, body: Box::new(body) })
    }

    fn conditional(then: Expression, otherwise: Expression) -> Expression {
        expression(ExpressionKind::If {
            condition: Box::new(local(9)),
            then: Box::new(then),
            otherwise: Box::new(otherwise),
        })
    }

    fn unique(body: &Expression) -> bool {
        is_unique(&mut Layout, LocalId(1), &[], Scope::Expression(body), &Forced::default())
    }

    #[test]
    fn a_local_passed_on_once_is_unique() {
        assert!(unique(&call(CONSUME, vec![local(1)])));
        assert!(unique(&call(CONSUME, vec![local(2), local(3)])));
    }

    #[test]
    fn a_local_passed_on_twice_is_shared() {
        assert!(!unique(&call(CONSUME, vec![local(1), local(1)])));
        assert!(!unique(&binding(2, local(1), call(CONSUME, vec![local(1)]))));
    }

    #[test]
    fn each_branch_may_consume_it_once() {
        let branches = conditional(call(CONSUME, vec![local(1)]), local(1));
        assert!(unique(&branches));
        let twice = conditional(local(1), call(CONSUME, vec![local(1), local(1)]));
        assert!(!unique(&twice));
    }

    #[test]
    fn it_may_be_inspected_before_it_is_consumed_but_not_after() {
        let inspected = call(INSPECT, vec![local(1)]);
        assert!(unique(&binding(2, inspected.clone(), call(CONSUME, vec![local(1)]))));
        assert!(!unique(&binding(2, call(CONSUME, vec![local(1)]), inspected)));
    }

    #[test]
    fn a_closure_capturing_it_shares_it() {
        let parameters = vec![];
        let lambda = expression(ExpressionKind::Lambda { parameters, body: Box::new(local(1)) });
        assert!(!unique(&lambda));
    }

    #[test]
    fn an_ancestor_used_next_to_it_shares_its_cells() {
        let body = call(CONSUME, vec![local(1), local(5)]);
        let scope = Scope::Expression(&body);
        assert!(is_unique(&mut Layout, LocalId(1), &[LocalId(6)], scope, &Forced::default()));
        assert!(!is_unique(&mut Layout, LocalId(1), &[LocalId(5)], scope, &Forced::default()));
    }

    #[test]
    fn a_branch_known_not_to_be_taken_does_not_count() {
        let body = conditional(local(1), call(CONSUME, vec![local(1), local(1)]));
        let scope = Scope::Expression(&body);
        let mut forced = Forced::default();
        forced.insert(std::ptr::from_ref(&body), vec![Branch::Then]);
        assert!(!is_unique(&mut Layout, LocalId(1), &[], scope, &Forced::default()));
        assert!(is_unique(&mut Layout, LocalId(1), &[], scope, &forced));
    }
}
