//! Reads of a map's old version, evaluated before the write that makes its next one.
//!
//! A step of a loop often reads the version of a map it was given and writes the next one, and
//! reads the old version again after the write:
//!
//! ```purescript
//! let active = Set.insert crossing state.active
//! state { active = active, overlaps = countOverlapping crossing state.active }
//! ```
//!
//! Both versions are live there, so the map could not be written in place. But the read is pure
//! and evaluated whenever the write is, and asks nothing of what the write made: computing it
//! first answers the same, and then nothing reads the old version after the write.
//!
//! So such a read, an expression that reads the map only in calls that read it
//! ([`super::read_by`]) and that is evaluated exactly when the write is (not in a branch, a guard
//! or a closure), is bound to a local of its own just before the write: before the `let` binding
//! that writes, or before the construction, update or call whose other part writes. A write is a
//! map operation, or a function of the program, that does more than read the map; a foreign
//! writes none in place. The read moves only where every local it uses is bound there already,
//! and only where what it answers holds no container, or is a new map of entries that hold none,
//! as a filter or a union makes: a value read out of the old version that still holds a map or an
//! array of it could see a later write of that. The webs then find the map's local linear in the
//! program as it is now, by the same rules as before.

use rustc_hash::{FxHashMap, FxHashSet};
use smol_str::SmolStr;

use super::{MapShape, Readers, map_operation, read_by, runs_callback_while_reading};
use crate::maps::MapOperation;
use crate::monomorphic::traversal::{
    collect_binders, for_each_child, for_each_child_mut, free_locals,
};
use crate::monomorphic::{
    Binding, Expression, ExpressionKind, FunctionId, Local, LocalId, Program, RecordUpdate,
};
use crate::monotype::{Monotype, MonotypeId, Monotypes};
use crate::ownership::Summaries;

/// Binds every read of a map's old version that follows its write before the write; whether any
/// read moved.
pub(super) fn read_before_writes(
    program: &mut Program,
    monotypes: &Monotypes,
    operations: &FxHashMap<FunctionId, MapOperation>,
    shapes: &FxHashMap<MonotypeId, MapShape>,
    readers: &Readers,
    summaries: &Summaries,
) -> bool {
    let mut next_local = crate::emit::reuse::first_unused_local(program);
    let mut moved = false;
    for index in 0..program.functions.len() {
        let unit = Expression::new(ExpressionKind::Unit, program.functions[index].body.monotype);
        let mut body = std::mem::replace(&mut program.functions[index].body, unit);
        let mut early = EarlyReads {
            program,
            monotypes,
            operations,
            shapes,
            readers,
            summaries,
            next_local: &mut next_local,
            moved: false,
        };
        early.expression(&mut body);
        moved |= early.moved;
        program.functions[index].body = body;
    }
    moved
}

/// Which calls count as writes of a map: every one that may write it, or only those that surely
/// do, not a copy that writes in place where it is the last use.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Writes {
    Maybe,
    Surely,
}

/// A map read where it stands: a local, or a field of fields of a local.
#[derive(Clone, PartialEq, Eq)]
struct Followed {
    local: LocalId,
    labels: Vec<SmolStr>,
}

impl Followed {
    /// The map an expression is, seen through coercions.
    fn of(expression: &Expression) -> Option<Followed> {
        match &expression.kind {
            ExpressionKind::Local(local) => Some(Followed { local: *local, labels: vec![] }),
            ExpressionKind::Access { record, label } => {
                let mut followed = Followed::of(record)?;
                followed.labels.push(label.clone());
                Some(followed)
            }
            ExpressionKind::Coerce(inner) => Followed::of(inner),
            _ => None,
        }
    }
}

struct EarlyReads<'p> {
    program: &'p Program,
    monotypes: &'p Monotypes,
    operations: &'p FxHashMap<FunctionId, MapOperation>,
    shapes: &'p FxHashMap<MonotypeId, MapShape>,
    readers: &'p Readers,
    summaries: &'p Summaries,
    next_local: &'p mut u32,
    moved: bool,
}

impl EarlyReads<'_> {
    fn expression(&mut self, expression: &mut Expression) {
        for_each_child_mut(expression, &mut |child| self.expression(child));
        match &mut expression.kind {
            ExpressionKind::Let { bindings, body } => {
                // A write in a binding comes before the bindings after it and the body.
                let mut position = 0;
                while position < bindings.len() {
                    let written = self.written(&bindings[position].value);
                    if written.is_empty() {
                        position += 1;
                        continue;
                    }
                    let (_, later) = bindings.split_at_mut(position);
                    let bound: Vec<LocalId> =
                        later.iter().map(|binding| binding.local.id).collect();
                    let mut parts: Vec<&mut Expression> =
                        later[1..].iter_mut().map(|binding| &mut binding.value).collect();
                    parts.push(body);
                    let early = self.take_reads(&written, bound, parts);
                    let moved = early.len();
                    bindings.splice(position..position, early);
                    position += moved + 1;
                }
            }
            ExpressionKind::Record(_)
            | ExpressionKind::Update { .. }
            | ExpressionKind::Construct { .. }
            | ExpressionKind::Foreign { .. }
            | ExpressionKind::Apply { .. } => {
                // The parts of a construction or call are computed in no order the program
                // states: a read in one part comes before a write in another.
                let mut early = vec![];
                let count = parts_mut(expression).len();
                for writer in 0..count {
                    let written = self.written(parts_mut(expression)[writer]);
                    if written.is_empty() {
                        continue;
                    }
                    let mut parts = parts_mut(expression);
                    parts.remove(writer);
                    early.extend(self.take_reads(&written, vec![], parts));
                }
                if !early.is_empty() {
                    let monotype = expression.monotype;
                    let position = expression.position;
                    let inner = std::mem::replace(
                        expression,
                        Expression::new(ExpressionKind::Unit, monotype),
                    );
                    let kind = ExpressionKind::Let { bindings: early, body: Box::new(inner) };
                    *expression = Expression { kind, monotype, position };
                }
            }
            // `pure x` computes `x` when it is made, as PureScript does: a write in `x` is then
            // bound before the effect, so that it happens once however often the effect runs.
            ExpressionKind::EffectPure(inner) if !self.written(inner).is_empty() => {
                let unit = Expression::new(ExpressionKind::Unit, inner.monotype);
                let value = std::mem::replace(inner.as_mut(), unit);
                let local =
                    Local::fresh(self.next_local, SmolStr::new_static("pure"), value.monotype);
                **inner = Expression {
                    kind: ExpressionKind::Local(local.id),
                    monotype: value.monotype,
                    position: value.position,
                };
                let monotype = expression.monotype;
                let position = expression.position;
                let made =
                    std::mem::replace(expression, Expression::new(ExpressionKind::Unit, monotype));
                let bindings = vec![Binding { local, value }];
                let kind = ExpressionKind::Let { bindings, body: Box::new(made) };
                *expression = Expression { kind, monotype, position };
                self.moved = true;
            }
            _ => {}
        }
    }

    /// The maps that a part hands to a map operation or a function of the program that does more
    /// than read them, outside closures: a foreign writes no map in place.
    fn written(&self, part: &Expression) -> Vec<Followed> {
        let mut written = vec![];
        self.find_written(part, Writes::Maybe, &mut written);
        written
    }

    fn find_written(&self, expression: &Expression, writes: Writes, written: &mut Vec<Followed>) {
        match &expression.kind {
            ExpressionKind::Lambda { .. }
            | ExpressionKind::EffectPure(_)
            | ExpressionKind::EffectBind { .. }
            | ExpressionKind::EffectEach { .. } => return,
            ExpressionKind::Apply { function, arguments }
                if matches!(function.kind, ExpressionKind::Function(_)) =>
            {
                for argument in arguments {
                    let Some(followed) = Followed::of(argument) else { continue };
                    let is_map = self.shapes.contains_key(&argument.monotype);
                    let does = self.writes(expression, argument, writes);
                    if is_map && does && !written.contains(&followed) {
                        written.push(followed);
                    }
                }
            }
            _ => {}
        }
        for_each_child(expression, &mut |child| self.find_written(child, writes, written));
    }

    /// Whether the expression writes some map whatever else reads it, which no read moves past:
    /// an operation that writes, rather than a filter or union that writes in place only where
    /// it is the last use.
    fn writes_for_sure(&self, expression: &Expression) -> bool {
        let mut written = vec![];
        self.find_written(expression, Writes::Surely, &mut written);
        !written.is_empty()
    }

    fn reads(&self, call: &Expression, argument: &Expression) -> bool {
        read_by(self.program, self.operations, self.readers, call, argument)
    }

    /// Whether the call may write the map it is passed: a map operation that writes, or a filter
    /// or a map of values, which writes its map in place where it is the last use of its only
    /// version ([`super::in_place`]); or a function of the program that uses it linearly, which
    /// a function that writes it does.
    fn writes(&self, call: &Expression, argument: &Expression, writes: Writes) -> bool {
        let ExpressionKind::Apply { function, arguments } = &call.kind else { return false };
        let position = arguments.iter().position(|other| std::ptr::eq(other, argument));
        let Some(position) = position else { return false };
        if let Some(operation) = map_operation(self.operations, function, arguments) {
            let in_place = writes == Writes::Maybe && operation.in_place().is_some();
            return (!operation.reads() || in_place) && operation.map_position() == Some(position);
        }
        let ExpressionKind::Function(id) = function.kind else { return false };
        let called = self.program.function(id).parameters.len() == arguments.len();
        called
            && !self.operations.contains_key(&id)
            && self.summaries.uses_linearly(self.program, id, position)
    }

    /// Takes the reads of the written maps out of the parts that are evaluated after the write,
    /// each a binding of a fresh local that the part reads instead; `bound` are the locals bound
    /// from the write on, besides those the parts bind.
    fn take_reads(
        &mut self,
        written: &[Followed],
        bound: Vec<LocalId>,
        parts: Vec<&mut Expression>,
    ) -> Vec<Binding> {
        let mut binders = FxHashMap::default();
        for part in &parts {
            collect_binders(part, &mut binders);
        }
        let bound: FxHashSet<LocalId> = bound.into_iter().chain(binders.into_keys()).collect();
        let mut early = vec![];
        for part in parts {
            self.take_from(written, &bound, part, &mut early);
        }
        self.moved |= !early.is_empty();
        early
    }

    /// Takes the reads out of the places of `expression` that are evaluated whenever it is.
    fn take_from(
        &mut self,
        written: &[Followed],
        bound: &FxHashSet<LocalId>,
        expression: &mut Expression,
        early: &mut Vec<Binding>,
    ) {
        if self.is_early_read(written, bound, expression) {
            let local =
                Local::fresh(self.next_local, SmolStr::new_static("read"), expression.monotype);
            let reference = Expression {
                kind: ExpressionKind::Local(local.id),
                monotype: expression.monotype,
                position: expression.position,
            };
            let value = std::mem::replace(expression, reference);
            early.push(Binding { local, value });
            return;
        }
        match &mut expression.kind {
            ExpressionKind::Let { bindings, body } => {
                for binding in bindings {
                    self.take_from(written, bound, &mut binding.value, early);
                }
                self.take_from(written, bound, body, early);
            }
            ExpressionKind::If { condition, .. } => {
                self.take_from(written, bound, condition, early)
            }
            // `pure x` computes `x` when it is made, as a call computes its arguments.
            ExpressionKind::EffectPure(inner) => self.take_from(written, bound, inner, early),
            ExpressionKind::Case { scrutinees, .. } => {
                for scrutinee in scrutinees {
                    self.take_from(written, bound, scrutinee, early);
                }
            }
            ExpressionKind::Record(_)
            | ExpressionKind::Update { .. }
            | ExpressionKind::Construct { .. }
            | ExpressionKind::Foreign { .. }
            | ExpressionKind::Apply { .. }
            | ExpressionKind::Array(_)
            | ExpressionKind::Access { .. }
            | ExpressionKind::Coerce(_) => {
                for part in parts_mut(expression) {
                    self.take_from(written, bound, part, early);
                }
            }
            _ => {}
        }
    }

    /// Whether the expression reads a written map, in a call that only reads it, uses only locals
    /// bound before the write, and answers a value that holds no container.
    fn is_early_read(
        &self,
        written: &[Followed],
        bound: &FxHashSet<LocalId>,
        expression: &Expression,
    ) -> bool {
        !matches!(expression.kind, ExpressionKind::Local(_) | ExpressionKind::Access { .. })
            && (holds_no_container(self.monotypes, expression.monotype, &mut vec![])
                || self.copies_into_own_map(expression)
                || self.only_tests_written(written, expression))
            && !self.writes_for_sure(expression)
            && self.reads_written(written, expression)
            && free_locals(expression).iter().all(|local| !bound.contains(local))
    }

    /// Whether the expression reads the written maps only inside callbacks that its calls run on
    /// the spot and that answer values holding no container, as the test of
    /// `Array.filter (\n -> not (Set.member n.town visited)) neighbours` does: nothing of the
    /// maps reaches what it answers, which a later write of them cannot change.
    fn only_tests_written(&self, written: &[Followed], expression: &Expression) -> bool {
        match &expression.kind {
            ExpressionKind::Lambda { .. } => false,
            _ if Followed::of(expression).is_some_and(|followed| written.contains(&followed)) => {
                false
            }
            ExpressionKind::Apply { arguments, .. } | ExpressionKind::Foreign { arguments, .. } => {
                arguments.iter().all(|argument| match &argument.kind {
                    ExpressionKind::Lambda { body, .. }
                        if !mentions_written(written, body)
                            || (runs_callback_while_reading(
                                self.operations,
                                expression,
                                argument,
                            ) && holds_no_container(
                                self.monotypes,
                                body.monotype,
                                &mut vec![],
                            )) =>
                    {
                        true
                    }
                    _ => self.only_tests_written(written, argument),
                }) && self.only_tests_written_in_function(written, expression)
            }
            _ => {
                let mut only_tests = true;
                for_each_child(expression, &mut |child| {
                    only_tests = only_tests && self.only_tests_written(written, child);
                });
                only_tests
            }
        }
    }

    /// Whether the function a call applies, when it is computed, reads none of the written maps.
    fn only_tests_written_in_function(&self, written: &[Followed], call: &Expression) -> bool {
        match &call.kind {
            ExpressionKind::Apply { function, .. } => self.only_tests_written(written, function),
            _ => true,
        }
    }

    /// Whether the expression is a filter, map, union or intersection, which answers a map of its
    /// own, of values that hold no container: a later write of the maps it read is none of it.
    fn copies_into_own_map(&self, expression: &Expression) -> bool {
        let ExpressionKind::Apply { function, arguments } = &expression.kind else { return false };
        let copies = map_operation(self.operations, function, arguments)
            .is_some_and(|operation| operation.copies());
        let values = self.shapes.get(&expression.monotype).map(|shape| shape.value);
        copies && values.is_some_and(|value| holds_no_container(self.monotypes, value, &mut vec![]))
    }

    fn reads_written(&self, written: &[Followed], expression: &Expression) -> bool {
        if let ExpressionKind::Apply { arguments, .. } | ExpressionKind::Foreign { arguments, .. } =
            &expression.kind
            && arguments.iter().any(|argument| {
                Followed::of(argument).is_some_and(|followed| written.contains(&followed))
                    && self.reads(expression, argument)
            })
        {
            return true;
        }
        let mut reads = false;
        for_each_child(expression, &mut |child| {
            reads = reads || self.reads_written(written, child);
        });
        reads
    }
}

/// The parts of an expression that are evaluated whenever it is, in no order the program states.
fn parts_mut(expression: &mut Expression) -> Vec<&mut Expression> {
    match &mut expression.kind {
        ExpressionKind::Record(fields) => fields.iter_mut().map(|(_, value)| value).collect(),
        ExpressionKind::Update { record, updates } => {
            let mut parts = vec![record.as_mut()];
            for update in updates {
                update_values_mut(update, &mut parts);
            }
            parts
        }
        ExpressionKind::Construct { arguments, .. }
        | ExpressionKind::Foreign { arguments, .. }
        | ExpressionKind::Array(arguments) => arguments.iter_mut().collect(),
        ExpressionKind::Apply { function, arguments } => {
            let mut parts = vec![function.as_mut()];
            parts.extend(arguments.iter_mut());
            parts
        }
        ExpressionKind::Access { record: inner, .. } | ExpressionKind::Coerce(inner) => {
            vec![inner.as_mut()]
        }
        _ => vec![],
    }
}

fn update_values_mut<'e>(update: &'e mut RecordUpdate, values: &mut Vec<&'e mut Expression>) {
    match update {
        RecordUpdate::Leaf { value, .. } => values.push(value),
        RecordUpdate::Branch { updates, .. } => {
            updates.iter_mut().for_each(|update| update_values_mut(update, values))
        }
    }
}

/// Whether a value of the type holds no map, array or other container a write could change:
/// scalars and strings, and records and data of them.
fn holds_no_container(
    monotypes: &Monotypes,
    monotype: MonotypeId,
    seen: &mut Vec<MonotypeId>,
) -> bool {
    if seen.contains(&monotype) {
        return false;
    }
    match monotypes.get(monotype) {
        Monotype::Int
        | Monotype::Number
        | Monotype::Boolean
        | Monotype::Char
        | Monotype::String
        | Monotype::Unit
        | Monotype::Int64
        | Monotype::UInt64 => true,
        Monotype::Record(fields) => {
            let fields: Vec<MonotypeId> = fields.iter().map(|field| field.monotype).collect();
            seen.push(monotype);
            let holds_none =
                fields.into_iter().all(|field| holds_no_container(monotypes, field, seen));
            seen.pop();
            holds_none
        }
        Monotype::Data(data) => {
            let Some(constructors) = monotypes.known_constructors(data) else { return false };
            let fields: Vec<MonotypeId> = constructors
                .iter()
                .flat_map(|constructor| constructor.fields.iter().copied())
                .collect();
            seen.push(monotype);
            let holds_none =
                fields.into_iter().all(|field| holds_no_container(monotypes, field, seen));
            seen.pop();
            holds_none
        }
        Monotype::Nullable(inner) => {
            let inner = *inner;
            holds_no_container(monotypes, inner, seen)
        }
        _ => false,
    }
}

/// Whether the expression uses the local of a written map anywhere.
fn mentions_written(written: &[Followed], expression: &Expression) -> bool {
    let free = free_locals(expression);
    written.iter().any(|followed| free.contains(&followed.local))
}
