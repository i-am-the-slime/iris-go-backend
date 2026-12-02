//! Loops that count an Int to a bound while adding the same amount to other Ints, as the sums
//! they come to.
//!
//! ```go
//! for {
//!     if remaining <= 0 { ref.Value = total; return }
//!     total += step
//!     remaining -= 1
//! }
//! ```
//!
//! runs `max(remaining, 0)` times and adds `step` each time, so it is
//!
//! ```go
//! iterations := 0
//! if remaining > 0 { iterations = remaining; remaining = 0 }
//! total = total + step*iterations
//! ref.Value = total
//! return
//! ```
//!
//! - **Shape in**: a `for {}` whose body first tests a counter, leaving the loop on a block that
//!   returns, and otherwise only assigns locals and the fields of local struct values: the
//!   counter one more or one less, Ints the same amount more or less (an accumulator), and the
//!   others a value of the counter or of nothing the loop changes (the last write wins).
//!   Also a `for i := range count` whose body only adds to Int locals an affine function of
//!   `i`, at every step or at the steps where an affine function of `i` is even or odd.
//! - **Shape out**: the number of iterations, from the counter and its bound; each accumulator
//!   plus its amount times that number; each last write as the last iteration makes it; then
//!   the block that left the loop.
//!   For a range, each sum as a closed formula of the number of steps it takes: the
//!   triangle number of an affine amount, over every step or every other one.
//! - **Why not earlier**: the references of an `Effect` or `ST` loop are locals only once
//!   promote-references and keep-parameter-cells have kept them there. It runs once before
//!   split-struct-locals as well, so that a record a loop updates stays one struct when the
//!   loop goes.
//! - **Relies on**: tail-loops and the emitter writing self tail calls as `for {}`; Int being Go's
//!   `int`, whose `+` and `*` wrap at the same width, so that `total + step*iterations` is
//!   what adding `step` that many times comes to even when it wraps; and a counter stepping by
//!   one towards a bound that it equals after `counter - bound` steps, also modulo that width.
//! - **Leaves for**: drop-unreferenced-definitions, for a counter nothing reads afterwards.
//! - **Pays on**: <altbak Polymorphism, 99.9%>, <altbak EffectRefModify10000, 99.9%>,
//!   <altbak STRefWrite10000, 99.9%>, <altbak RecordSetLarge1000, 95%>, <altbak ArrayOps, 99.6%>.
//! - **Fires on**: 1805906001_a_loop_that_counts_to_a_bound_adds_its_step_once_times_the_count,
//!   1805906002_a_closed_int_or_boolean_expression_is_worked_out_at_compile_time,
//!   1805906003_a_counted_loop_that_updates_record_fields_adds_their_steps_once,
//!   1805906102_a_sum_over_a_range_of_an_affine_value_at_every_step_or_every_other_is_worked_out_without_a_loop.
//!
//! The amounts and bounds are read once instead of at every iteration, so they must be pure and
//! unable to fail: locals, constants, fields and arithmetic that cannot panic. A loop the bound
//! keeps from ending, such as one that counts down to a bound above it, comes to the value it
//! would have if Int wrapped, where Go would spin through the whole range of `int`.

use rustc_hash::{FxHashMap, FxHashSet};

use super::headers::fresh;
use super::scalars::Structs;
use crate::go_traversal::{self, Walk};
use crate::syntax::{
    GoBinaryOperator, GoDeclaration, GoExpression, GoPackage, GoQualifier, GoStatement, GoType,
    GoUnaryOperator,
};

pub(super) fn close_counted_loops(declarations: &mut [GoDeclaration], structs: &Structs) {
    for declaration in declarations {
        if !matches!(declaration, GoDeclaration::Function { .. }) {
            continue;
        }
        let types = local_types(declaration, structs);
        let names = declaration.all_names();
        go_traversal::declaration(&mut Closing { types, structs, names }, declaration);
    }
}

struct Closing<'a> {
    /// The types of the locals that have one type wherever their name is bound.
    types: FxHashMap<String, GoType>,
    structs: &'a Structs,
    names: FxHashSet<String>,
}

/// What an iteration assigns: a local, or a field of a local struct value.
#[derive(Clone, PartialEq, Eq, Hash, PartialOrd, Ord)]
enum Place {
    Local(String),
    Field(String, String),
}

impl Place {
    fn root(&self) -> &str {
        match self {
            Place::Local(local) | Place::Field(local, _) => local,
        }
    }

    fn expression(&self) -> GoExpression {
        match self {
            Place::Local(local) => identifier(local),
            Place::Field(local, field) => {
                GoExpression::Field { value: Box::new(identifier(local)), name: field.clone() }
            }
        }
    }

    fn is(&self, expression: &GoExpression) -> bool {
        match (self, strip(expression)) {
            (Place::Local(local), GoExpression::Identifier(name)) => local == name,
            (Place::Field(local, field), GoExpression::Field { value, name }) => {
                field == name && is_identifier(value, local)
            }
            _ => false,
        }
    }
}

impl Walk for Closing<'_> {
    fn block(&mut self, body: &mut Vec<GoStatement>) {
        let mut index = 0;
        while index < body.len() {
            go_traversal::statement(self, &mut body[index]);
            let closed = match &body[index] {
                GoStatement::Loop(looped) => self.closed(looped, None),
                GoStatement::LabeledLoop { label, body, .. } => self.closed(body, Some(label)),
                GoStatement::Range { index, element, iterable, body } if element == "_" => {
                    self.summed(index.as_deref(), iterable, body)
                }
                _ => None,
            };
            match closed {
                Some(closed) => {
                    let length = closed.len();
                    body.splice(index..=index, closed);
                    index += length;
                }
                None => index += 1,
            }
        }
    }
}

impl Closing<'_> {
    /// The statements that do what the loop does, if it is a counted loop.
    fn closed(&mut self, looped: &[GoStatement], label: Option<&str>) -> Option<Vec<GoStatement>> {
        let (test, exit, steps) = split(looped)?;
        let exit = leaving(exit, label, &test)?;
        let updates = updates(&steps, &|local| self.struct_fields(local).is_some())?;
        let changed: FxHashSet<&str> = updates.keys().map(Place::root).collect();
        let (counter, relation, bound) = test.counter_and_bound(&changed)?;
        let counter_place = Place::Local(counter.to_string());
        if !self.is_int(&counter_place) || !is_invariant(&bound, &changed) {
            return None;
        }
        let step = counter_step(counter, updates.get(&counter_place)?)?;
        let count = Count::of(relation, step, bound)?;
        let mut accumulated = vec![];
        let mut last_writes = vec![];
        for (place, update) in &updates {
            if *place == counter_place {
                continue;
            }
            if let Some(accumulation) = self.accumulation(place, update, &changed) {
                accumulated.push((place.clone(), accumulation));
            } else if is_last_write(update, counter, &changed) {
                let last_counter = count.last_counter(step);
                let known = |name: &str| (name == counter).then(|| last_counter.clone());
                let last = substitute(update, &known);
                last_writes.push((place.clone(), last));
            } else {
                return None;
            }
        }
        accumulated.sort_by(|left, right| left.0.cmp(&right.0));
        last_writes.sort_by(|left, right| left.0.cmp(&right.0));
        let mut when_ran = vec![];
        if reads(exit, counter) {
            when_ran.push(assign(&counter_place, count.final_counter()));
        }
        when_ran.extend(last_writes.into_iter().map(|(place, value)| assign(&place, value)));
        if when_ran.is_empty() && accumulated.is_empty() {
            return Some(exit.to_vec());
        }
        let iterations = fresh("iterations", &mut self.names);
        let mut statements = count.counting(&iterations, counter);
        if !when_ran.is_empty() {
            let ran = binary(GoBinaryOperator::NotEqual, identifier(&iterations), integer(0));
            statements.push(GoStatement::If { condition: ran, then: when_ran, otherwise: vec![] });
        }
        for (place, Accumulation { operator, amount }) in accumulated {
            let total = times(amount, identifier(&iterations));
            statements.push(assign(&place, binary(operator, place.expression(), total)));
        }
        statements.extend(exit.iter().cloned());
        Some(statements)
    }

    /// `place + amount`, `amount + place` or `place - amount`, for an Int place and an amount
    /// the loop does not change.
    fn accumulation(
        &self,
        place: &Place,
        update: &GoExpression,
        changed: &FxHashSet<&str>,
    ) -> Option<Accumulation> {
        if !self.is_int(place) {
            return None;
        }
        let GoExpression::Binary { operator, left, right } = strip(update) else { return None };
        let amount = match operator {
            GoBinaryOperator::Add if place.is(left) => right,
            GoBinaryOperator::Add if place.is(right) => left,
            GoBinaryOperator::Subtract if place.is(left) => right,
            _ => return None,
        };
        is_invariant(amount, changed)
            .then(|| Accumulation { operator: *operator, amount: (**amount).clone() })
    }

    fn is_int(&self, place: &Place) -> bool {
        match place {
            Place::Local(local) => self.types.get(local) == Some(&GoType::Int),
            Place::Field(local, field) => self.struct_fields(local).is_some_and(|fields| {
                fields.iter().any(|(name, type_)| name == field && *type_ == GoType::Int)
            }),
        }
    }

    /// The fields of a local that holds a struct value, not a pointer to one.
    fn struct_fields(&self, local: &str) -> Option<&Vec<(String, GoType)>> {
        let GoType::Named(name) = self.types.get(local)? else { return None };
        self.structs.get(name)
    }
}

struct Accumulation {
    operator: GoBinaryOperator,
    amount: GoExpression,
}

/// How the loop tests its counter before each iteration.
enum Test<'a> {
    Condition(&'a GoExpression),
    /// `switch counter { case value: … }`.
    Case(&'a str, &'a GoExpression),
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Relation {
    Equal,
    Less,
    LessOrEqual,
    Greater,
    GreaterOrEqual,
}

impl<'a> Test<'a> {
    /// The counter, how the test compares it, and what with, the counter on the left.
    fn counter_and_bound(
        &self,
        changed: &FxHashSet<&str>,
    ) -> Option<(&'a str, Relation, GoExpression)> {
        let condition = match self {
            Test::Case(counter, value) => {
                return Some((counter, Relation::Equal, (*value).clone()));
            }
            Test::Condition(condition) => strip(condition),
        };
        let GoExpression::Binary { operator, left, right } = condition else { return None };
        let relation = match operator {
            GoBinaryOperator::Equal => Relation::Equal,
            GoBinaryOperator::LessThan => Relation::Less,
            GoBinaryOperator::LessThanOrEqual => Relation::LessOrEqual,
            GoBinaryOperator::GreaterThan => Relation::Greater,
            GoBinaryOperator::GreaterThanOrEqual => Relation::GreaterOrEqual,
            _ => return None,
        };
        let changing = |side: &'a GoExpression| match strip(side) {
            GoExpression::Identifier(name) if changed.contains(name.as_str()) => Some(name),
            _ => None,
        };
        if let Some(counter) = changing(left) {
            return Some((counter.as_str(), relation, (**right).clone()));
        }
        let counter = changing(right)?;
        let flipped = match relation {
            Relation::Equal => Relation::Equal,
            Relation::Less => Relation::Greater,
            Relation::LessOrEqual => Relation::GreaterOrEqual,
            Relation::Greater => Relation::Less,
            Relation::GreaterOrEqual => Relation::LessOrEqual,
        };
        Some((counter.as_str(), flipped, (**left).clone()))
    }
}

/// How many times the loop runs and where it leaves its counter.
enum Count {
    /// It stops when the counter, stepping by `step`, equals `bound`.
    Equal { bound: GoExpression, step: i64 },
    /// It stops when the counter, stepping by `step`, has passed `target`'s far side: it runs
    /// while the counter is above the target counting down, or below it counting up.
    Passing { target: GoExpression, step: i64 },
}

impl Count {
    fn of(relation: Relation, step: i64, bound: GoExpression) -> Option<Count> {
        let target = match (relation, step) {
            (Relation::Equal, _) => return Some(Count::Equal { bound, step }),
            (Relation::LessOrEqual, -1) | (Relation::GreaterOrEqual, 1) => bound,
            (Relation::Less, -1) => plus(bound, -1),
            (Relation::Greater, 1) => plus(bound, 1),
            _ => return None,
        };
        Some(Count::Passing { target, step })
    }

    /// Defines `iterations` as how often the loop runs from the counter's current value.
    fn counting(&self, iterations: &str, counter: &str) -> Vec<GoStatement> {
        let distance = |from: GoExpression, to: GoExpression| minus(from, to);
        match self {
            Count::Equal { bound, step } => {
                let count = match step {
                    -1 => distance(identifier(counter), bound.clone()),
                    _ => distance(bound.clone(), identifier(counter)),
                };
                vec![define(iterations, count)]
            }
            Count::Passing { target, step } => {
                let (operator, count) = match step {
                    -1 => (
                        GoBinaryOperator::GreaterThan,
                        distance(identifier(counter), target.clone()),
                    ),
                    _ => {
                        (GoBinaryOperator::LessThan, distance(target.clone(), identifier(counter)))
                    }
                };
                let runs = binary(operator, identifier(counter), target.clone());
                vec![
                    define(iterations, integer(0)),
                    GoStatement::If {
                        condition: runs,
                        then: vec![assign(&Place::Local(iterations.to_string()), count)],
                        otherwise: vec![],
                    },
                ]
            }
        }
    }

    /// The counter's value at the start of the last iteration.
    fn last_counter(&self, step: i64) -> GoExpression {
        match self {
            Count::Equal { bound, .. } => plus(bound.clone(), -step),
            Count::Passing { target, .. } => plus(target.clone(), -step),
        }
    }

    /// The counter's value after a loop that ran at least once.
    fn final_counter(&self) -> GoExpression {
        match self {
            Count::Equal { bound, .. } => bound.clone(),
            Count::Passing { target, .. } => target.clone(),
        }
    }
}

/// The test, the block that leaves the loop, and the statements of an iteration.
fn split(looped: &[GoStatement]) -> Option<(Test<'_>, &[GoStatement], Vec<&GoStatement>)> {
    let mut statements =
        looped.iter().filter(|statement| !matches!(statement, GoStatement::Line(_)));
    let first = statements.next()?;
    let rest: Vec<&GoStatement> = statements.collect();
    match first {
        GoStatement::If { condition, then, otherwise } if otherwise.is_empty() => {
            Some((Test::Condition(condition), then, rest))
        }
        GoStatement::If { condition, then, otherwise } if rest.is_empty() => {
            Some((Test::Condition(condition), then, otherwise.iter().collect()))
        }
        GoStatement::Switch { value: Some(GoExpression::Identifier(counter)), cases, default }
            if rest.is_empty() =>
        {
            let ([case], Some(default)) = (cases.as_slice(), default) else { return None };
            let [value] = case.values.as_slice() else { return None };
            Some((Test::Case(counter, value), &case.body, default.body.iter().collect()))
        }
        _ => None,
    }
}

/// The block that leaves the loop, without the `break` that ends it: it ends in a `return` or a
/// break out of the loop, and holds nothing else that continues or breaks a loop.
fn leaving<'a>(
    exit: &'a [GoStatement],
    label: Option<&str>,
    test: &Test<'_>,
) -> Option<&'a [GoStatement]> {
    let end = exit.iter().rposition(|statement| !matches!(statement, GoStatement::Line(_)))?;
    let (last, before) = (&exit[end], &exit[..end]);
    if !before.iter().all(stays_in_its_block) {
        return None;
    }
    // A plain `break` in a `switch` leaves the switch, not the loop.
    let in_switch = matches!(test, Test::Case(..));
    match last {
        GoStatement::Return(_) if stays_in_its_block(last) => Some(&exit[..=end]),
        GoStatement::Break if !in_switch => Some(before),
        GoStatement::BreakTo(to) if Some(to.as_str()) == label => Some(before),
        _ => None,
    }
}

fn stays_in_its_block(statement: &GoStatement) -> bool {
    match statement {
        GoStatement::Continue
        | GoStatement::Break
        | GoStatement::BreakTo(_)
        | GoStatement::Loop(_)
        | GoStatement::LabeledLoop { .. }
        | GoStatement::Range { .. }
        | GoStatement::Counting { .. }
        | GoStatement::CountingDown { .. } => false,
        GoStatement::If { then, otherwise, .. } => {
            then.iter().chain(otherwise).all(stays_in_its_block)
        }
        GoStatement::Switch { cases, default, .. } => {
            let defaulted = default.iter().flat_map(|default| &default.body);
            cases.iter().flat_map(|case| &case.body).chain(defaulted).all(stays_in_its_block)
        }
        GoStatement::IfAssert { then, .. } => then.iter().all(stays_in_its_block),
        _ => true,
    }
}

/// What an iteration leaves in a local, in terms of the values at its start.
#[derive(Clone)]
enum Symbolic {
    Value(GoExpression),
    /// A struct value: `base` with the fields listed replaced.
    Struct(GoExpression, Vec<(String, GoExpression)>),
}

/// What each place an iteration assigns holds at its end, in terms of the values at its start.
/// `is_struct` tells the locals that hold struct values, whose fields an iteration may assign.
fn updates(
    steps: &[&GoStatement],
    is_struct: &dyn Fn(&str) -> bool,
) -> Option<FxHashMap<Place, GoExpression>> {
    let mut carried: FxHashMap<String, Symbolic> = FxHashMap::default();
    let mut temporaries: FxHashMap<String, Symbolic> = FxHashMap::default();
    let (last, assignments) = steps.split_last()?;
    let assignments = match last {
        GoStatement::Continue => assignments,
        _ => steps,
    };
    for assignment in assignments {
        let (targets, values, defining) = match assignment {
            GoStatement::Assign { targets, values } => (targets.clone(), values, false),
            GoStatement::Define { names, values } => {
                (names.iter().map(|name| identifier(name)).collect(), values, true)
            }
            _ => return None,
        };
        if targets.len() != values.len() {
            return None;
        }
        let known = |name: &str| carried.get(name).or_else(|| temporaries.get(name)).cloned();
        let mut assigned = vec![];
        for (target, value) in targets.iter().zip(values) {
            let value = symbolic(value, &known)?;
            let (local, value) = match target {
                GoExpression::Identifier(local) => (local.clone(), value),
                GoExpression::Field { value: record, name } if !defining => {
                    let GoExpression::Identifier(local) = record.as_ref() else { return None };
                    let Symbolic::Value(field) = value else { return None };
                    if !is_struct(local) {
                        return None;
                    }
                    let mut fields = match known(local) {
                        Some(Symbolic::Struct(base, fields)) => (base, fields),
                        Some(Symbolic::Value(base)) => (base, vec![]),
                        None => (identifier(local), vec![]),
                    };
                    fields.1.retain(|(other, _)| other != name);
                    fields.1.push((name.clone(), field));
                    (local.clone(), Symbolic::Struct(fields.0, fields.1))
                }
                _ => return None,
            };
            assigned.push((local, value));
        }
        for (local, value) in assigned {
            let in_temporaries = temporaries.contains_key(&local);
            let (into, other) = match defining || in_temporaries {
                true => (&mut temporaries, &carried),
                false => (&mut carried, &temporaries),
            };
            if other.contains_key(&local) {
                return None;
            }
            into.insert(local, value);
        }
    }
    let mut places = FxHashMap::default();
    for (local, update) in carried {
        match update {
            Symbolic::Value(value) => {
                if !is_identifier(&value, &local) {
                    places.insert(Place::Local(local), value);
                }
            }
            Symbolic::Struct(base, fields) => {
                if !is_identifier(&base, &local) {
                    return None;
                }
                for (field, value) in fields {
                    let place = Place::Field(local.clone(), field);
                    if !place.is(&value) {
                        places.insert(place, value);
                    }
                }
            }
        }
    }
    Some(places)
}

/// The value an iteration computes, with the locals it already assigned read as what they hold:
/// a field of a struct it built as that field's value, and the struct itself whole.
fn symbolic(value: &GoExpression, known: &dyn Fn(&str) -> Option<Symbolic>) -> Option<Symbolic> {
    if let GoExpression::Identifier(local) = strip(value)
        && let Some(structure @ Symbolic::Struct(..)) = known(local)
    {
        return Some(structure);
    }
    let mut read = value.clone();
    let mut reading = Reading { known, failed: false };
    reading.expression(&mut read);
    (!reading.failed).then_some(Symbolic::Value(read))
}

struct Reading<'a> {
    known: &'a dyn Fn(&str) -> Option<Symbolic>,
    failed: bool,
}

impl Walk for Reading<'_> {
    fn expression(&mut self, expression: &mut GoExpression) {
        match expression {
            GoExpression::Field { value, name } => {
                if let GoExpression::Identifier(local) = value.as_ref()
                    && let Some(Symbolic::Struct(base, fields)) = (self.known)(local)
                {
                    *expression = match fields.iter().find(|(field, _)| field == name) {
                        Some((_, field)) => field.clone(),
                        None => GoExpression::Field { value: Box::new(base), name: name.clone() },
                    };
                    return;
                }
                go_traversal::expression(self, expression)
            }
            GoExpression::Identifier(local) => match (self.known)(local) {
                Some(Symbolic::Value(value)) => *expression = value,
                Some(Symbolic::Struct(..)) => self.failed = true,
                None => {}
            },
            GoExpression::Function { .. } => self.failed = true,
            _ => go_traversal::expression(self, expression),
        }
    }
}

/// The counter's step: `counter - 1`, `counter + 1` or `1 + counter`.
pub(super) fn counter_step(counter: &str, update: &GoExpression) -> Option<i64> {
    let GoExpression::Binary { operator, left, right } = strip(update) else { return None };
    let one = |side: &GoExpression| matches!(strip(side), GoExpression::Integer(1));
    match operator {
        GoBinaryOperator::Subtract if is_identifier(left, counter) && one(right) => Some(-1),
        GoBinaryOperator::Add
            if is_identifier(left, counter) && one(right)
                || is_identifier(right, counter) && one(left) =>
        {
            Some(1)
        }
        _ => None,
    }
}

/// Whether the local's update reads nothing the loop changes but the counter, so that the last
/// iteration's write is the one left.
fn is_last_write(update: &GoExpression, counter: &str, changed: &FxHashSet<&str>) -> bool {
    let others: FxHashSet<&str> = changed.iter().copied().filter(|&name| name != counter).collect();
    is_invariant(update, &others)
}

/// Whether the expression reads none of the `changed` locals and evaluates without effects or
/// failure, so that reading it once stands for reading it at every iteration.
pub(super) fn is_invariant(expression: &GoExpression, changed: &FxHashSet<&str>) -> bool {
    match expression {
        GoExpression::Identifier(name) => !changed.contains(name.as_str()),
        GoExpression::Integer(_)
        | GoExpression::Float(_)
        | GoExpression::Boolean(_)
        | GoExpression::Rune(_)
        | GoExpression::String(_) => true,
        GoExpression::Attributed { value, .. } | GoExpression::Field { value, .. } => {
            is_invariant(value, changed)
        }
        GoExpression::Unary { operator, operand } => {
            *operator != GoUnaryOperator::Dereference && is_invariant(operand, changed)
        }
        GoExpression::Conversion { type_: GoType::Int | GoType::Float64, value } => {
            is_invariant(value, changed)
        }
        GoExpression::Binary { operator, left, right } => {
            let total = !matches!(
                operator,
                GoBinaryOperator::Divide
                    | GoBinaryOperator::Remainder
                    | GoBinaryOperator::ShiftLeft
                    | GoBinaryOperator::ShiftRight
            );
            total && is_invariant(left, changed) && is_invariant(right, changed)
        }
        _ => false,
    }
}

/// The types of the names the declaration binds to values of one type only.
pub(super) fn local_types(
    declaration: &GoDeclaration,
    structs: &Structs,
) -> FxHashMap<String, GoType> {
    let mut bindings = Bindings::default();
    if let GoDeclaration::Function { parameters, body, .. } = declaration {
        bindings.parameters(parameters);
        bindings.statements(body);
    }
    let mut types: FxHashMap<String, GoType> = FxHashMap::default();
    loop {
        let mut found: FxHashMap<String, Option<GoType>> = FxHashMap::default();
        for (name, binding) in &bindings.all {
            let type_ = match binding {
                Binding::Typed(type_) => Some(type_.clone()),
                Binding::Valued(value) => type_of(value, &types, structs),
                Binding::Unknown => None,
            };
            found
                .entry(name.clone())
                .and_modify(|known| {
                    if known.as_ref() != type_.as_ref() {
                        *known = None;
                    }
                })
                .or_insert(type_);
        }
        let settled: FxHashMap<String, GoType> =
            found.into_iter().filter_map(|(name, type_)| Some((name, type_?))).collect();
        if settled == types {
            break;
        }
        types = settled;
    }
    types
}

#[derive(Default)]
struct Bindings {
    all: Vec<(String, Binding)>,
}

enum Binding {
    Typed(GoType),
    Valued(GoExpression),
    Unknown,
}

impl Bindings {
    fn parameters(&mut self, parameters: &[(String, GoType)]) {
        for (name, type_) in parameters {
            self.all.push((name.clone(), Binding::Typed(type_.clone())));
        }
    }

    fn statements(&mut self, statements: &[GoStatement]) {
        for statement in statements {
            self.statement(statement);
        }
    }

    fn statement(&mut self, statement: &GoStatement) {
        match statement {
            GoStatement::Define { names, values } => {
                let single = names.len() == values.len();
                for (index, name) in names.iter().enumerate() {
                    let binding = match single {
                        true => Binding::Valued(values[index].clone()),
                        false if counts_range_steps(values) => Binding::Typed(GoType::Int),
                        false => Binding::Unknown,
                    };
                    self.all.push((name.clone(), binding));
                }
                values.iter().for_each(|value| self.expression(value));
            }
            GoStatement::Variable { name, type_, value } => {
                self.all.push((name.clone(), Binding::Typed(type_.clone())));
                value.iter().for_each(|value| self.expression(value));
            }
            GoStatement::Range { index, element, iterable, body } => {
                if let Some(index) = index {
                    self.all.push((index.clone(), Binding::Typed(GoType::Int)));
                }
                self.all.push((element.clone(), Binding::Unknown));
                self.expression(iterable);
                self.statements(body);
            }
            GoStatement::Counting { variable, start, end, body } => {
                self.all.push((variable.clone(), Binding::Typed(GoType::Int)));
                self.expression(start);
                self.expression(end);
                self.statements(body);
            }
            GoStatement::CountingDown { variable, start, body } => {
                self.all.push((variable.clone(), Binding::Typed(GoType::Int)));
                self.expression(start);
                self.statements(body);
            }
            GoStatement::IfAssert { name, value, type_, then } => {
                self.all.push((name.clone(), Binding::Typed(type_.clone())));
                self.expression(value);
                self.statements(then);
            }
            GoStatement::If { condition, then, otherwise } => {
                self.expression(condition);
                self.statements(then);
                self.statements(otherwise);
            }
            GoStatement::Switch { value, cases, default } => {
                value.iter().for_each(|value| self.expression(value));
                for case in cases {
                    case.values.iter().for_each(|value| self.expression(value));
                    self.statements(&case.body);
                }
                if let Some(default) = default {
                    self.statements(&default.body);
                }
            }
            GoStatement::Loop(body) | GoStatement::LabeledLoop { body, .. } => {
                self.statements(body)
            }
            GoStatement::Assign { values, .. } => {
                values.iter().for_each(|value| self.expression(value))
            }
            GoStatement::Expression(value)
            | GoStatement::Defer(value)
            | GoStatement::Return(Some(value)) => self.expression(value),
            GoStatement::Return(None)
            | GoStatement::Continue
            | GoStatement::Break
            | GoStatement::BreakTo(_)
            | GoStatement::Line(_) => {}
        }
    }

    /// The bindings of the function literals in the expression.
    fn expression(&mut self, expression: &GoExpression) {
        let mut literals = Literals::default();
        literals.expression(&mut expression.clone());
        for (parameters, body) in literals.found {
            self.parameters(&parameters);
            self.statements(&body);
        }
    }
}

/// A function literal's parameters, by name and type.
type Parameters = Vec<(String, GoType)>;

/// The parameters and bodies of the outermost function literals in an expression.
#[derive(Default)]
struct Literals {
    found: Vec<(Parameters, Vec<GoStatement>)>,
}

impl Walk for Literals {
    fn expression(&mut self, value: &mut GoExpression) {
        match value {
            GoExpression::Function { parameters, body, .. } => {
                self.found.push((parameters.clone(), body.clone()))
            }
            value => go_traversal::expression(self, value),
        }
    }
}

/// The Go type of a value, where the types of the locals it reads say.
fn type_of(
    value: &GoExpression,
    types: &FxHashMap<String, GoType>,
    structs: &Structs,
) -> Option<GoType> {
    match value {
        GoExpression::Integer(_) => Some(GoType::Int),
        GoExpression::Identifier(name) => types.get(name).cloned(),
        GoExpression::Attributed { value, .. } => type_of(value, types, structs),
        GoExpression::Conversion { type_, .. } => Some(type_.clone()),
        GoExpression::Unary { operator: GoUnaryOperator::Negate, operand } => {
            type_of(operand, types, structs)
        }
        GoExpression::Binary { operator, left, right } if is_arithmetic(*operator) => {
            let typed = |side: &GoExpression| match side {
                GoExpression::Integer(_) => None,
                side => type_of(side, types, structs),
            };
            typed(left).or_else(|| typed(right)).or_else(|| {
                matches!((&**left, &**right), (GoExpression::Integer(_), GoExpression::Integer(_)))
                    .then_some(GoType::Int)
            })
        }
        GoExpression::Field { value, name } => match type_of(value, types, structs)? {
            GoType::Pointer(pointed) => match *pointed {
                GoType::Generic { name: generic, arguments }
                    if generic == "Ref" && name == "Value" =>
                {
                    let [argument] = arguments.as_slice() else { return None };
                    Some(argument.clone())
                }
                GoType::Struct(fields) => field_type(&fields, name),
                _ => None,
            },
            GoType::Struct(fields) => field_type(&fields, name),
            GoType::Named(named) => {
                let fields = structs.get(&named)?;
                fields.iter().find(|(field, _)| field == name).map(|(_, type_)| type_.clone())
            }
            _ => None,
        },
        _ => None,
    }
}

fn field_type(fields: &[crate::syntax::StructField], name: &str) -> Option<GoType> {
    fields.iter().find(|field| field.name == name).map(|field| field.type_.clone())
}

fn is_arithmetic(operator: GoBinaryOperator) -> bool {
    matches!(
        operator,
        GoBinaryOperator::Add
            | GoBinaryOperator::Subtract
            | GoBinaryOperator::Multiply
            | GoBinaryOperator::Divide
            | GoBinaryOperator::Remainder
            | GoBinaryOperator::BitwiseAnd
            | GoBinaryOperator::BitwiseOr
            | GoBinaryOperator::BitwiseXor
    )
}

/// The expression with each local `known` gives a value for read as that value, all at once,
/// outside function literals that bind one of them again.
pub(super) fn substitute(
    expression: &GoExpression,
    known: &dyn Fn(&str) -> Option<GoExpression>,
) -> GoExpression {
    let mut substituted = expression.clone();
    Substitution { known }.expression(&mut substituted);
    substituted
}

struct Substitution<'a> {
    known: &'a dyn Fn(&str) -> Option<GoExpression>,
}

impl Walk for Substitution<'_> {
    fn expression(&mut self, expression: &mut GoExpression) {
        match expression {
            GoExpression::Identifier(name) => {
                if let Some(value) = (self.known)(name) {
                    *expression = value;
                }
            }
            GoExpression::Function { parameters, .. }
                if parameters.iter().any(|(parameter, _)| (self.known)(parameter).is_some()) => {}
            _ => go_traversal::expression(self, expression),
        }
    }
}

pub(super) fn strip(expression: &GoExpression) -> &GoExpression {
    match expression {
        GoExpression::Attributed { value, .. } => strip(value),
        expression => expression,
    }
}

fn is_identifier(expression: &GoExpression, local: &str) -> bool {
    matches!(strip(expression), GoExpression::Identifier(name) if name == local)
}

fn identifier(name: &str) -> GoExpression {
    GoExpression::Identifier(name.to_string())
}

fn integer(value: i64) -> GoExpression {
    GoExpression::Integer(value)
}

fn binary(operator: GoBinaryOperator, left: GoExpression, right: GoExpression) -> GoExpression {
    GoExpression::Binary { operator, left: Box::new(left), right: Box::new(right) }
}

/// `value + offset`, folding constants.
fn plus(value: GoExpression, offset: i64) -> GoExpression {
    match value {
        _ if offset == 0 => value,
        GoExpression::Integer(constant) => match constant.checked_add(offset) {
            Some(sum) => integer(sum),
            None => binary(GoBinaryOperator::Add, integer(constant), integer(offset)),
        },
        GoExpression::Binary { operator: GoBinaryOperator::Add, left, right }
            if matches!(*right, GoExpression::Integer(_)) =>
        {
            let GoExpression::Integer(constant) = *right else { unreachable!() };
            match constant.checked_add(offset) {
                Some(sum) => plus(*left, sum),
                None => binary(GoBinaryOperator::Add, *left, integer(constant)),
            }
        }
        GoExpression::Binary { operator: GoBinaryOperator::Subtract, left, right }
            if matches!(*right, GoExpression::Integer(_)) =>
        {
            let GoExpression::Integer(constant) = *right else { unreachable!() };
            match offset.checked_sub(constant) {
                Some(sum) => plus(*left, sum),
                None => binary(GoBinaryOperator::Subtract, *left, integer(constant)),
            }
        }
        value if offset < 0 && offset != i64::MIN => {
            binary(GoBinaryOperator::Subtract, value, integer(-offset))
        }
        value => binary(GoBinaryOperator::Add, value, integer(offset)),
    }
}

/// `from - to`, folding a constant `to`.
fn minus(from: GoExpression, to: GoExpression) -> GoExpression {
    match to {
        GoExpression::Integer(constant) if constant != i64::MIN => plus(from, -constant),
        to => binary(GoBinaryOperator::Subtract, from, to),
    }
}

/// `amount * count`, leaving out a factor of one.
fn times(amount: GoExpression, count: GoExpression) -> GoExpression {
    match amount {
        GoExpression::Integer(1) => count,
        amount => binary(GoBinaryOperator::Multiply, amount, count),
    }
}

fn define(name: &str, value: GoExpression) -> GoStatement {
    GoStatement::Define { names: vec![name.to_string()], values: vec![value] }
}

fn assign(place: &Place, value: GoExpression) -> GoStatement {
    GoStatement::Assign { targets: vec![place.expression()], values: vec![value] }
}

/// Whether the statements read the local.
fn reads(statements: &[GoStatement], local: &str) -> bool {
    let mut read = false;
    for statement in statements {
        go_traversal::each_expression_in_statement(&mut statement.clone(), |expression| {
            read |= matches!(expression, GoExpression::Identifier(name) if name == local);
        });
    }
    read
}

/// Whether the values are the runtime's `array.RangeSteps(first, last)`, whose step and count
/// are Ints.
fn counts_range_steps(values: &[GoExpression]) -> bool {
    let [GoExpression::Call { function, .. }] = values else { return false };
    matches!(function.as_ref(), GoExpression::Qualified { package: GoQualifier::Package(GoPackage::Array), name } if name == "RangeSteps")
}

/// `c0 + c1*i`: an Int that a counter `i` changes by the same amount at each step.
struct Affine {
    constant: GoExpression,
    slope: GoExpression,
}

impl Affine {
    /// The expression as an affine function of `counter`, its coefficients reading nothing in
    /// `changed`.
    fn of(expression: &GoExpression, counter: &str, changed: &FxHashSet<&str>) -> Option<Affine> {
        let mut unchanged = changed.clone();
        unchanged.insert(counter);
        if is_invariant(expression, &unchanged) {
            return Some(Affine { constant: expression.clone(), slope: integer(0) });
        }
        match strip(expression) {
            GoExpression::Identifier(name) if name == counter => {
                Some(Affine { constant: integer(0), slope: integer(1) })
            }
            GoExpression::Unary { operator: GoUnaryOperator::Negate, operand } => {
                let negated = Affine::of(operand, counter, changed)?;
                Some(Affine {
                    constant: difference(integer(0), negated.constant),
                    slope: difference(integer(0), negated.slope),
                })
            }
            GoExpression::Binary { operator, left, right } => {
                let left = Affine::of(left, counter, changed)?;
                let right = Affine::of(right, counter, changed)?;
                match operator {
                    GoBinaryOperator::Add => Some(Affine {
                        constant: sum(left.constant, right.constant),
                        slope: sum(left.slope, right.slope),
                    }),
                    GoBinaryOperator::Subtract => Some(Affine {
                        constant: difference(left.constant, right.constant),
                        slope: difference(left.slope, right.slope),
                    }),
                    GoBinaryOperator::Multiply => {
                        let (scaled, factor) = match (is_zero(&left.slope), is_zero(&right.slope)) {
                            (true, _) => (right, left.constant),
                            (_, true) => (left, right.constant),
                            _ => return None,
                        };
                        Some(Affine {
                            constant: product(scaled.constant, factor.clone()),
                            slope: product(scaled.slope, factor),
                        })
                    }
                    _ => None,
                }
            }
            _ => None,
        }
    }
}

/// Which steps of a counted range a sum takes: all, or those where an affine Int has a parity.
enum Selection {
    All,
    Parity { tested: Affine, odd: bool },
}

impl Closing<'_> {
    /// The statements that do what a `for i := range count` loop does, if it only adds an affine
    /// function of `i` to Int locals, each at every step or at the steps where an affine
    /// function of `i` is even or odd.
    fn summed(
        &mut self,
        counter: Option<&str>,
        count: &GoExpression,
        body: &[GoStatement],
    ) -> Option<Vec<GoStatement>> {
        let count_is_int = match strip(count) {
            GoExpression::Integer(_) => true,
            GoExpression::Identifier(name) => self.types.get(name) == Some(&GoType::Int),
            _ => false,
        };
        if !count_is_int {
            return None;
        }
        let counter = counter.unwrap_or("_");
        let mut temporaries: FxHashMap<String, GoExpression> = FxHashMap::default();
        let mut sums: Vec<(String, GoBinaryOperator, GoExpression, Option<GoExpression>)> = vec![];
        let statements = body.iter().filter(|statement| !matches!(statement, GoStatement::Line(_)));
        for statement in statements {
            let known = |name: &str| temporaries.get(name).cloned();
            match statement {
                GoStatement::Define { names, values } => {
                    let ([name], [value]) = (names.as_slice(), values.as_slice()) else {
                        return None;
                    };
                    let value = substitute(value, &known);
                    temporaries.insert(name.clone(), value);
                }
                GoStatement::If { condition, then, otherwise } if otherwise.is_empty() => {
                    let condition = substitute(condition, &known);
                    let mut inner = temporaries.clone();
                    for statement in
                        then.iter().filter(|statement| !matches!(statement, GoStatement::Line(_)))
                    {
                        let known = |name: &str| inner.get(name).cloned();
                        if let GoStatement::Define { names, values } = statement {
                            let ([name], [value]) = (names.as_slice(), values.as_slice()) else {
                                return None;
                            };
                            let value = substitute(value, &known);
                            inner.insert(name.clone(), value);
                            continue;
                        }
                        let (local, operator, amount) = added(statement)?;
                        let amount = substitute(&amount, &known);
                        sums.push((local, operator, amount, Some(condition.clone())));
                    }
                }
                statement => {
                    let (local, operator, amount) = added(statement)?;
                    let amount = substitute(&amount, &known);
                    sums.push((local, operator, amount, None));
                }
            }
        }
        if sums.is_empty() {
            return None;
        }
        let summed: FxHashSet<&str> = sums.iter().map(|(local, ..)| local.as_str()).collect();
        if summed.len() != sums.len() || summed.contains(counter) {
            return None;
        }
        let mut planned = vec![];
        for (local, operator, amount, condition) in &sums {
            if !self.is_int(&Place::Local(local.clone())) {
                return None;
            }
            let amount = Affine::of(amount, counter, &summed)?;
            let selection = match condition {
                None => Selection::All,
                Some(condition) => parity_test(condition, counter, &summed)?,
            };
            planned.push((local.clone(), *operator, amount, selection));
        }
        let steps = fresh("steps", &mut self.names);
        let mut out = vec![
            define(&steps, count.clone()),
            GoStatement::If {
                condition: binary(GoBinaryOperator::LessThan, identifier(&steps), integer(0)),
                then: vec![assign(&Place::Local(steps.clone()), integer(0))],
                otherwise: vec![],
            },
        ];
        for (local, operator, amount, selection) in planned {
            out.extend(self.sum_of(&local, operator, amount, selection, &steps));
        }
        Some(out)
    }

    /// Adds to `local` the sum of `amount` over the selected steps `i` of `0 .. steps`.
    fn sum_of(
        &mut self,
        local: &str,
        operator: GoBinaryOperator,
        amount: Affine,
        selection: Selection,
        steps: &str,
    ) -> Vec<GoStatement> {
        let mut out = vec![];
        let (first, stride, taken) = match selection {
            Selection::All => (integer(0), integer(1), identifier(steps)),
            Selection::Parity { tested, odd } => {
                let first = fresh("first", &mut self.names);
                let stride = fresh("stride", &mut self.names);
                let taken = fresh("taken", &mut self.names);
                // `tested(i) = c + s*i` has the wanted parity at no step, every step, or every
                // other step from the first that has it.
                let wanted = integer(odd as i64);
                let parity =
                    |value: GoExpression| binary(GoBinaryOperator::BitwiseAnd, value, integer(1));
                out.push(define(&first, integer(0)));
                out.push(define(&stride, integer(1)));
                out.push(define(&taken, integer(0)));
                let constant_parity = vec![GoStatement::If {
                    condition: binary(
                        GoBinaryOperator::Equal,
                        parity(tested.constant.clone()),
                        wanted.clone(),
                    ),
                    then: vec![assign(&Place::Local(taken.clone()), identifier(steps))],
                    otherwise: vec![],
                }];
                let alternating = vec![
                    assign(
                        &Place::Local(first.clone()),
                        parity(binary(GoBinaryOperator::BitwiseXor, tested.constant, wanted)),
                    ),
                    assign(&Place::Local(stride.clone()), integer(2)),
                    assign(
                        &Place::Local(taken.clone()),
                        binary(
                            GoBinaryOperator::ShiftRight,
                            plus(minus(identifier(steps), identifier(&first)), 1),
                            integer(1),
                        ),
                    ),
                ];
                out.push(GoStatement::If {
                    condition: binary(GoBinaryOperator::Equal, parity(tested.slope), integer(0)),
                    then: constant_parity,
                    otherwise: alternating,
                });
                (identifier(&first), identifier(&stride), identifier(&taken))
            }
        };
        // The steps taken are `first + stride*j` for `j < taken`, where the amount is
        // `(c + s*first) + (s*stride)*j`.
        let at_first = sum(amount.constant, product(amount.slope.clone(), first));
        let mut total = product(at_first, taken.clone());
        if !is_zero(&amount.slope) {
            let triangle = fresh("triangle", &mut self.names);
            out.extend(triangle_number(&triangle, &taken));
            let rising = product(product(amount.slope, stride), identifier(&triangle));
            total = sum(total, rising);
        }
        out.push(assign(
            &Place::Local(local.to_string()),
            binary(operator, identifier(local), total),
        ));
        out
    }
}

/// Defines `triangle` as `taken*(taken-1)/2`, halving whichever factor is even so that it is
/// exact before Go's multiplication wraps.
fn triangle_number(triangle: &str, taken: &GoExpression) -> Vec<GoStatement> {
    let half = |value: GoExpression| binary(GoBinaryOperator::ShiftRight, value, integer(1));
    let even = binary(
        GoBinaryOperator::Equal,
        binary(GoBinaryOperator::BitwiseAnd, taken.clone(), integer(1)),
        integer(0),
    );
    let place = Place::Local(triangle.to_string());
    vec![
        GoStatement::Variable { name: triangle.to_string(), type_: GoType::Int, value: None },
        GoStatement::If {
            condition: even,
            then: vec![assign(&place, product(half(taken.clone()), plus(taken.clone(), -1)))],
            otherwise: vec![assign(&place, product(taken.clone(), half(plus(taken.clone(), -1))))],
        },
    ]
}

/// `local = local + amount`, with the amount spread over a sum or difference that adds `local`
/// once: `local + a + b`, `a + local - b`.
fn added(statement: &GoStatement) -> Option<(String, GoBinaryOperator, GoExpression)> {
    let GoStatement::Assign { targets, values } = statement else { return None };
    let ([GoExpression::Identifier(local)], [value]) = (targets.as_slice(), values.as_slice())
    else {
        return None;
    };
    let amount = amount_added(value, local)?;
    Some((local.clone(), GoBinaryOperator::Add, amount))
}

/// The amount `a` that makes the expression `local + a`, where it adds `local` once.
fn amount_added(expression: &GoExpression, local: &str) -> Option<GoExpression> {
    if is_identifier(expression, local) {
        return Some(integer(0));
    }
    let GoExpression::Binary { operator, left, right } = strip(expression) else { return None };
    match operator {
        GoBinaryOperator::Add => match amount_added(left, local) {
            Some(amount) => Some(sum(amount, (**right).clone())),
            None => Some(sum(amount_added(right, local)?, (**left).clone())),
        },
        GoBinaryOperator::Subtract => {
            Some(difference(amount_added(left, local)?, (**right).clone()))
        }
        _ => None,
    }
}

/// `x&1 == 0`, `x&1 == 1`, `x&1 != 0` or `x&1 != 1` of an affine `x`.
fn parity_test(
    condition: &GoExpression,
    counter: &str,
    changed: &FxHashSet<&str>,
) -> Option<Selection> {
    let GoExpression::Binary { operator, left, right } = strip(condition) else { return None };
    let (masked, bit) = match (strip(left), strip(right)) {
        (masked, GoExpression::Integer(bit @ (0 | 1))) => (masked, *bit),
        (GoExpression::Integer(bit @ (0 | 1)), masked) => (masked, *bit),
        _ => return None,
    };
    let GoExpression::Binary { operator: GoBinaryOperator::BitwiseAnd, left: tested, right: one } =
        masked
    else {
        return None;
    };
    if !matches!(strip(one), GoExpression::Integer(1)) {
        return None;
    }
    let odd = match operator {
        GoBinaryOperator::Equal => bit == 1,
        GoBinaryOperator::NotEqual => bit == 0,
        _ => return None,
    };
    Some(Selection::Parity { tested: Affine::of(tested, counter, changed)?, odd })
}

fn is_zero(expression: &GoExpression) -> bool {
    matches!(strip(expression), GoExpression::Integer(0))
}

/// `left + right`, leaving out zeros and folding constants.
fn sum(left: GoExpression, right: GoExpression) -> GoExpression {
    match (left, right) {
        (left, GoExpression::Integer(constant)) => plus(left, constant),
        (GoExpression::Integer(constant), right) => plus(right, constant),
        (left, right) => binary(GoBinaryOperator::Add, left, right),
    }
}

/// `left - right`, leaving out zeros and folding constants.
fn difference(left: GoExpression, right: GoExpression) -> GoExpression {
    match (left, right) {
        (left, GoExpression::Integer(0)) => left,
        (GoExpression::Integer(0), right) => {
            GoExpression::Unary { operator: GoUnaryOperator::Negate, operand: Box::new(right) }
        }
        (left, right) => minus(left, right),
    }
}

/// `left * right`, leaving out ones and zeros and folding constants.
fn product(left: GoExpression, right: GoExpression) -> GoExpression {
    match (left, right) {
        (GoExpression::Integer(0), _) | (_, GoExpression::Integer(0)) => integer(0),
        (GoExpression::Integer(1), other) | (other, GoExpression::Integer(1)) => other,
        (GoExpression::Integer(left), GoExpression::Integer(right))
            if left.checked_mul(right).is_some() =>
        {
            integer(left * right)
        }
        (left, right) => binary(GoBinaryOperator::Multiply, left, right),
    }
}
