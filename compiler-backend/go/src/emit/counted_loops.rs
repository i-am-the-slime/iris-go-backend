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
//!   returns, and otherwise only assigns locals: the counter one more or one less, Ints the same
//!   amount more or less (an accumulator), and other locals a value of the counter or of
//!   nothing the loop changes (the last write wins).
//! - **Shape out**: the number of iterations, from the counter and its bound; each accumulator
//!   plus its amount times that number; each last write as the last iteration makes it; then
//!   the block that left the loop.
//! - **Why not earlier**: the references of an `Effect` or `ST` loop are locals only once
//!   promote-references and keep-parameter-cells have kept them there.
//! - **Relies on**: tail-loops and the emitter writing self tail calls as `for {}`; Int being Go's
//!   `int`, whose `+` and `*` wrap at the same width, so that `total + step*iterations` is
//!   what adding `step` that many times comes to even when it wraps; and a counter stepping by
//!   one towards a bound that it equals after `counter - bound` steps, also modulo that width.
//! - **Leaves for**: drop-unreferenced-definitions, for a counter nothing reads afterwards.
//! - **Pays on**: <altbak Polymorphism, 99.9%>, <altbak EffectRefModify10000, 99.9%>,
//!   <altbak STRefWrite10000, 99.9%>.
//! - **Fires on**: 1805906001_counted_loops_add_once_per_iteration.
//!
//! The amounts and bounds are read once instead of at every iteration, so they must be pure and
//! unable to fail: locals, constants, fields and arithmetic that cannot panic. A loop the bound
//! keeps from ending, such as one that counts down to a bound above it, comes to the value it
//! would have if Int wrapped, where Go would spin through the whole range of `int`.

use rustc_hash::{FxHashMap, FxHashSet};

use super::headers::fresh;
use crate::go_traversal::{self, Walk};
use crate::syntax::{
    GoBinaryOperator, GoDeclaration, GoExpression, GoStatement, GoType, GoUnaryOperator,
};

pub(super) fn close_counted_loops(declarations: &mut [GoDeclaration]) {
    for declaration in declarations {
        if !matches!(declaration, GoDeclaration::Function { .. }) {
            continue;
        }
        let ints = int_locals(declaration);
        let names = declaration.all_names();
        go_traversal::declaration(&mut Closing { ints, names }, declaration);
    }
}

struct Closing {
    /// The locals that are Go `int`s wherever their name is bound.
    ints: FxHashSet<String>,
    names: FxHashSet<String>,
}

impl Walk for Closing {
    fn block(&mut self, body: &mut Vec<GoStatement>) {
        let mut index = 0;
        while index < body.len() {
            go_traversal::statement(self, &mut body[index]);
            let closed = match &body[index] {
                GoStatement::Loop(looped) => self.closed(looped, None),
                GoStatement::LabeledLoop { label, body } => self.closed(body, Some(label)),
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

impl Closing {
    /// The statements that do what the loop does, if it is a counted loop.
    fn closed(&mut self, looped: &[GoStatement], label: Option<&str>) -> Option<Vec<GoStatement>> {
        let (test, exit, steps) = split(looped)?;
        let exit = leaving(exit, label, &test)?;
        let updates = updates(&steps)?;
        let changed: FxHashSet<&str> = updates.keys().map(String::as_str).collect();
        let (counter, relation, bound) = test.counter_and_bound(&changed)?;
        if !self.ints.contains(counter) || !is_invariant(&bound, &changed) {
            return None;
        }
        let step = counter_step(counter, updates.get(counter)?)?;
        let count = Count::of(relation, step, bound)?;
        let mut accumulated = vec![];
        let mut last_writes = vec![];
        for (local, update) in &updates {
            if local == counter {
                continue;
            }
            if let Some(accumulation) = self.accumulation(local, update, &changed) {
                accumulated.push((local.clone(), accumulation));
            } else if is_last_write(local, update, counter, &changed) {
                let last_counter = count.last_counter(step);
                let known = |name: &str| (name == counter).then(|| last_counter.clone());
                let last = substitute(update, &known);
                last_writes.push((local.clone(), last));
            } else {
                return None;
            }
        }
        accumulated.sort_by(|left, right| left.0.cmp(&right.0));
        last_writes.sort_by(|left, right| left.0.cmp(&right.0));
        let iterations = fresh("iterations", &mut self.names);
        let mut statements = count.counting(&iterations, counter);
        let ran = binary(GoBinaryOperator::NotEqual, identifier(&iterations), integer(0));
        let mut when_ran = vec![assign(counter, count.final_counter())];
        when_ran.extend(last_writes.into_iter().map(|(local, value)| assign(&local, value)));
        statements.push(GoStatement::If { condition: ran, then: when_ran, otherwise: vec![] });
        for (local, Accumulation { operator, amount }) in accumulated {
            let total = times(amount, identifier(&iterations));
            statements.push(assign(&local, binary(operator, identifier(&local), total)));
        }
        statements.extend(exit.iter().cloned());
        Some(statements)
    }

    /// `local + amount`, `amount + local` or `local - amount`, for an Int local and an amount
    /// the loop does not change.
    fn accumulation(
        &self,
        local: &str,
        update: &GoExpression,
        changed: &FxHashSet<&str>,
    ) -> Option<Accumulation> {
        if !self.ints.contains(local) {
            return None;
        }
        let GoExpression::Binary { operator, left, right } = strip(update) else { return None };
        let amount = match operator {
            GoBinaryOperator::Add if is_identifier(left, local) => right,
            GoBinaryOperator::Add if is_identifier(right, local) => left,
            GoBinaryOperator::Subtract if is_identifier(left, local) => right,
            _ => return None,
        };
        is_invariant(amount, changed)
            .then(|| Accumulation { operator: *operator, amount: (**amount).clone() })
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
                        then: vec![assign(iterations, count)],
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

/// What each local an iteration assigns holds at its end, in terms of the values at its start.
fn updates(steps: &[&GoStatement]) -> Option<FxHashMap<String, GoExpression>> {
    let mut updates: FxHashMap<String, GoExpression> = FxHashMap::default();
    let mut temporaries: FxHashMap<String, GoExpression> = FxHashMap::default();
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
        let known = |name: &str| updates.get(name).or_else(|| temporaries.get(name)).cloned();
        let mut assigned = vec![];
        for (target, value) in targets.iter().zip(values) {
            let GoExpression::Identifier(target) = target else { return None };
            assigned.push((target.clone(), substitute(value, &known)));
        }
        for (target, value) in assigned {
            let (into, other) = match defining {
                true => (&mut temporaries, &updates),
                false => (&mut updates, &temporaries),
            };
            if other.contains_key(&target) {
                return None;
            }
            into.insert(target, value);
        }
    }
    updates.retain(|local, update| !is_identifier(update, local));
    Some(updates)
}

/// The counter's step: `counter - 1`, `counter + 1` or `1 + counter`.
fn counter_step(counter: &str, update: &GoExpression) -> Option<i64> {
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
fn is_last_write(
    local: &str,
    update: &GoExpression,
    counter: &str,
    changed: &FxHashSet<&str>,
) -> bool {
    let others: FxHashSet<&str> = changed.iter().copied().filter(|&name| name != counter).collect();
    others.contains(local) && is_invariant(update, &others)
}

/// Whether the expression reads none of the `changed` locals and evaluates without effects or
/// failure, so that reading it once stands for reading it at every iteration.
fn is_invariant(expression: &GoExpression, changed: &FxHashSet<&str>) -> bool {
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

/// The names bound only ever to a Go `int` in the declaration.
fn int_locals(declaration: &GoDeclaration) -> FxHashSet<String> {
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
                Binding::Valued(value) => type_of(value, &types),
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
    types.into_iter().filter(|(_, type_)| *type_ == GoType::Int).map(|(name, _)| name).collect()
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
fn type_of(value: &GoExpression, types: &FxHashMap<String, GoType>) -> Option<GoType> {
    match value {
        GoExpression::Integer(_) => Some(GoType::Int),
        GoExpression::Identifier(name) => types.get(name).cloned(),
        GoExpression::Attributed { value, .. } => type_of(value, types),
        GoExpression::Conversion { type_, .. } => Some(type_.clone()),
        GoExpression::Unary { operator: GoUnaryOperator::Negate, operand } => {
            type_of(operand, types)
        }
        GoExpression::Binary { operator, left, right } if is_arithmetic(*operator) => {
            let typed = |side: &GoExpression| match side {
                GoExpression::Integer(_) => None,
                side => type_of(side, types),
            };
            typed(left).or_else(|| typed(right)).or_else(|| {
                matches!((&**left, &**right), (GoExpression::Integer(_), GoExpression::Integer(_)))
                    .then_some(GoType::Int)
            })
        }
        GoExpression::Field { value, name } => match type_of(value, types)? {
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
fn substitute(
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

fn strip(expression: &GoExpression) -> &GoExpression {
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

fn assign(name: &str, value: GoExpression) -> GoStatement {
    GoStatement::Assign { targets: vec![identifier(name)], values: vec![value] }
}
