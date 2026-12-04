//! A loop that counts an Int up to a bound and appends one element at every step makes room for
//! all of them once and writes them eight a round before it starts:
//!
//! ```go
//! for {
//!     if state > last { ...; return }
//!     xs = append(xs, state*2)
//!     state += 1
//! }
//! ```
//!
//! is preceded by
//!
//! ```go
//! remaining := last - state
//! if state <= last && 0 <= remaining && remaining < 1<<31 {
//!     start := len(xs)
//!     xs = slices.Grow(xs, remaining+1)[:start+remaining+1]
//!     filled := xs[start:]
//!     for round := range len(filled) >> 3 {
//!         base := round << 3
//!         chunk := filled[base : base+8]
//!         chunk[0] = state * 2
//!         …
//!         chunk[7] = (state + 7) * 2
//!         state += 8
//!     }
//!     for index := len(filled) >> 3 << 3; index < len(filled); index++ {
//!         filled[index] = state * 2
//!         state += 1
//!     }
//! }
//! ```
//!
//! after which the loop finds its counter past the bound and leaves as it did. A loop that counts
//! for itself, `for i := first; i < end; i++` or `for i := range count`, is filled the same way
//! from a counter `at` that starts at `first`, in its place, and runs as it was only where the
//! fill does not. A `push` loop of `ST` or `Effect`, through `ST.for` or over a range,
//! reads like one of these once its array is a local slice.
//!
//! This follows gopurs's emitFastSTPush (see iris-go's THIRD_PARTY_NOTICES), which makes room
//! for a counted push loop's elements once and writes them in a plain loop.
//!
//! - **Shape in**: a `for {}` whose body tests an `int` counter against a bound first, leaving
//!   the loop on a block that ends in a `return` or a `break` once the counter is above it (or
//!   at it), and otherwise only defines locals, appends one element to a slice and steps the
//!   counter up by one, in that order; or a counted loop over Ints whose body only defines locals
//!   and then appends one element to a slice.
//! - **Shape out**: the room and the writes of every element the loop would append, when there
//!   are fewer than 2³¹ of them, followed by the loop as it was, or, for a counted loop, with the
//!   loop as it was for the case where there are more.
//! - **Why not earlier**: an `ST` or `Effect` loop's array is a local slice only once
//!   promote-references has kept it there.
//! - **Relies on**: the bound, the defined values and the element being pure and unable to fail,
//!   so that working out the elements before the loop, eight at a time, is what the loop would
//!   do; and Int being Go's `int`, so that the counter plus a lane's number is the counter that
//!   many steps on, wrapping the same way.
//! - **Leaves for**: write-appends-by-index, for the loop's own append.
//! - **Pays on**: <altbak ArraySTPush10000, 74%>.
//! - **Fires on**:
//!   1805920202_a_loop_that_pushes_once_per_step_up_to_a_bound_makes_room_once_and_writes_eight_a_round,
//!   1805920203_a_counted_loop_that_pushes_at_every_step_makes_room_once_and_writes_eight_a_round.

use rayon::prelude::*;
use rustc_hash::{FxHashMap, FxHashSet};

use super::build::{binary, call, length};
use super::headers::fresh;
use super::loop_locals::{counter_step, is_invariant, local_types, strip, substitute};
use super::scalars::Structs;
use crate::go_traversal::{self, Walk};
use crate::syntax::{
    GoBinaryOperator, GoBuiltin, GoDeclaration, GoExpression, GoPackage, GoStatement, GoType,
};

const LANES: i64 = 8;

/// The most elements made room for at once: more than any slice a loop of Int steps fills.
const MOST_ELEMENTS: i64 = 1 << 31;

/// The fewest elements a loop between constants appends for it to be filled: fewer fit the room
/// a slice gets at its first append.
const FEWEST_ELEMENTS: i64 = 16;

/// Whether any loop was filled ahead, which needs `slices` imported.
pub(super) fn fill_counted_appends(declarations: &mut [GoDeclaration], structs: &Structs) -> bool {
    let filled = declarations.par_iter_mut().map(|declaration| {
        if !matches!(declaration, GoDeclaration::Function { .. }) {
            return false;
        }
        let types = local_types(declaration, structs);
        let names = declaration.all_names();
        let mut filling = Filling { types, names, filled: false };
        go_traversal::declaration(&mut filling, declaration);
        filling.filled
    });
    filled.reduce(|| false, |one, other| one || other)
}

struct Filling {
    types: FxHashMap<String, GoType>,
    names: FxHashSet<String>,
    filled: bool,
}

impl Walk for Filling {
    /// Inner blocks first, so that the loop a fill falls back to is not filled again.
    fn block(&mut self, block: &mut Vec<GoStatement>) {
        block.iter_mut().for_each(|statement| self.statement(statement));
        let mut position = 0;
        while position < block.len() {
            let Some(append) = CountedAppend::of(&block[position], &self.types) else {
                position += 1;
                continue;
            };
            let (ahead, kept) = append.filled_ahead(&block[position], &mut self.names);
            let count = ahead.len();
            match kept {
                true => drop(block.splice(position..position, ahead)),
                false => drop(block.splice(position..=position, ahead)),
            }
            position += count + usize::from(kept);
            self.filled = true;
        }
    }
}

/// A loop that appends `element` to `slice` once per step of the Int `counter`.
struct CountedAppend {
    /// The name the lets and the element read the counter by, if any.
    counter: Option<String>,
    steps: Steps,
    slice: String,
    lets: Vec<(String, GoExpression)>,
    element: GoExpression,
}

/// How the loop counts its steps.
enum Steps {
    /// `for { if counter > bound { …leave } …; counter += 1 }`, or `>=` when not `inclusive`:
    /// the loop steps its own counter, which it leaves past the bound.
    Endless { inclusive: bool, bound: GoExpression },
    /// `for counter := first; counter < end; counter++`, or `for counter := range end` from zero.
    Counted { first: GoExpression, end: GoExpression },
}

impl Steps {
    /// How many steps a counted loop between constants takes.
    fn known_count(&self) -> Option<i64> {
        match self {
            Steps::Counted {
                first: GoExpression::Integer(first),
                end: GoExpression::Integer(end),
            } => Some(end.saturating_sub(*first).max(0)),
            _ => None,
        }
    }
}

impl CountedAppend {
    fn of(statement: &GoStatement, types: &FxHashMap<String, GoType>) -> Option<CountedAppend> {
        let is_int = |name: &str| types.get(name) == Some(&GoType::Int);
        let (counter, steps, body) = match statement {
            GoStatement::Loop(looped) => {
                let mut statements =
                    looped.iter().filter(|statement| !matches!(statement, GoStatement::Line(_)));
                let GoStatement::If { condition, then, otherwise } = statements.next()? else {
                    return None;
                };
                if !otherwise.is_empty() || !leaves(then) {
                    return None;
                }
                let mut rest: Vec<&GoStatement> = statements.collect();
                let counter = stepped_up(rest.pop()?)?;
                let (inclusive, bound) = leaves_above(condition, counter)?;
                let steps = Steps::Endless { inclusive, bound: bound.clone() };
                (Some(counter), steps, rest)
            }
            GoStatement::Counting { variable, start, end, body } => {
                let steps = Steps::Counted { first: start.clone(), end: end.clone() };
                (Some(variable.as_str()), steps, without_lines(body))
            }
            GoStatement::Range { index, element, iterable, body } if element == "_" => {
                let counts = match iterable {
                    GoExpression::Integer(_) => true,
                    GoExpression::Identifier(count) => is_int(count),
                    _ => false,
                };
                if !counts {
                    return None;
                }
                let steps =
                    Steps::Counted { first: GoExpression::Integer(0), end: iterable.clone() };
                (index.as_deref(), steps, without_lines(body))
            }
            _ => return None,
        };
        let (append, defines) = body.split_last()?;
        let (slice, element) = appended(append)?;
        if counter == Some(slice) || counter.is_some_and(|counter| !is_int(counter)) {
            return None;
        }
        let lets = defines.iter().map(|define| defined(define)).collect::<Option<Vec<_>>>()?;
        let changed: FxHashSet<&str> = [Some(slice), counter].into_iter().flatten().collect();
        let counted = match &steps {
            Steps::Endless { bound, .. } => is_invariant(bound, &changed),
            Steps::Counted { first, end } => {
                let worth_filling = steps
                    .known_count()
                    .is_none_or(|count| (FEWEST_ELEMENTS..=MOST_ELEMENTS).contains(&count));
                worth_filling && is_invariant(first, &changed) && is_invariant(end, &changed)
            }
        };
        let pure = |value: &GoExpression| is_invariant(value, &FxHashSet::from_iter([slice]));
        let defined_names_kept_apart =
            lets.iter().all(|&(name, _)| name != slice && Some(name) != counter);
        let all_pure = lets.iter().all(|(_, value)| pure(value)) && pure(element);
        (counted && defined_names_kept_apart && all_pure).then(|| CountedAppend {
            counter: counter.map(str::to_string),
            steps,
            slice: slice.to_string(),
            lets: lets.into_iter().map(|(name, value)| (name.to_string(), value.clone())).collect(),
            element: element.clone(),
        })
    }

    /// The statements that fill the slice before the loop, and whether the loop is kept after
    /// them: an endless loop then finds its counter past the bound, while a counted loop runs
    /// only where the fill does not, in place of it.
    fn filled_ahead(
        &self,
        looped: &GoStatement,
        names: &mut FxHashSet<String>,
    ) -> (Vec<GoStatement>, bool) {
        let named = |name: &str| GoExpression::Identifier(name.to_string());
        let remaining = fresh("remaining", names);
        let below_most = binary(
            GoBinaryOperator::LessThan,
            named(&remaining),
            GoExpression::Integer(MOST_ELEMENTS),
        );
        let not_negative =
            binary(GoBinaryOperator::LessThanOrEqual, GoExpression::Integer(0), named(&remaining));
        let less = |inclusive: bool| match inclusive {
            true => GoBinaryOperator::LessThanOrEqual,
            false => GoBinaryOperator::LessThan,
        };
        let one_less = |value: GoExpression| {
            binary(GoBinaryOperator::Subtract, value, GoExpression::Integer(1))
        };
        let (distance, tests, walker, kept) = match &self.steps {
            Steps::Endless { inclusive, bound } => {
                let counter = self.counter.clone().expect("an endless loop's counter");
                let distance = binary(GoBinaryOperator::Subtract, bound.clone(), named(&counter));
                let distance = if *inclusive { distance } else { one_less(distance) };
                let runs = binary(less(*inclusive), named(&counter), bound.clone());
                (distance, vec![runs, not_negative, below_most], (counter, None), true)
            }
            Steps::Counted { first, end } => {
                let runs = binary(GoBinaryOperator::LessThan, first.clone(), end.clone());
                let (distance, tests) = match first {
                    GoExpression::Integer(0) => (one_less(end.clone()), vec![runs, below_most]),
                    first => (
                        one_less(binary(GoBinaryOperator::Subtract, end.clone(), first.clone())),
                        vec![runs, not_negative, below_most],
                    ),
                };
                let walker = fresh("at", names);
                (distance, tests, (walker, Some(first.clone())), false)
            }
        };
        if let Some(count) = self.steps.known_count() {
            let mut ahead = vec![define(&remaining, GoExpression::Integer(count - 1))];
            ahead.extend(self.filled(&remaining, walker, names));
            return (ahead, kept);
        }
        let condition = tests
            .into_iter()
            .reduce(|left, right| binary(GoBinaryOperator::LogicalAnd, left, right))
            .expect("tests");
        let then = self.filled(&remaining, walker, names);
        let otherwise = if kept { vec![] } else { vec![looped.clone()] };
        let ahead =
            vec![define(&remaining, distance), GoStatement::If { condition, then, otherwise }];
        (ahead, kept)
    }

    /// The room for `remaining + 1` elements and the writes of them, eight a round, the counter
    /// read as `walker`, which starts at the given value or is the loop's own counter.
    fn filled(
        &self,
        remaining: &str,
        (walker, first): (String, Option<GoExpression>),
        names: &mut FxHashSet<String>,
    ) -> Vec<GoStatement> {
        let named = |name: &str| GoExpression::Identifier(name.to_string());
        let start = fresh("start", names);
        let filled = fresh("filled", names);
        let round = fresh("round", names);
        let base = fresh("base", names);
        let chunk = fresh("chunk", names);
        let index = fresh("index", names);
        let count = binary(GoBinaryOperator::Add, named(remaining), GoExpression::Integer(1));
        let grown = call(
            GoExpression::qualified(GoPackage::Slices, "Grow"),
            vec![named(&self.slice), count.clone()],
        );
        let lengthened = GoExpression::Slice {
            value: Box::new(grown),
            low: None,
            high: Some(Box::new(binary(GoBinaryOperator::Add, named(&start), count))),
        };
        let from_start = GoExpression::Slice {
            value: Box::new(named(&self.slice)),
            low: Some(Box::new(named(&start))),
            high: None,
        };
        let mut round_body = vec![
            define(&base, shifted(GoBinaryOperator::ShiftLeft, named(&round))),
            define(
                &chunk,
                GoExpression::Slice {
                    value: Box::new(named(&filled)),
                    low: Some(Box::new(named(&base))),
                    high: Some(Box::new(binary(
                        GoBinaryOperator::Add,
                        named(&base),
                        GoExpression::Integer(LANES),
                    ))),
                },
            ),
        ];
        for lane in 0..LANES {
            let at = GoExpression::Index {
                value: Box::new(named(&chunk)),
                index: Box::new(GoExpression::Integer(lane)),
            };
            round_body.extend(self.written(at, &walker, lane, names));
        }
        round_body.push(stepped(&walker, LANES));
        let rounds = shifted(GoBinaryOperator::ShiftRight, length(named(&filled)));
        let mut tail = self.written(
            GoExpression::Index { value: Box::new(named(&filled)), index: Box::new(named(&index)) },
            &walker,
            0,
            names,
        );
        tail.push(stepped(&walker, 1));
        let mut statements = vec![];
        if let Some(first) = first {
            statements.push(define(&walker, first));
        }
        statements.extend([
            define(&start, length(named(&self.slice))),
            GoStatement::Assign { targets: vec![named(&self.slice)], values: vec![lengthened] },
            define(&filled, from_start),
            GoStatement::Range {
                index: Some(round),
                element: "_".into(),
                iterable: rounds.clone(),
                body: round_body,
            },
            GoStatement::Counting {
                variable: index,
                start: shifted(GoBinaryOperator::ShiftLeft, rounds),
                end: length(named(&filled)),
                body: tail,
            },
        ]);
        statements
    }

    /// The lets and the write into `at` of the element `lane` steps on from `walker`, with the
    /// lets renamed apart.
    fn written(
        &self,
        at: GoExpression,
        walker: &str,
        lane: i64,
        names: &mut FxHashSet<String>,
    ) -> Vec<GoStatement> {
        let walked = match lane {
            0 => GoExpression::Identifier(walker.to_string()),
            lane => binary(
                GoBinaryOperator::Add,
                GoExpression::Identifier(walker.to_string()),
                GoExpression::Integer(lane),
            ),
        };
        let mut renamed: FxHashMap<String, GoExpression> =
            self.counter.iter().map(|counter| (counter.clone(), walked.clone())).collect();
        let mut statements = vec![];
        for (name, value) in &self.lets {
            let value = substitute(value, &|local| renamed.get(local).cloned());
            let fresh_name = fresh(name, names);
            renamed.insert(name.clone(), GoExpression::Identifier(fresh_name.clone()));
            statements.push(define(&fresh_name, value));
        }
        let element = substitute(&self.element, &|local| renamed.get(local).cloned());
        statements.push(GoStatement::Assign { targets: vec![at], values: vec![element] });
        statements
    }
}

fn stepped(walker: &str, steps: i64) -> GoStatement {
    let walker = GoExpression::Identifier(walker.to_string());
    GoStatement::Assign {
        targets: vec![walker.clone()],
        values: vec![binary(GoBinaryOperator::Add, walker, GoExpression::Integer(steps))],
    }
}

fn without_lines(body: &[GoStatement]) -> Vec<&GoStatement> {
    body.iter().filter(|statement| !matches!(statement, GoStatement::Line(_))).collect()
}

/// Whether the block ends the loop: it ends in a `return` or a `break`, and jumps nowhere else.
fn leaves(block: &[GoStatement]) -> bool {
    let mut statements =
        block.iter().rev().filter(|statement| !matches!(statement, GoStatement::Line(_)));
    let ends = matches!(statements.next(), Some(GoStatement::Return(_) | GoStatement::Break));
    ends && statements.all(stays)
}

fn stays(statement: &GoStatement) -> bool {
    match statement {
        GoStatement::Continue
        | GoStatement::Break
        | GoStatement::BreakTo(_)
        | GoStatement::Return(_)
        | GoStatement::Loop(_)
        | GoStatement::LabeledLoop { .. }
        | GoStatement::Range { .. }
        | GoStatement::Counting { .. }
        | GoStatement::CountingDown { .. }
        | GoStatement::Switch { .. }
        | GoStatement::IfAssert { .. } => false,
        GoStatement::If { then, otherwise, .. } => then.iter().chain(otherwise).all(stays),
        _ => true,
    }
}

/// Whether the loop leaves above the bound, `counter > bound` or `bound < counter`, or at it,
/// `counter >= bound` or `bound <= counter`, and the bound.
fn leaves_above<'e>(
    condition: &'e GoExpression,
    counter: &str,
) -> Option<(bool, &'e GoExpression)> {
    let GoExpression::Binary { operator, left, right } = strip(condition) else { return None };
    let is_counter = |side: &GoExpression| matches!(strip(side), GoExpression::Identifier(name) if name == counter);
    match (operator, is_counter(left), is_counter(right)) {
        (GoBinaryOperator::GreaterThan, true, false) => Some((true, right)),
        (GoBinaryOperator::GreaterThanOrEqual, true, false) => Some((false, right)),
        (GoBinaryOperator::LessThan, false, true) => Some((true, left)),
        (GoBinaryOperator::LessThanOrEqual, false, true) => Some((false, left)),
        _ => None,
    }
}

/// `xs = append(xs, x)`: the slice and the element.
fn appended(statement: &GoStatement) -> Option<(&str, &GoExpression)> {
    let GoStatement::Assign { targets, values } = statement else { return None };
    let ([GoExpression::Identifier(slice)], [GoExpression::Call { function, arguments }]) =
        (targets.as_slice(), values.as_slice())
    else {
        return None;
    };
    let [GoExpression::Identifier(onto), element] = arguments.as_slice() else { return None };
    let appends = function.is_builtin(GoBuiltin::Append)
        && onto == slice
        && !matches!(element, GoExpression::Spread(_));
    appends.then_some((slice.as_str(), element))
}

/// The counter of `counter = counter + 1`.
fn stepped_up(statement: &GoStatement) -> Option<&str> {
    let GoStatement::Assign { targets, values } = statement else { return None };
    let ([GoExpression::Identifier(counter)], [value]) = (targets.as_slice(), values.as_slice())
    else {
        return None;
    };
    (counter_step(counter, value) == Some(1)).then_some(counter.as_str())
}

fn defined(statement: &GoStatement) -> Option<(&str, &GoExpression)> {
    let GoStatement::Define { names, values } = statement else { return None };
    match (names.as_slice(), values.as_slice()) {
        ([name], [value]) => Some((name.as_str(), value)),
        _ => None,
    }
}

fn define(name: &str, value: GoExpression) -> GoStatement {
    GoStatement::Define { names: vec![name.to_string()], values: vec![value] }
}

fn shifted(operator: GoBinaryOperator, value: GoExpression) -> GoExpression {
    binary(operator, value, GoExpression::Integer(LANES.trailing_zeros().into()))
}
