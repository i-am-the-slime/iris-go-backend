//! A loop that adds up an Int for every element of an array adds eight elements a round into
//! eight sums:
//!
//! ```go
//! sum0, sum1, …, sum7 := 0, 0, …, 0
//! for round := range len(values) >> 3 {
//!     base := round << 3
//!     chunk := values[base : base+8]
//!     sum0 += (1 + (base|0)&1) * chunk[0]
//!     …
//!     sum7 += (1 + (base|7)&1) * chunk[7]
//! }
//! accumulator += sum0 + sum1 + … + sum7
//! for index := len(values) >> 3 << 3; index < len(values); index++ {
//!     accumulator += (1 + index&1) * values[index]
//! }
//! ```
//!
//! The eight sums do not wait on each other, the chunk's length lets Go drop the bounds tests,
//! and an index made of a multiple of eight and a lane's constant number lets Go fold what the
//! step reads of its low bits, such as the `index&1` of an alternating weight. Every element is
//! still read and every step's work done in order; only the additions are grouped differently,
//! which Int's wrapping addition does not see.

use rustc_hash::{FxHashMap, FxHashSet};

use crate::go_traversal::{self, Walk};
use crate::syntax::{
    GoBinaryOperator, GoBuiltin, GoDeclaration, GoExpression, GoPackage, GoStatement, GoType,
};

use super::build::{binary, length};
use super::locals::NUMBERED;

const LANES: i64 = 8;

/// `arrays` are the element and array names of the loops a fused pipeline runs over an array:
/// only those, and loops over a parameter declared a slice, are known to range over a slice
/// rather than a map or a string.
pub(super) fn add_in_lanes(
    declarations: &mut Vec<GoDeclaration>,
    arrays: &FxHashSet<(String, String)>,
) {
    for declaration in declarations {
        let mut names = declaration.all_names();
        let slices = match &*declaration {
            GoDeclaration::Function { parameters, .. } => parameters
                .iter()
                .filter(|(_, type_)| matches!(type_, GoType::Slice(_)))
                .map(|(name, _)| name.clone())
                .collect(),
            _ => FxHashSet::default(),
        };
        let ints = ints_defined_in(declaration);
        let mut blocks = Blocks { names: &mut names, arrays, slices, ints };
        go_traversal::declaration(&mut blocks, declaration);
    }
}

struct Blocks<'n> {
    names: &'n mut FxHashSet<String>,
    arrays: &'n FxHashSet<(String, String)>,
    slices: FxHashSet<String>,
    /// The locals the declaration defines as an Int literal: `int`s, as every name in it is
    /// defined once.
    ints: FxHashSet<String>,
}

impl Blocks<'_> {
    fn ranges_over_a_slice(&self, sum: &Sum) -> bool {
        match &sum.source {
            Source::Array { array, element } => {
                self.slices.contains(array)
                    || self.arrays.contains(&(element.clone(), array.clone()))
            }
            Source::Count(_) => true,
        }
    }
}

impl Walk for Blocks<'_> {
    fn block(&mut self, body: &mut Vec<GoStatement>) {
        body.iter_mut().for_each(|statement| self.statement(statement));
        let mut position = 0;
        while position < body.len() {
            let summed = Sum::after(&body[..position], &body[position], &self.ints)
                .filter(|sum| self.ranges_over_a_slice(sum));
            match summed {
                Some(sum) => {
                    let laned = sum.in_lanes(self.names);
                    let count = laned.len();
                    body.splice(position..=position, laned);
                    position += count;
                }
                None => position += 1,
            }
        }
    }
}

/// `for index, element := range array { lets…; accumulator += step }`, or a loop over the
/// indices of a range's count, after `accumulator := <Int>`.
struct Sum {
    accumulator: String,
    index: Option<String>,
    source: Source,
    lets: Vec<(String, GoExpression)>,
    step: GoExpression,
}

/// What a summing loop walks: the elements of an array, or the indices below the count that
/// `array.RangeSteps` gives a fused `range`.
enum Source {
    Array { array: String, element: String },
    Count(String),
}

impl Source {
    fn count(&self) -> GoExpression {
        match self {
            Source::Array { array, .. } => length(GoExpression::Identifier(array.clone())),
            Source::Count(count) => GoExpression::Identifier(count.clone()),
        }
    }
}

impl Sum {
    fn after(
        before: &[GoStatement],
        statement: &GoStatement,
        ints: &FxHashSet<String>,
    ) -> Option<Sum> {
        let GoStatement::Range { index, element, iterable, body } = statement else { return None };
        let GoExpression::Identifier(iterated) = iterable else { return None };
        let source = match (element.as_str(), index.as_deref()) {
            (_, Some("_")) => return None,
            ("_", Some(_)) if counts_a_range(before, iterated) => Source::Count(iterated.clone()),
            ("_", _) => return None,
            (element, _) => Source::Array { array: iterated.clone(), element: element.to_string() },
        };
        let mut steps: Vec<&GoStatement> =
            body.iter().filter(|step| !matches!(step, GoStatement::Line(_))).collect();
        let GoStatement::Assign { targets, values } = steps.pop()? else { return None };
        let ([GoExpression::Identifier(accumulator)], [value]) =
            (targets.as_slice(), values.as_slice())
        else {
            return None;
        };
        let step = added_to(value, accumulator)?;
        if !starts_as_int(before, accumulator) && !ints.contains(accumulator) {
            return None;
        }
        let lets: Option<Vec<(String, GoExpression)>> = steps
            .into_iter()
            .map(|step| match step {
                GoStatement::Define { names, values } => {
                    match (names.as_slice(), values.as_slice()) {
                        ([name], [value]) => Some((name.clone(), value.clone())),
                        _ => None,
                    }
                }
                _ => None,
            })
            .collect();
        let sum = Sum {
            accumulator: accumulator.clone(),
            index: index.clone(),
            source,
            lets: lets?,
            step: step.clone(),
        };
        sum.reads_only_its_round().then_some(sum)
    }

    /// Whether the steps read neither the sum nor the array other than through the element, and
    /// build no closures that could.
    fn reads_only_its_round(&self) -> bool {
        let expressions = self.lets.iter().map(|(_, value)| value).chain([&self.step]);
        expressions.into_iter().all(|expression| {
            let reads_array = matches!(&self.source,
                Source::Array { array, .. } if mentions(expression, array));
            !mentions(expression, &self.accumulator) && !reads_array && !builds_closure(expression)
        })
    }

    fn in_lanes(&self, names: &mut FxHashSet<String>) -> Vec<GoStatement> {
        let sums: Vec<String> =
            (0..LANES).map(|_| fresh(&format!("{}Lane", self.accumulator), names)).collect();
        let round = fresh("round", names);
        let base = fresh("base", names);
        let named = |name: &str| GoExpression::Identifier(name.to_string());
        let mut body = vec![GoStatement::Define {
            names: vec![base.clone()],
            values: vec![shifted(GoBinaryOperator::ShiftLeft, named(&round))],
        }];
        let chunk = match &self.source {
            Source::Array { array, .. } => {
                let chunk = fresh("chunk", names);
                let end = binary(GoBinaryOperator::Add, named(&base), GoExpression::Integer(LANES));
                body.push(GoStatement::Define {
                    names: vec![chunk.clone()],
                    values: vec![GoExpression::Slice {
                        value: Box::new(named(array)),
                        low: Some(Box::new(named(&base))),
                        high: Some(Box::new(end)),
                    }],
                });
                Some(chunk)
            }
            Source::Count(_) => None,
        };
        for (lane, sum) in sums.iter().enumerate() {
            let lane = GoExpression::Integer(lane as i64);
            let element = chunk.as_ref().map(|chunk| GoExpression::Index {
                value: Box::new(named(chunk)),
                index: Box::new(lane.clone()),
            });
            let index = binary(GoBinaryOperator::BitwiseOr, named(&base), lane);
            body.extend(self.step_into(sum, element, index, Some(&base), names));
        }
        let rounds = shifted(GoBinaryOperator::ShiftRight, self.source.count());
        let zeros = sums.iter().map(|_| GoExpression::Integer(0)).collect();
        let total = sums
            .iter()
            .map(|sum| named(sum))
            .reduce(|left, right| binary(GoBinaryOperator::Add, left, right))
            .expect("lanes");
        let tail_index = self.index.clone().unwrap_or_else(|| fresh("index", names));
        let tail_element = match &self.source {
            Source::Array { array, .. } => Some(GoExpression::Index {
                value: Box::new(named(array)),
                index: Box::new(named(&tail_index)),
            }),
            Source::Count(_) => None,
        };
        let tail = self.step_into(&self.accumulator, tail_element, named(&tail_index), None, names);
        let whole_rounds = shifted(GoBinaryOperator::ShiftLeft, rounds.clone());
        vec![
            GoStatement::Define { names: sums.clone(), values: zeros },
            GoStatement::Range { index: Some(round), element: "_".into(), iterable: rounds, body },
            added(&self.accumulator, total),
            GoStatement::Counting {
                variable: tail_index,
                start: whole_rounds,
                end: self.source.count(),
                body: tail,
            },
        ]
    }

    /// The lets and the step for one element, adding into `sum`, with the lets renamed apart.
    fn step_into(
        &self,
        sum: &str,
        element: Option<GoExpression>,
        index: GoExpression,
        base: Option<&str>,
        names: &mut FxHashSet<String>,
    ) -> Vec<GoStatement> {
        let lane_of = |value: GoExpression| match base {
            Some(base) => with_lane_bits_folded(value, base),
            None => value,
        };
        let mut replacements: FxHashMap<String, GoExpression> = FxHashMap::default();
        if let (Source::Array { element: name, .. }, Some(element)) = (&self.source, element) {
            replacements.insert(name.clone(), element);
        }
        if let Some(name) = &self.index {
            replacements.insert(name.clone(), index);
        }
        let mut statements = vec![];
        for (name, value) in &self.lets {
            let value = lane_of(replaced(value, &replacements));
            if is_offset(&value) {
                replacements.insert(name.clone(), value);
                continue;
            }
            let base = name.trim_end_matches(|c: char| c == NUMBERED || c.is_ascii_digit());
            let renamed = fresh(base, names);
            replacements.insert(name.clone(), GoExpression::Identifier(renamed.clone()));
            statements.push(GoStatement::Define { names: vec![renamed], values: vec![value] });
        }
        statements.push(added(sum, lane_of(replaced(&self.step, &replacements))));
        statements
    }
}

/// Whether `count` is the count that `array.RangeSteps` gives a fused `range` before the loop:
/// an Int.
fn counts_a_range(before: &[GoStatement], count: &str) -> bool {
    before.iter().any(|statement| {
        let GoStatement::Define { names, values } = statement else { return false };
        match (names.as_slice(), values.as_slice()) {
            ([_, counted], [GoExpression::Call { function, .. }]) => {
                counted == count && function.is_qualified(GoPackage::Array, "RangeSteps")
            }
            ([counted], [GoExpression::Call { function, .. }]) => {
                counted == count
                    && (function.is_builtin(GoBuiltin::Max) || function.is_builtin(GoBuiltin::Len))
            }
            _ => false,
        }
    })
}

/// The step of `accumulator + step` or `step + accumulator`.
fn added_to<'e>(value: &'e GoExpression, accumulator: &str) -> Option<&'e GoExpression> {
    let GoExpression::Binary { operator: GoBinaryOperator::Add, left, right } = value else {
        return None;
    };
    let is_accumulator =
        |side: &GoExpression| matches!(side, GoExpression::Identifier(name) if name == accumulator);
    match (is_accumulator(left), is_accumulator(right)) {
        (true, false) => Some(right),
        (false, true) => Some(left),
        _ => None,
    }
}

/// Whether the statement right before the loop, past line directives, starts the sum as an Int
/// literal: an `int`, whose additions wrap and so may be grouped any way.
fn starts_as_int(before: &[GoStatement], accumulator: &str) -> bool {
    let previous = before.iter().rev().find(|statement| !matches!(statement, GoStatement::Line(_)));
    let Some(GoStatement::Define { names, values }) = previous else { return false };
    matches!((names.as_slice(), values.as_slice()),
        ([name], [GoExpression::Integer(_)]) if name == accumulator)
}

fn added(sum: &str, step: GoExpression) -> GoStatement {
    let named = GoExpression::Identifier(sum.to_string());
    GoStatement::Assign {
        targets: vec![named.clone()],
        values: vec![binary(GoBinaryOperator::Add, named, step)],
    }
}

fn shifted(operator: GoBinaryOperator, value: GoExpression) -> GoExpression {
    binary(operator, value, GoExpression::Integer(LANES.trailing_zeros().into()))
}

fn fresh(base: &str, names: &mut FxHashSet<String>) -> String {
    let mut candidate = format!("{base}{NUMBERED}");
    let mut counter = 2;
    while names.contains(&candidate) {
        candidate = format!("{base}{NUMBERED}{counter}");
        counter += 1;
    }
    names.insert(candidate.clone());
    candidate
}

fn replaced(value: &GoExpression, replacements: &FxHashMap<String, GoExpression>) -> GoExpression {
    let mut value = value.clone();
    Replacing { replacements }.expression(&mut value);
    value
}

struct Replacing<'r> {
    replacements: &'r FxHashMap<String, GoExpression>,
}

impl Walk for Replacing<'_> {
    fn expression(&mut self, value: &mut GoExpression) {
        if let GoExpression::Identifier(name) = value
            && let Some(replacement) = self.replacements.get(name)
        {
            *value = replacement.clone();
            return;
        }
        go_traversal::expression(self, value);
    }
}

fn mentions(value: &GoExpression, name: &str) -> bool {
    let mut found = false;
    let mut statement = GoStatement::Expression(value.clone());
    go_traversal::each_expression_in_statement(&mut statement, |expression| {
        found |= matches!(expression, GoExpression::Identifier(named) if named == name);
    });
    found
}

fn builds_closure(value: &GoExpression) -> bool {
    let mut found = false;
    let mut statement = GoStatement::Expression(value.clone());
    go_traversal::each_expression_in_statement(&mut statement, |expression| {
        found |= matches!(expression, GoExpression::Function { .. });
    });
    found
}

/// `(base|lane) % m` and `(base|lane) & mask` as the constants they are, for a `base` that is a
/// multiple of eight and not negative, a power of two `m` up to eight and a mask below eight.
fn with_lane_bits_folded(mut value: GoExpression, base: &str) -> GoExpression {
    LaneBits { base }.expression(&mut value);
    value
}

struct LaneBits<'b> {
    base: &'b str,
}

impl LaneBits<'_> {
    /// `x + (base|lane)` as `x + lane`, for the low bits a mask below eight reads of it: adding
    /// a multiple of eight leaves them as they are.
    fn without_base(&self, value: &GoExpression) -> Option<GoExpression> {
        let GoExpression::Binary { operator: GoBinaryOperator::Add, left, right } = value else {
            return None;
        };
        let lane_of = |side: &GoExpression| match side {
            GoExpression::Binary { operator: GoBinaryOperator::BitwiseOr, left, right } => {
                match (left.as_ref(), right.as_ref()) {
                    (GoExpression::Identifier(named), GoExpression::Integer(lane))
                        if named == self.base =>
                    {
                        Some(GoExpression::Integer(*lane))
                    }
                    _ => None,
                }
            }
            _ => None,
        };
        if let Some(lane) = lane_of(right) {
            return Some(binary(GoBinaryOperator::Add, (**left).clone(), lane));
        }
        let lane = lane_of(left)?;
        Some(binary(GoBinaryOperator::Add, lane, (**right).clone()))
    }
}

impl Walk for LaneBits<'_> {
    fn expression(&mut self, value: &mut GoExpression) {
        go_traversal::expression(self, value);
        let GoExpression::Binary { operator, left, right } = value else { return };
        if *operator == GoBinaryOperator::BitwiseAnd
            && let GoExpression::Integer(mask) = right.as_ref()
            && (0..LANES).contains(mask)
            && let Some(without) = self.without_base(left)
        {
            **left = without;
            return;
        }
        let (
            GoExpression::Binary { operator: GoBinaryOperator::BitwiseOr, left: of, right: lane },
            GoExpression::Integer(by),
        ) = (left.as_ref(), right.as_ref())
        else {
            return;
        };
        let (GoExpression::Identifier(named), GoExpression::Integer(lane)) =
            (of.as_ref(), lane.as_ref())
        else {
            return;
        };
        if named != self.base {
            return;
        }
        let folded = match operator {
            GoBinaryOperator::Remainder if matches!(by, 1 | 2 | 4 | 8) => lane % by,
            GoBinaryOperator::BitwiseAnd if (0..LANES).contains(by) => lane & by,
            _ => return,
        };
        *value = GoExpression::Integer(folded);
    }
}

/// A sum of locals and constants, such as the position `start + (base|3)` of an element in a
/// whole made of parts: cheap enough to repeat where it is read, where what reads its low bits
/// can then fold them.
fn is_offset(value: &GoExpression) -> bool {
    match value {
        GoExpression::Identifier(_) | GoExpression::Integer(_) => true,
        GoExpression::Binary {
            operator: GoBinaryOperator::Add | GoBinaryOperator::BitwiseOr,
            left,
            right,
        } => is_offset(left) && is_offset(right),
        _ => false,
    }
}

/// The locals a declaration defines as an Int literal, `total := 0`, anywhere in its code.
fn ints_defined_in(declaration: &mut GoDeclaration) -> FxHashSet<String> {
    let mut ints = Ints(FxHashSet::default());
    go_traversal::declaration(&mut ints, declaration);
    ints.0
}

struct Ints(FxHashSet<String>);

impl Walk for Ints {
    fn statement(&mut self, statement: &mut GoStatement) {
        if let GoStatement::Define { names, values } = statement
            && let ([name], [GoExpression::Integer(_)]) = (names.as_slice(), values.as_slice())
        {
            self.0.insert(name.clone());
        }
        go_traversal::statement(self, statement);
    }
}
