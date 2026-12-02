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
//!
//! A loop over the Ints `array.SortedSteps` puts in order, `sorted[first+index*step]` for a step
//! of 1 or -1, reads a round from the eight elements next to each other that hold it, forwards
//! or, when the step is -1, backwards:
//!
//! ```go
//! reversed := step >> 63 & 7
//! for round := range count >> 3 {
//!     base := round << 3
//!     start := first + base*step - reversed
//!     chunk := sorted[start : start+8]
//!     sum0 += (1 + (base|0)&1) * chunk[0^reversed]
//!     …
//! }
//! ```
//!
//! Over a range, an element `first + index*step` is a value that starts at `first` and moves on
//! eight steps a round, which each lane reads plus its own number of steps. A range's step is one
//! or minus one, so the rounds are written once for each, and a lane adds a constant, as gopurs's
//! emitRangeLanes32 does (see iris-go's THIRD_PARTY_NOTICES).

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
            Source::Count(_) | Source::Sorted(_) => true,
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
    /// The step `array.RangeSteps` gives the range a count walks: one or minus one.
    unit_step: Option<String>,
}

/// What a summing loop walks: the elements of an array, or the indices below the count that
/// `array.RangeSteps` gives a fused `range`.
enum Source {
    Array { array: String, element: String },
    Count(String),
    Sorted(Sorted),
}

/// The indices below the count of the Ints `array.SortedSteps` gives, whose first let reads
/// the element at each: `element := array[first+index*step]`, a step of 1 or -1.
struct Sorted {
    array: String,
    first: String,
    step: String,
    count: String,
    element: String,
    read: GoExpression,
}

impl Source {
    fn count(&self) -> GoExpression {
        match self {
            Source::Array { array, .. } => length(GoExpression::Identifier(array.clone())),
            Source::Count(count) => GoExpression::Identifier(count.clone()),
            Source::Sorted(sorted) => GoExpression::Identifier(sorted.count.clone()),
        }
    }

    fn reads_array(&self, expression: &GoExpression) -> bool {
        match self {
            Source::Array { array, .. } | Source::Sorted(Sorted { array, .. }) => {
                mentions(expression, array)
            }
            Source::Count(_) => false,
        }
    }
}

impl Sorted {
    /// The loop's read of `array.SortedSteps`'s elements, taken out of its lets, when the count
    /// is the length of what it sorted.
    fn read_by(
        before: &[GoStatement],
        count: &str,
        index: &str,
        lets: &mut Vec<(String, GoExpression)>,
    ) -> Option<Sorted> {
        let (array, first, step) = before.iter().find_map(|statement| {
            let GoStatement::Define { names, values } = statement else { return None };
            let ([array, first, step], [GoExpression::Call { function, .. }]) =
                (names.as_slice(), values.as_slice())
            else {
                return None;
            };
            function
                .is_qualified(GoPackage::Array, "SortedSteps")
                .then(|| (array.clone(), first.clone(), step.clone()))
        })?;
        let named = |name: &str| Box::new(GoExpression::Identifier(name.to_string()));
        let counts_the_array = before.iter().any(|statement| {
            let GoStatement::Define { names, values } = statement else { return false };
            matches!((names.as_slice(), values.as_slice()),
                ([counted], [length_of]) if counted == count && *length_of == length(*named(&array)))
        });
        let read = GoExpression::Index {
            value: named(&array),
            index: Box::new(binary(
                GoBinaryOperator::Add,
                *named(&first),
                binary(GoBinaryOperator::Multiply, *named(index), *named(&step)),
            )),
        };
        if !counts_the_array || lets.first().map(|(_, value)| value) != Some(&read) {
            return None;
        }
        let (element, _) = lets.remove(0);
        Some(Sorted { array, first, step, count: count.to_string(), element, read })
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
        let mut lets = lets?;
        let source = match (source, index) {
            (Source::Count(count), Some(index)) => {
                match Sorted::read_by(before, &count, index, &mut lets) {
                    Some(sorted) => Source::Sorted(sorted),
                    None => Source::Count(count),
                }
            }
            (source, _) => source,
        };
        let sum = Sum {
            accumulator: accumulator.clone(),
            index: index.clone(),
            source,
            lets,
            step: step.clone(),
            unit_step: range_step(before, iterated),
        };
        sum.reads_only_its_round().then_some(sum)
    }

    /// Whether the steps read neither the sum nor the array other than through the element, and
    /// build no closures that could.
    fn reads_only_its_round(&self) -> bool {
        let expressions = self.lets.iter().map(|(_, value)| value).chain([&self.step]);
        expressions.into_iter().all(|expression| {
            !mentions(expression, &self.accumulator)
                && !self.source.reads_array(expression)
                && !builds_closure(expression)
        })
    }

    fn in_lanes(&self, names: &mut FxHashSet<String>) -> Vec<GoStatement> {
        let sums: Vec<String> =
            (0..LANES).map(|_| fresh(&format!("{}Lane", self.accumulator), names)).collect();
        let named = |name: &str| GoExpression::Identifier(name.to_string());
        let strides = self.strides(names);
        let mut statements: Vec<GoStatement> = vec![];
        let rounds = match self.unit_step_of(&strides) {
            Some(step) => {
                let up: Vec<Stride> = strides.iter().map(|stride| stride.by_unit(1)).collect();
                let down: Vec<Stride> = strides.iter().map(|stride| stride.by_unit(-1)).collect();
                statements.extend(up.iter().flat_map(Stride::starts));
                let ascending =
                    binary(GoBinaryOperator::Equal, named(step), GoExpression::Integer(1));
                let (before_up, up) = self.rounds(&sums, &up, names);
                let (before_down, down) = self.rounds(&sums, &down, names);
                statements.extend(before_up.into_iter().chain(before_down));
                GoStatement::If { condition: ascending, then: vec![up], otherwise: vec![down] }
            }
            None => {
                statements.extend(strides.iter().flat_map(Stride::starts));
                let (before, looped) = self.rounds(&sums, &strides, names);
                statements.extend(before);
                looped
            }
        };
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
            Source::Sorted(sorted) => Some(sorted.read.clone()),
            Source::Count(_) => None,
        };
        let tail = self.step_into(
            &self.accumulator,
            tail_element,
            named(&tail_index),
            None,
            FxHashMap::default(),
            names,
        );
        let whole_rounds = shifted(
            GoBinaryOperator::ShiftLeft,
            shifted(GoBinaryOperator::ShiftRight, self.source.count()),
        );
        statements.extend([
            GoStatement::Define { names: sums.clone(), values: zeros },
            rounds,
            added(&self.accumulator, total),
            GoStatement::Counting {
                variable: tail_index,
                start: whole_rounds,
                end: self.source.count(),
                body: tail,
            },
        ]);
        statements
    }

    /// The step every stride walks by, when it is a range's step, one or minus one: the rounds
    /// are then written once for each, each lane adding its constant offset.
    fn unit_step_of<'s>(&'s self, strides: &[Stride]) -> Option<&'s str> {
        let unit = self.unit_step.as_deref()?;
        let by_unit = |stride: &Stride| matches!(&stride.step, GoExpression::Identifier(step) if step == unit);
        (!strides.is_empty() && strides.iter().all(by_unit)).then_some(unit)
    }

    /// The loop over the whole rounds of eight elements, each lane adding into its own sum, and
    /// what it reads that is defined before it.
    fn rounds(
        &self,
        sums: &[String],
        strides: &[Stride],
        names: &mut FxHashSet<String>,
    ) -> (Vec<GoStatement>, GoStatement) {
        let round = fresh("round", names);
        let base = fresh("base", names);
        let named = |name: &str| GoExpression::Identifier(name.to_string());
        let mut body = vec![GoStatement::Define {
            names: vec![base.clone()],
            values: vec![shifted(GoBinaryOperator::ShiftLeft, named(&round))],
        }];
        let mut before_rounds = vec![];
        // The `reversed` that turns a lane's number into its position in a sorted chunk.
        let mut lane_order = None;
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
            Source::Sorted(sorted) => {
                let reversed = fresh("reversed", names);
                before_rounds.push(GoStatement::Define {
                    names: vec![reversed.clone()],
                    values: vec![binary(
                        GoBinaryOperator::BitwiseAnd,
                        binary(
                            GoBinaryOperator::ShiftRight,
                            named(&sorted.step),
                            GoExpression::Integer(63),
                        ),
                        GoExpression::Integer(LANES - 1),
                    )],
                });
                let start = fresh("start", names);
                let at_base = binary(GoBinaryOperator::Multiply, named(&base), named(&sorted.step));
                body.push(GoStatement::Define {
                    names: vec![start.clone()],
                    values: vec![binary(
                        GoBinaryOperator::Subtract,
                        binary(GoBinaryOperator::Add, named(&sorted.first), at_base),
                        named(&reversed),
                    )],
                });
                let chunk = fresh("chunk", names);
                let end =
                    binary(GoBinaryOperator::Add, named(&start), GoExpression::Integer(LANES));
                body.push(GoStatement::Define {
                    names: vec![chunk.clone()],
                    values: vec![GoExpression::Slice {
                        value: Box::new(named(&sorted.array)),
                        low: Some(Box::new(named(&start))),
                        high: Some(Box::new(end)),
                    }],
                });
                lane_order = Some(reversed);
                Some(chunk)
            }
            Source::Count(_) => None,
        };
        for (lane, sum) in sums.iter().enumerate() {
            let walked = strides.iter().map(|stride| stride.at(lane as i64)).collect();
            let lane = GoExpression::Integer(lane as i64);
            let at = match &lane_order {
                Some(reversed) => {
                    binary(GoBinaryOperator::BitwiseXor, lane.clone(), named(reversed))
                }
                None => lane.clone(),
            };
            let element = chunk.as_ref().map(|chunk| GoExpression::Index {
                value: Box::new(named(chunk)),
                index: Box::new(at),
            });
            let index = binary(GoBinaryOperator::BitwiseOr, named(&base), lane);
            body.extend(self.step_into(sum, element, index, Some(&base), walked, names));
        }
        body.extend(strides.iter().map(Stride::onwards));
        let round = match reads(&body[1..], &base) {
            true => Some(round),
            false => {
                body.remove(0);
                None
            }
        };
        let rounds = shifted(GoBinaryOperator::ShiftRight, self.source.count());
        let in_rounds = |body| GoStatement::Range {
            index: round.clone(),
            element: "_".into(),
            iterable: rounds.clone(),
            body,
        };
        let looped = match parity_read_by(&body) {
            Some(offset) => GoStatement::If {
                condition: binary(
                    GoBinaryOperator::Equal,
                    binary(GoBinaryOperator::BitwiseAnd, named(&offset), GoExpression::Integer(1)),
                    GoExpression::Integer(0),
                ),
                then: vec![in_rounds(with_parity(&body, &offset, 0))],
                otherwise: vec![in_rounds(with_parity(&body, &offset, 1))],
            },
            None => in_rounds(body),
        };
        (before_rounds, looped)
    }

    /// The lets that walk a range's elements, `first + index*step`, each as a value that
    /// starts at `first` and moves on by eight steps a round, so that a lane reads its element
    /// as that value plus a multiple of the step worked out once before the loop, and no lane
    /// multiplies.
    fn strides(&self, names: &mut FxHashSet<String>) -> Vec<Stride> {
        let (Source::Count(_), Some(index)) = (&self.source, &self.index) else { return vec![] };
        self.lets
            .iter()
            .filter_map(|(name, value)| {
                let (first, step) = walked_by(value, index)?;
                let at = fresh("at", names);
                let offsets = match &step {
                    GoExpression::Integer(step) => {
                        (1..=LANES).map(|lane| GoExpression::Integer(lane * step)).collect()
                    }
                    _ => (1..=LANES)
                        .map(|_| GoExpression::Identifier(fresh("offset", names)))
                        .collect(),
                };
                Some(Stride { name: name.clone(), first, step, at, offsets })
            })
            .collect()
    }

    /// The lets and the step for one element, adding into `sum`, with the lets renamed apart.
    fn step_into(
        &self,
        sum: &str,
        element: Option<GoExpression>,
        index: GoExpression,
        base: Option<&str>,
        walked: FxHashMap<String, GoExpression>,
        names: &mut FxHashSet<String>,
    ) -> Vec<GoStatement> {
        let lane_of = |value: GoExpression| match base {
            Some(base) => with_lane_bits_folded(value, base),
            None => value,
        };
        let mut replacements: FxHashMap<String, GoExpression> = FxHashMap::default();
        if let (
            Source::Array { element: name, .. } | Source::Sorted(Sorted { element: name, .. }),
            Some(element),
        ) = (&self.source, element)
        {
            replacements.insert(name.clone(), element);
        }
        if let Some(name) = &self.index {
            replacements.insert(name.clone(), index);
        }
        let mut statements = vec![];
        for (name, value) in &self.lets {
            if let Some(element) = walked.get(name) {
                replacements.insert(name.clone(), element.clone());
                continue;
            }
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

/// A let `name := first + index*step` of a summing loop over a range, walked in lanes: `at`
/// starts at `first`, lane `k` reads `at + offsets[k-1]`, and a round moves `at` on by
/// `offsets[7]`, eight steps.
#[derive(Clone)]
struct Stride {
    name: String,
    first: GoExpression,
    step: GoExpression,
    at: String,
    /// One to eight steps: constants for a constant step, otherwise locals defined before the
    /// loop.
    offsets: Vec<GoExpression>,
}

impl Stride {
    fn at(&self, lane: i64) -> (String, GoExpression) {
        let at = GoExpression::Identifier(self.at.clone());
        let element = match lane {
            0 => at,
            lane => moved(at, self.offsets[lane as usize - 1].clone()),
        };
        (self.name.clone(), element)
    }

    fn starts(&self) -> Vec<GoStatement> {
        let mut starts = vec![GoStatement::Define {
            names: vec![self.at.clone()],
            values: vec![self.first.clone()],
        }];
        let locals: Vec<String> = self
            .offsets
            .iter()
            .filter_map(|offset| match offset {
                GoExpression::Identifier(local) => Some(local.clone()),
                _ => None,
            })
            .collect();
        if !locals.is_empty() {
            let multiples = (1..=LANES)
                .map(|steps| {
                    binary(
                        GoBinaryOperator::Multiply,
                        GoExpression::Integer(steps),
                        self.step.clone(),
                    )
                })
                .collect();
            starts.push(GoStatement::Define { names: locals, values: multiples });
        }
        starts
    }

    /// The stride walking by a step known to be `unit`, one or minus one: its offsets the
    /// constants they then are.
    fn by_unit(&self, unit: i64) -> Stride {
        let offsets = (1..=LANES).map(|steps| GoExpression::Integer(steps * unit)).collect();
        Stride { offsets, ..self.clone() }
    }

    fn onwards(&self) -> GoStatement {
        let at = GoExpression::Identifier(self.at.clone());
        let onwards = moved(at.clone(), self.offsets[LANES as usize - 1].clone());
        GoStatement::Assign { targets: vec![at], values: vec![onwards] }
    }
}

/// `at + offset`, or `at - n` for a constant offset `-n`.
fn moved(at: GoExpression, offset: GoExpression) -> GoExpression {
    match offset {
        GoExpression::Integer(offset) if offset < 0 => {
            binary(GoBinaryOperator::Subtract, at, GoExpression::Integer(-offset))
        }
        offset => binary(GoBinaryOperator::Add, at, offset),
    }
}

/// The `first` and `step` of `first + index*step` (in either order of either operation), for a
/// `first` and a `step` that are locals or constants, which a loop over a range leaves as they
/// are.
fn walked_by(value: &GoExpression, index: &str) -> Option<(GoExpression, GoExpression)> {
    let GoExpression::Binary { operator: GoBinaryOperator::Add, left, right } = value else {
        return None;
    };
    let steps_of = |side: &GoExpression| {
        let GoExpression::Binary { operator: GoBinaryOperator::Multiply, left, right } = side
        else {
            return None;
        };
        let is_index =
            |side: &GoExpression| matches!(side, GoExpression::Identifier(name) if name == index);
        match (is_index(left), is_index(right)) {
            (true, false) => Some((**right).clone()),
            (false, true) => Some((**left).clone()),
            _ => None,
        }
    };
    let (first, step) = match (steps_of(right), steps_of(left)) {
        (Some(step), _) => ((**left).clone(), step),
        (None, Some(step)) => ((**right).clone(), step),
        (None, None) => return None,
    };
    let unchanging = |part: &GoExpression| match part {
        GoExpression::Integer(_) => true,
        GoExpression::Identifier(name) => name != index,
        _ => false,
    };
    (unchanging(&first) && unchanging(&step)).then_some((first, step))
}

/// The step that `array.RangeSteps` gives the range whose count is `count`, defined before the
/// loop: one counting up, minus one counting down.
fn range_step(before: &[GoStatement], count: &str) -> Option<String> {
    before.iter().find_map(|statement| {
        let GoStatement::Define { names, values } = statement else { return None };
        match (names.as_slice(), values.as_slice()) {
            ([step, counted], [GoExpression::Call { function, .. }])
                if counted == count
                    && step != "_"
                    && function.is_qualified(GoPackage::Array, "RangeSteps") =>
            {
                Some(step.clone())
            }
            _ => None,
        }
    })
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

/// The one local whose parity a round reads through `(offset + lane) & 1`, as an element's
/// position in a whole made of parts does, when the round does not define it: the round then
/// runs as one of two loops, each with the lanes' parities as constants.
fn parity_read_by(body: &[GoStatement]) -> Option<String> {
    let mut offsets = FxHashSet::default();
    let mut defined = FxHashSet::default();
    for statement in body {
        if let GoStatement::Define { names, .. } = statement {
            defined.extend(names.iter().cloned());
        }
        let mut statement = statement.clone();
        go_traversal::each_expression_in_statement(&mut statement, |expression| {
            if let Some((offset, _)) = parity_of_lane(expression) {
                offsets.insert(offset.to_string());
            }
        });
    }
    let mut offsets = offsets.into_iter();
    let offset = offsets.next()?;
    (offsets.next().is_none() && !defined.contains(&offset)).then_some(offset)
}

/// The round with `(offset + lane) & 1` as the constant it is for an offset of that parity.
fn with_parity(body: &[GoStatement], offset: &str, parity: i64) -> Vec<GoStatement> {
    let mut body = body.to_vec();
    let mut fold = Parity { offset, parity };
    body.iter_mut().for_each(|statement| fold.statement(statement));
    body
}

struct Parity<'o> {
    offset: &'o str,
    parity: i64,
}

impl Walk for Parity<'_> {
    fn expression(&mut self, value: &mut GoExpression) {
        if let Some((offset, lane)) = parity_of_lane(value)
            && offset == self.offset
        {
            *value = GoExpression::Integer((self.parity + lane) & 1);
            return;
        }
        go_traversal::expression(self, value);
    }
}

/// `(offset + lane) & 1` or `(lane + offset) & 1`, for a local offset and a constant lane.
fn parity_of_lane(value: &GoExpression) -> Option<(&str, i64)> {
    let GoExpression::Binary { operator: GoBinaryOperator::BitwiseAnd, left, right } = value else {
        return None;
    };
    let (
        GoExpression::Binary { operator: GoBinaryOperator::Add, left: x, right: y },
        GoExpression::Integer(1),
    ) = (left.as_ref(), right.as_ref())
    else {
        return None;
    };
    match (x.as_ref(), y.as_ref()) {
        (GoExpression::Identifier(offset), GoExpression::Integer(lane))
        | (GoExpression::Integer(lane), GoExpression::Identifier(offset)) => Some((offset, *lane)),
        _ => None,
    }
}

/// Whether any of the statements reads the local `name`.
fn reads(statements: &[GoStatement], name: &str) -> bool {
    let mut found = false;
    for statement in statements {
        go_traversal::each_expression_in_statement(&mut statement.clone(), |expression| {
            found |= matches!(expression, GoExpression::Identifier(named) if named == name);
        });
    }
    found
}
