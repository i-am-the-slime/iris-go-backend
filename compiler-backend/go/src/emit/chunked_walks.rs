//! A loop that steps an index one at a time through a slice, doing a little straight-line work
//! on the element at the index, takes four steps a round over a chunk of four elements before it
//! carries on as it was:
//!
//! ```go
//! for {
//!     if index >= stop { return }
//!     within := uint(index) < uint(len(elements))
//!     if within {
//!         element := elements[index]
//!         elements[index] = element + index
//!         index += 1
//!         continue
//!     }
//!     return
//! }
//! ```
//!
//! gets, in front of it,
//!
//! ```go
//! stop2 := min(stop, len(elements))
//! if index >= 0 && index < stop2 {
//!     span := elements[index:stop2]
//!     for round := range len(span) >> 2 {
//!         chunk := span[round<<2 : round<<2+4]
//!         element := chunk[0]
//!         chunk[0] = element + index
//!         …
//!         element4 := chunk[3]
//!         chunk[3] = element4 + (index + 3)
//!         index += 4
//!     }
//! }
//! ```
//!
//! and a `for index := start; index < count; index++` over the elements gets the same rounds from
//! `start`, the loop then starting where they stopped.
//!
//! - **Shape in**: a `for {}` that first leaves at an index past an invariant Int, then steps the
//!   index on while it is within a slice's length, as a peek and a poke at the index make it; or
//!   a counting loop. The step's work only defines and assigns locals and elements, without
//!   loops, jumps, function literals or calls but `len`, `min`, `max` and `math/bits`, and reads
//!   at least one slice the loop does not change at the index; no function literal reads the
//!   index, and no slice the step writes an element of is read at another index.
//! - **Shape out**: the rounds above, each slice read at the index read in its own chunk; then
//!   the loop, unchanged but for a counting loop's start.
//! - **Why not earlier**: the step's work is only straight-line Go once peeks, pokes and their
//!   `Maybe`s are inlined and their bounds tests merged, which the Go passes before do.
//! - **Relies on**: `test-bounds-unsigned` for the `uint` bounds test, and the declaration
//!   binding every name once. It runs before `add-in-lanes`, so that it leaves the few steps
//!   after a summing loop's rounds as they are.
//! - **Leaves for**: nothing.
//! - **Pays on**: <altbak STArrayPeekPoke10000, 17%>: one loop test and branch per element is
//!   most of what a step of a small body costs, and four steps a round share them, with the
//!   chunk's length dropping the bounds tests.
//! - **Fires on**: 1806300000, 1795500002, 1796000001, 1802800001.

use rayon::prelude::*;
use rustc_hash::{FxHashMap, FxHashSet};

use super::build::{binary, builtin_call, identifier_expression, length};
use super::headers::fresh;
use super::locals::NUMBERED;
use super::loop_locals::{local_types, strip};
use super::scalars::Structs;
use crate::go_traversal::{self, Walk};
use crate::syntax::{
    GoBinaryOperator, GoBuiltin, GoDeclaration, GoExpression, GoPackage, GoStatement, GoType,
    GoUnaryOperator,
};

/// The steps a round takes.
const STEPS: i64 = 4;

/// The most statements a step may run, nested ones included, for its four copies to stay small.
const MOST_STATEMENTS: usize = 12;

pub(super) fn walk_indices_in_chunks(declarations: &mut [GoDeclaration], structs: &Structs) {
    declarations.par_iter_mut().for_each(|declaration| {
        let mut types = local_types(declaration, structs);
        add_slices_and_lengths(declaration, &mut types);
        let names = declaration.all_names();
        let captured = captured_names(declaration);
        let mut chunks = Chunks { names, types, captured };
        go_traversal::declaration(&mut chunks, declaration);
    });
}

struct Chunks {
    names: FxHashSet<String>,
    types: FxHashMap<String, GoType>,
    /// The names function literals read, which see an index the rounds step on only as it is
    /// at the start of a round.
    captured: FxHashSet<String>,
}

impl Walk for Chunks {
    fn block(&mut self, body: &mut Vec<GoStatement>) {
        body.iter_mut().for_each(|statement| self.statement(statement));
        let mut position = 0;
        while position < body.len() {
            match self.rounds_before(&mut body[position]) {
                Some(rounds) => {
                    let count = rounds.len();
                    body.splice(position..position, rounds);
                    position += count + 1;
                }
                None => position += 1,
            }
        }
    }
}

impl Chunks {
    /// The rounds to run before the loop, after making the loop start where they stop.
    fn rounds_before(&mut self, statement: &mut GoStatement) -> Option<Vec<GoStatement>> {
        match statement {
            GoStatement::Loop(body) => {
                let walk = self.stepped_loop(body)?;
                Some(self.rounds(&walk))
            }
            GoStatement::Counting { variable, start, end, body } => {
                let walked = fresh(base_name(variable), &mut self.names);
                let walk = self.stepping(variable, &walked, end, body, None, None)?;
                let rounds = self.rounds(&walk);
                let begin = GoStatement::Define {
                    names: vec![walked.clone()],
                    values: vec![std::mem::replace(start, identifier_expression(&walked))],
                };
                Some([vec![begin], rounds].concat())
            }
            _ => None,
        }
    }

    /// `for { if index >= stop {…}; within := <index within elements>; if within { step;
    /// index += 1; continue }; … }`, the test also written in the `if` itself.
    fn stepped_loop(&self, body: &[GoStatement]) -> Option<Stepping> {
        let mut statements =
            body.iter().filter(|statement| !matches!(statement, GoStatement::Line(_)));
        let GoStatement::If { condition: leaves, .. } = statements.next()? else { return None };
        let (index, stop) = leaves_at(leaves)?;
        let (within, test, then) = match statements.next()? {
            GoStatement::Define { names, values } => {
                let ([within], [test]) = (names.as_slice(), values.as_slice()) else {
                    return None;
                };
                let GoStatement::If { condition, then, .. } = statements.next()? else {
                    return None;
                };
                if identifier(condition).as_ref() != Some(within) {
                    return None;
                }
                (Some(within.clone()), test, then)
            }
            GoStatement::If { condition, then, .. } => (None, condition, then),
            _ => return None,
        };
        let tested = bounds_tested(test, &index)?;
        let (step, [GoStatement::Assign { targets, values }, GoStatement::Continue]) =
            split_last_two(then)?
        else {
            return None;
        };
        let ([target], [value]) = (targets.as_slice(), values.as_slice()) else { return None };
        if identifier(target).as_ref() != Some(&index) || !is_one_more(value, &index) {
            return None;
        }
        self.stepping(&index, &index, &stop, &step, within, Some(tested))
    }

    /// The loop's walk, when its step is small and plain and leaves the index, the bound and the
    /// slices it reads at the index as they were.
    fn stepping(
        &self,
        index: &str,
        advanced: &str,
        stop: &GoExpression,
        step: &[GoStatement],
        within: Option<String>,
        tested: Option<String>,
    ) -> Option<Stepping> {
        let small = statement_count(step) <= MOST_STATEMENTS;
        let int_index =
            self.types.get(index) == Some(&GoType::Int) && !self.captured.contains(index);
        if !int_index || !small || !is_plain(step) || carries_through_elements(step, index) {
            return None;
        }
        let changed = changed_names(step);
        let unchanged_slice = |slice: &String| self.is_slice(slice) && !changed.contains(slice);
        let slices: Vec<String> =
            indexed_at(step, index).into_iter().filter(unchanged_slice).collect();
        let mut bounds: Vec<String> =
            slices.iter().filter(|slice| !is_length_of(stop, slice)).cloned().collect();
        if let Some(tested) = tested {
            if !unchanged_slice(&tested) {
                return None;
            }
            if !bounds.contains(&tested) && !is_length_of(stop, &tested) {
                bounds.push(tested);
            }
        }
        let stop_unchanged =
            self.is_int_bound(stop) && reads(stop).iter().all(|name| !changed.contains(name));
        let index_unchanged = !changed.contains(index)
            && within.as_ref().is_none_or(|within| !changed.contains(within));
        if slices.is_empty() || !stop_unchanged || !index_unchanged {
            return None;
        }
        Some(Stepping {
            index: index.to_string(),
            advanced: advanced.to_string(),
            stop: stop.clone(),
            step: step.to_vec(),
            within,
            slices,
            bounds,
        })
    }

    fn is_slice(&self, name: &str) -> bool {
        matches!(self.types.get(name), Some(GoType::Slice(_)))
    }

    /// An Int literal, an Int local or the length of a local: what `min` takes with `len`.
    fn is_int_bound(&self, stop: &GoExpression) -> bool {
        match strip(stop) {
            GoExpression::Integer(_) => true,
            GoExpression::Identifier(name) => self.types.get(name) == Some(&GoType::Int),
            GoExpression::Call { function, arguments } => {
                function.is_builtin(GoBuiltin::Len)
                    && matches!(arguments.as_slice(), [GoExpression::Identifier(_)])
            }
            _ => false,
        }
    }

    /// `stop := min(bound, len(slice)…)`, then the rounds while the index is below it.
    fn rounds(&mut self, walk: &Stepping) -> Vec<GoStatement> {
        let named = |name: &str| identifier_expression(name);
        let advanced = named(&walk.advanced);
        let stop = fresh("stop", &mut self.names);
        let lengths: Vec<GoExpression> =
            walk.bounds.iter().map(|slice| length(named(slice))).collect();
        let least = match lengths.is_empty() {
            true => walk.stop.clone(),
            false => builtin_call(GoBuiltin::Min, [vec![walk.stop.clone()], lengths].concat()),
        };
        let bound = GoStatement::Define { names: vec![stop.clone()], values: vec![least] };
        let round = fresh("round", &mut self.names);
        let at_round = binary(GoBinaryOperator::ShiftLeft, named(&round), GoExpression::Integer(2));
        let mut spans = vec![];
        let mut round_body = vec![];
        let mut chunks = FxHashMap::default();
        for slice in &walk.slices {
            let span = fresh("span", &mut self.names);
            spans.push(GoStatement::Define {
                names: vec![span.clone()],
                values: vec![GoExpression::Slice {
                    value: Box::new(named(slice)),
                    low: Some(Box::new(advanced.clone())),
                    high: Some(Box::new(named(&stop))),
                }],
            });
            let chunk = fresh("chunk", &mut self.names);
            round_body.push(GoStatement::Define {
                names: vec![chunk.clone()],
                values: vec![GoExpression::Slice {
                    value: Box::new(named(&span)),
                    low: Some(Box::new(at_round.clone())),
                    high: Some(Box::new(binary(
                        GoBinaryOperator::Add,
                        at_round.clone(),
                        GoExpression::Integer(STEPS),
                    ))),
                }],
            });
            chunks.insert(slice.clone(), chunk);
        }
        for offset in 0..STEPS {
            round_body.extend(self.step_at(walk, &chunks, offset));
        }
        round_body.push(GoStatement::Assign {
            targets: vec![advanced.clone()],
            values: vec![binary(
                GoBinaryOperator::Add,
                advanced.clone(),
                GoExpression::Integer(STEPS),
            )],
        });
        let GoStatement::Define { names: first_span, .. } = &spans[0] else { unreachable!() };
        let rounds = binary(
            GoBinaryOperator::ShiftRight,
            length(named(&first_span[0])),
            GoExpression::Integer(2),
        );
        let walked = GoStatement::Range {
            index: Some(round),
            element: "_".to_string(),
            iterable: rounds,
            body: round_body,
        };
        let inside = binary(
            GoBinaryOperator::LogicalAnd,
            binary(
                GoBinaryOperator::GreaterThanOrEqual,
                advanced.clone(),
                GoExpression::Integer(0),
            ),
            binary(GoBinaryOperator::LessThan, advanced, named(&stop)),
        );
        let in_rounds = GoStatement::If {
            condition: inside,
            then: [spans, vec![walked]].concat(),
            otherwise: vec![],
        };
        vec![bound, in_rounds]
    }

    /// The step at `offset` past the advanced index, its names fresh and each slice read at the
    /// index read in its chunk.
    fn step_at(
        &mut self,
        walk: &Stepping,
        chunks: &FxHashMap<String, String>,
        offset: i64,
    ) -> Vec<GoStatement> {
        let mut renamed = FxHashMap::default();
        for name in defined_names(&walk.step) {
            let base = base_name(&name).to_string();
            renamed.insert(name, fresh(&base, &mut self.names));
        }
        let mut step = walk.step.clone();
        let mut at = StepAt { walk, chunks, offset, renamed: &renamed };
        step.iter_mut().for_each(|statement| at.statement(statement));
        step
    }
}

/// A loop stepping `index` by one through `slices`, `stop` its invariant bound: `advanced` is the
/// local the rounds step on, the index itself or the start of a counting loop.
struct Stepping {
    index: String,
    advanced: String,
    stop: GoExpression,
    step: Vec<GoStatement>,
    within: Option<String>,
    /// The slices the step reads at the index, each read in its own chunk.
    slices: Vec<String>,
    /// The slices whose lengths the index stays below: those and the one the loop tests.
    bounds: Vec<String>,
}

struct StepAt<'a> {
    walk: &'a Stepping,
    chunks: &'a FxHashMap<String, String>,
    offset: i64,
    renamed: &'a FxHashMap<String, String>,
}

impl StepAt<'_> {
    /// The advanced index `offset` further on.
    fn advanced_by(&self, offset: i64) -> GoExpression {
        let advanced = identifier_expression(&self.walk.advanced);
        match offset {
            0 => advanced,
            offset if offset < 0 => {
                binary(GoBinaryOperator::Subtract, advanced, GoExpression::Integer(-offset))
            }
            offset => binary(GoBinaryOperator::Add, advanced, GoExpression::Integer(offset)),
        }
    }
}

impl Walk for StepAt<'_> {
    fn statement(&mut self, statement: &mut GoStatement) {
        match statement {
            GoStatement::Define { names, .. } => {
                for name in names.iter_mut() {
                    if let Some(fresh) = self.renamed.get(name) {
                        *name = fresh.clone();
                    }
                }
            }
            GoStatement::Variable { name, .. } => {
                if let Some(fresh) = self.renamed.get(name) {
                    *name = fresh.clone();
                }
            }
            _ => {}
        }
        go_traversal::statement(self, statement);
    }

    fn expression(&mut self, value: &mut GoExpression) {
        if let GoExpression::Index { value: slice, index } = value
            && let GoExpression::Identifier(slice) = strip(slice)
            && let Some(chunk) = self.chunks.get(slice)
            && strip(index) == &identifier_expression(&self.walk.index)
        {
            *value = GoExpression::Index {
                value: Box::new(identifier_expression(chunk)),
                index: Box::new(GoExpression::Integer(self.offset)),
            };
            return;
        }
        if let Some(moved) = moved_by(value, &self.walk.index) {
            *value = self.advanced_by(self.offset + moved);
            return;
        }
        if let GoExpression::Identifier(name) = value {
            if *name == self.walk.index {
                *value = self.advanced_by(self.offset);
            } else if self.walk.within.as_ref() == Some(name) {
                *value = GoExpression::Boolean(true);
            } else if let Some(fresh) = self.renamed.get(name) {
                *name = fresh.clone();
            }
            return;
        }
        go_traversal::expression(self, value);
    }
}

/// `index >= stop`, `stop <= index` or `!(index < stop)`.
fn leaves_at(condition: &GoExpression) -> Option<(String, GoExpression)> {
    match strip(condition) {
        GoExpression::Binary { operator: GoBinaryOperator::GreaterThanOrEqual, left, right } => {
            Some((identifier(left)?, (**right).clone()))
        }
        GoExpression::Binary { operator: GoBinaryOperator::LessThanOrEqual, left, right } => {
            Some((identifier(right)?, (**left).clone()))
        }
        GoExpression::Unary { operator: GoUnaryOperator::Not, operand } => match strip(operand) {
            GoExpression::Binary { operator: GoBinaryOperator::LessThan, left, right } => {
                Some((identifier(left)?, (**right).clone()))
            }
            _ => None,
        },
        _ => None,
    }
}

/// The slice that `uint(index) < uint(len(slice))`, `index < len(slice)` or
/// `index >= 0 && index < len(slice)` tests the index against.
fn bounds_tested(test: &GoExpression, index: &str) -> Option<String> {
    let below = match strip(test) {
        GoExpression::Binary { operator: GoBinaryOperator::LogicalAnd, left, right } => {
            let GoExpression::Binary {
                operator: GoBinaryOperator::GreaterThanOrEqual,
                left: natural,
                right: zero,
            } = strip(left)
            else {
                return None;
            };
            if identifier(natural)? != index || strip(zero) != &GoExpression::Integer(0) {
                return None;
            }
            strip(right)
        }
        test => test,
    };
    let GoExpression::Binary { operator: GoBinaryOperator::LessThan, left, right } = below else {
        return None;
    };
    let unsigned = |side: &GoExpression| match strip(side) {
        GoExpression::Conversion { type_: GoType::Named(name), value } if name == "uint" => {
            (**value).clone()
        }
        side => side.clone(),
    };
    if identifier(&unsigned(left))? != index {
        return None;
    }
    let GoExpression::Call { function, arguments } = unsigned(right) else { return None };
    let [slice] = arguments.as_slice() else { return None };
    if !function.is_builtin(GoBuiltin::Len) {
        return None;
    }
    identifier(slice)
}

fn split_last_two(statements: &[GoStatement]) -> Option<(Vec<GoStatement>, &[GoStatement])> {
    let kept: Vec<usize> = (0..statements.len())
        .filter(|&position| !matches!(statements[position], GoStatement::Line(_)))
        .collect();
    let [.., increment, next] = kept.as_slice() else { return None };
    if *next != statements.len() - 1 || *increment != statements.len() - 2 {
        return None;
    }
    Some((statements[..*increment].to_vec(), &statements[*increment..]))
}

fn is_one_more(value: &GoExpression, index: &str) -> bool {
    let GoExpression::Binary { operator: GoBinaryOperator::Add, left, right } = strip(value) else {
        return false;
    };
    let one = |side: &GoExpression| strip(side) == &GoExpression::Integer(1);
    identifier(left).as_deref() == Some(index) && one(right)
        || identifier(right).as_deref() == Some(index) && one(left)
}

fn identifier(expression: &GoExpression) -> Option<String> {
    match strip(expression) {
        GoExpression::Identifier(name) => Some(name.clone()),
        _ => None,
    }
}

fn base_name(name: &str) -> &str {
    name.split(NUMBERED).next().unwrap_or(name)
}

/// Whether the statements only define and assign, test, and evaluate expressions without
/// function literals, addresses or calls but cheap ones: run four times in a row, they do what four steps do.
fn is_plain(statements: &[GoStatement]) -> bool {
    statements.iter().all(|statement| match statement {
        GoStatement::Define { values, .. } => values.iter().all(is_plain_expression),
        GoStatement::Variable { value, .. } => value.iter().all(is_plain_expression),
        GoStatement::Assign { targets, values } => {
            targets.iter().chain(values).all(is_plain_expression)
        }
        GoStatement::Expression(value) => is_plain_expression(value),
        GoStatement::If { condition, then, otherwise } => {
            is_plain_expression(condition) && is_plain(then) && is_plain(otherwise)
        }
        GoStatement::Line(_) => true,
        _ => false,
    })
}

fn is_plain_expression(expression: &GoExpression) -> bool {
    struct Plain(bool);
    impl Walk for Plain {
        fn expression(&mut self, value: &mut GoExpression) {
            let costly = match value {
                GoExpression::Function { .. } | GoExpression::Address(_) => true,
                GoExpression::Call { function, .. } => !is_cheap(function),
                _ => false,
            };
            if costly {
                self.0 = false;
                return;
            }
            go_traversal::expression(self, value);
        }
    }
    let mut plain = Plain(true);
    plain.expression(&mut expression.clone());
    plain.0
}

/// A builtin that only measures or compares, or a `math/bits` function, which Go turns into an
/// instruction or two: a call to anything else costs more than the steps a round saves.
fn is_cheap(function: &GoExpression) -> bool {
    function.is_one_of(&[GoBuiltin::Len, GoBuiltin::Min, GoBuiltin::Max])
        || matches!(function, GoExpression::Qualified { .. })
            && function.name_in(GoPackage::MathBits).is_some()
}

fn statement_count(statements: &[GoStatement]) -> usize {
    statements
        .iter()
        .map(|statement| match statement {
            GoStatement::Line(_) => 0,
            GoStatement::If { then, otherwise, .. } => {
                1 + statement_count(then) + statement_count(otherwise)
            }
            _ => 1,
        })
        .sum()
}

/// The locals the statements bind or assign as a whole; writing an element of a slice leaves
/// the slice as it was.
fn changed_names(statements: &[GoStatement]) -> FxHashSet<String> {
    let mut changed = FxHashSet::default();
    for statement in statements {
        match statement {
            GoStatement::Define { names, .. } => changed.extend(names.iter().cloned()),
            GoStatement::Variable { name, .. } => {
                changed.insert(name.clone());
            }
            GoStatement::Assign { targets, .. } => {
                changed.extend(targets.iter().filter_map(identifier));
            }
            GoStatement::If { then, otherwise, .. } => {
                changed.extend(changed_names(then));
                changed.extend(changed_names(otherwise));
            }
            _ => {}
        }
    }
    changed
}

fn defined_names(statements: &[GoStatement]) -> Vec<String> {
    let mut defined = vec![];
    for statement in statements {
        match statement {
            GoStatement::Define { names, .. } => defined.extend(names.iter().cloned()),
            GoStatement::Variable { name, .. } => defined.push(name.clone()),
            GoStatement::If { then, otherwise, .. } => {
                defined.extend(defined_names(then));
                defined.extend(defined_names(otherwise));
            }
            _ => {}
        }
    }
    defined
}

/// The slices the statements index at exactly the index.
fn indexed_at(statements: &[GoStatement], index: &str) -> Vec<String> {
    struct Indexed<'a> {
        index: &'a str,
        slices: Vec<String>,
    }
    impl Walk for Indexed<'_> {
        fn expression(&mut self, value: &mut GoExpression) {
            if let GoExpression::Index { value: slice, index } = value
                && identifier(index).as_deref() == Some(self.index)
                && let Some(slice) = identifier(slice)
                && !self.slices.contains(&slice)
            {
                self.slices.push(slice);
            }
            go_traversal::expression(self, value);
        }
    }
    let mut indexed = Indexed { index, slices: vec![] };
    statements.to_vec().iter_mut().for_each(|statement| indexed.statement(statement));
    indexed.slices
}

/// The locals an expression reads.
fn reads(expression: &GoExpression) -> Vec<String> {
    let mut read = vec![];
    go_traversal::each_expression_in_statement(
        &mut GoStatement::Expression(expression.clone()),
        |expression| {
            if let GoExpression::Identifier(name) = expression {
                read.push(name.clone());
            }
        },
    );
    read
}

/// `elements := *array` binds a slice for an `array` of type `*[]T` or one a thawing returns, as
/// an `STArray`'s elements are read, and `count := len(elements)` binds an Int.
fn add_slices_and_lengths(declaration: &mut GoDeclaration, types: &mut FxHashMap<String, GoType>) {
    let mut dereferenced = vec![];
    let mut thawed = vec![];
    let mut lengths = vec![];
    go_traversal::each_block_in_declaration(declaration, |block| {
        for statement in block.iter() {
            let GoStatement::Define { names, values } = statement else { continue };
            let ([name], [value]) = (names.as_slice(), values.as_slice()) else { continue };
            if let GoExpression::Call { function, .. } = strip(value)
                && function.is_builtin(GoBuiltin::Len)
            {
                lengths.push(name.clone());
            }
            let GoExpression::Unary { operator: GoUnaryOperator::Dereference, operand } =
                strip(value)
            else {
                continue;
            };
            match strip(operand) {
                GoExpression::Identifier(pointer) => {
                    dereferenced.push((name.clone(), pointer.clone()));
                }
                GoExpression::Call { function, .. }
                    if matches!(
                        function.name_in(GoPackage::Array),
                        Some("Thaw" | "UnsafeThaw" | "ThawOwned")
                    ) =>
                {
                    thawed.push(name.clone());
                }
                _ => {}
            }
        }
    });
    for (name, pointer) in dereferenced {
        if let Some(GoType::Pointer(pointed)) = types.get(&pointer)
            && let GoType::Slice(_) = **pointed
        {
            let slice = (**pointed).clone();
            types.entry(name).or_insert(slice);
        }
    }
    for name in thawed {
        types.entry(name).or_insert(GoType::Slice(Box::new(GoType::Any)));
    }
    for name in lengths {
        types.entry(name).or_insert(GoType::Int);
    }
}

/// The names read inside the declaration's function literals.
fn captured_names(declaration: &mut GoDeclaration) -> FxHashSet<String> {
    struct Captured {
        inside: usize,
        names: FxHashSet<String>,
    }
    impl Walk for Captured {
        fn expression(&mut self, value: &mut GoExpression) {
            match value {
                GoExpression::Function { .. } => {
                    self.inside += 1;
                    go_traversal::expression(self, value);
                    self.inside -= 1;
                }
                GoExpression::Identifier(name) if self.inside > 0 => {
                    self.names.insert(name.clone());
                }
                _ => go_traversal::expression(self, value),
            }
        }
    }
    let mut captured = Captured { inside: 0, names: FxHashSet::default() };
    go_traversal::declaration(&mut captured, declaration);
    captured.names
}

/// Whether `bound` is `len(slice)`, which the index then needs no other test against.
fn is_length_of(bound: &GoExpression, slice: &str) -> bool {
    matches!(strip(bound), GoExpression::Call { function, arguments }
        if function.is_builtin(GoBuiltin::Len)
            && matches!(arguments.as_slice(), [argument] if identifier(argument).as_deref() == Some(slice)))
}

/// How far `index + k` or `index - k` lies from the index, so that a step's copy reads it as one
/// offset from the advanced index.
fn moved_by(expression: &GoExpression, index: &str) -> Option<i64> {
    let GoExpression::Binary { operator, left, right } = strip(expression) else { return None };
    let (GoExpression::Integer(amount), Some(name)) = (strip(right), identifier(left)) else {
        return None;
    };
    if name != index || amount.unsigned_abs() >= 1 << 32 {
        return None;
    }
    match operator {
        GoBinaryOperator::Add => Some(*amount),
        GoBinaryOperator::Subtract => Some(-*amount),
        _ => None,
    }
}

/// Whether the step writes an element of a slice it also reads at another index than the walked
/// one, as a prefix sum reads the element before the one it writes: each step then waits on the
/// one before it, so four a round save nothing and the rounds only add work.
fn carries_through_elements(statements: &[GoStatement], index: &str) -> bool {
    let written = written_slices(statements);
    let mut elsewhere = false;
    for statement in reads_only(statements.to_vec()).iter_mut() {
        go_traversal::each_expression_in_statement(statement, |expression| {
            if let GoExpression::Index { value: slice, index: at } = expression
                && let Some(slice) = identifier(slice)
                && written.contains(&slice)
                && identifier(at).as_deref() != Some(index)
            {
                elsewhere = true;
            }
        });
    }
    elsewhere
}

/// The statements with each element they assign left as the index it is assigned at: what is
/// left reads elements, never writes them.
fn reads_only(statements: Vec<GoStatement>) -> Vec<GoStatement> {
    let at_index = |target: GoExpression| match target {
        GoExpression::Index { index, .. } => *index,
        target => target,
    };
    statements
        .into_iter()
        .map(|statement| match statement {
            GoStatement::Assign { targets, values } => {
                GoStatement::Assign { targets: targets.into_iter().map(at_index).collect(), values }
            }
            GoStatement::If { condition, then, otherwise } => GoStatement::If {
                condition,
                then: reads_only(then),
                otherwise: reads_only(otherwise),
            },
            statement => statement,
        })
        .collect()
}

/// The slices whose elements the statements assign.
fn written_slices(statements: &[GoStatement]) -> FxHashSet<String> {
    let mut written = FxHashSet::default();
    for statement in statements {
        match statement {
            GoStatement::Assign { targets, .. } => {
                written.extend(targets.iter().filter_map(|target| match target {
                    GoExpression::Index { value, .. } => identifier(value),
                    _ => None,
                }));
            }
            GoStatement::If { then, otherwise, .. } => {
                written.extend(written_slices(then));
                written.extend(written_slices(otherwise));
            }
            _ => {}
        }
    }
    written
}
