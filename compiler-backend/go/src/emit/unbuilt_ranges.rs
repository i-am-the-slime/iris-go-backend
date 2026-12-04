//! A range that code only walks and measures is counted through instead of built.
//!
//! `mapAccumL step seed (range 1 n)` and `traverse_ f (range 0 (n - 1))` build their array of Ints
//! only to walk it once: the traversal is a function of its own, or inlined before the fold fuses
//! with anything, so the array is built by `array.Range` and then read by a `range` loop.
//!
//! # Shape in
//!
//! - A local `xs := array.Range(first, last)` that the function only reads as `len(xs)` and as the
//!   array a `range` loop walks, and never binds or writes again.
//! - A parameter `xs []int` read the same way, of a function that every mention calls and every
//!   call passes `array.Range(first, last)` there.
//!
//! # Shape out
//!
//! ```go
//! step, count := array.RangeSteps(first, last)
//! for index := range count {
//!     x := first + index*step
//!     …
//! }
//! ```
//!
//! with `len(xs)` read as `count`, as fusion writes a range it loops over, a range with literal
//! bounds counting from its first to its last value, and a parameter taking the bounds, `first`
//! and `last`, in place of the array. A `first` that the function may change is read into a local
//! where the array was built.
//!
//! # Why not earlier
//!
//! The walk is a separate function, or reaches the loop only once the emitter or a Go pass inlined
//! it, so the range and its one consumer meet only in the Go code.
//!
//! # Relies on
//!
//! Every local defined once in its function, as the emitter names them. `array.Range` and
//! `array.RangeSteps` failing alike on a range too long to count.
//!
//! # Leaves for
//!
//! `count_ranges_once`, which moves the step and count out of loops.
//!
//! # Pays on
//!
//! <holdout7 text-reflow naive, 3 %>, <holdout6 trie-autocomplete naive, 2 %>, <a `mapAccumL`
//! over `range 0 (n - 1)` for n below 4, 3 000 000 times, 33 %>.
//!
//! # Fires on
//!
//! 1807600001, 1799500002, 1803100002.

use rustc_hash::{FxHashMap, FxHashSet};

use super::aliases::is_named;
use super::wide_parameters::{functions_mentioned, functions_not_only_called};
use super::{binary, call, identifier_expression};
use crate::go_traversal::{self, Walk};
use crate::naming::numbered;
use crate::syntax::{
    GoBinaryOperator, GoBuiltin, GoDeclaration, GoExpression, GoPackage, GoStatement, GoType, Name,
    statements_names,
};

pub(super) fn count_unbuilt_ranges(
    declarations: &mut [GoDeclaration],
    support: &mut [GoDeclaration],
    taken: &dyn Fn(&str) -> bool,
) {
    let parameters = ranged_parameters(declarations, support);
    if !parameters.is_empty() {
        for declaration in declarations.iter_mut() {
            go_traversal::declaration(&mut PassedBounds { parameters: &parameters }, declaration);
        }
    }
    for declaration in declarations.iter_mut() {
        let ranged = match declaration {
            GoDeclaration::Function { name, .. } => parameters.get(name).cloned(),
            _ => None,
        };
        let mut names = declaration.all_names();
        let mut fresh = |base: &str| {
            let name = numbered(base, |name| names.contains(name) || taken(name));
            names.insert(name.clone());
            name
        };
        if let Some(positions) = ranged {
            take_bounds(declaration, &positions, &mut fresh);
        }
        count_local_ranges(declaration, &mut fresh);
    }
}

/// The parameters, by function and position, that every call passes a range and that only
/// measure it and walk it.
fn ranged_parameters(
    declarations: &mut [GoDeclaration],
    support: &mut [GoDeclaration],
) -> FxHashMap<String, Vec<usize>> {
    let not_only_called = functions_not_only_called(declarations);
    let called_by_support = functions_mentioned(support);
    let mut seen = FxHashSet::default();
    let mut twice = FxHashSet::default();
    for declaration in declarations.iter() {
        if let Some(name) = declaration.name()
            && !seen.insert(name.to_string())
        {
            twice.insert(name.to_string());
        }
    }
    let mut candidates: FxHashMap<String, Vec<usize>> = FxHashMap::default();
    for declaration in declarations.iter_mut() {
        let GoDeclaration::Function { name, parameters, body, .. } = declaration else { continue };
        if twice.contains(name)
            || not_only_called.contains(name)
            || called_by_support.contains(name)
        {
            continue;
        }
        let ranged = parameters.iter().enumerate().filter(|(_, (parameter, type_))| {
            is_int_array(type_) && only_measured_and_walked(body, parameter, 0)
        });
        let ranged: Vec<usize> = ranged.map(|(position, _)| position).collect();
        if !ranged.is_empty() {
            candidates.insert(name.clone(), ranged);
        }
    }
    if candidates.is_empty() {
        return candidates;
    }
    let mut calls = Calls { candidates: &candidates, refused: FxHashSet::default() };
    for declaration in declarations.iter_mut() {
        go_traversal::declaration(&mut calls, declaration);
    }
    let refused = calls.refused;
    for (function, positions) in candidates.iter_mut() {
        positions.retain(|position| !refused.contains(&(function.clone(), *position)));
    }
    candidates.retain(|_, positions| !positions.is_empty());
    candidates
}

fn is_int_array(type_: &GoType) -> bool {
    matches!(type_, GoType::Slice(element) if **element == GoType::Int)
}

/// The bounds of `array.Range(first, last)`.
fn range_bounds(value: &GoExpression) -> Option<(&GoExpression, &GoExpression)> {
    let GoExpression::Call { function, arguments } = value.unattributed() else { return None };
    let [first, last] = arguments.as_slice() else { return None };
    function.is_qualified(GoPackage::Array, "Range").then_some((first, last))
}

/// Whether the code reads the array, and only as `len(array)` and as what a `range` loop walks,
/// and binds it exactly `bindings` times.
fn only_measured_and_walked(body: &mut [GoStatement], array: &str, bindings: usize) -> bool {
    let mut bound = 0;
    let mut written = false;
    statements_names(body, &mut |name| match name {
        Name::Binder(name) if name == array => bound += 1,
        Name::Written(name) if name == array => written = true,
        _ => {}
    });
    if bound != bindings || written {
        return false;
    }
    let mut uses = Uses { array, counted: 0, elsewhere: false };
    body.iter_mut().for_each(|statement| uses.statement(statement));
    uses.counted > 0 && !uses.elsewhere
}

struct Uses<'a> {
    array: &'a str,
    counted: usize,
    elsewhere: bool,
}

impl Walk for Uses<'_> {
    fn statement(&mut self, statement: &mut GoStatement) {
        if let GoStatement::Range { iterable, body, .. } = statement
            && is_named(iterable, self.array)
        {
            self.counted += 1;
            self.block(body);
            return;
        }
        go_traversal::statement(self, statement);
    }

    fn expression(&mut self, value: &mut GoExpression) {
        match value {
            _ if is_length_of(value, self.array) => self.counted += 1,
            GoExpression::Identifier(name) if name == self.array => self.elsewhere = true,
            _ => go_traversal::expression(self, value),
        }
    }
}

fn is_length_of(value: &GoExpression, array: &str) -> bool {
    matches!(value, GoExpression::Call { function, arguments }
        if function.is_builtin(GoBuiltin::Len)
            && matches!(arguments.as_slice(), [argument] if is_named(argument, array)))
}

/// Refuses each candidate position that a call passes something other than a range.
struct Calls<'a> {
    candidates: &'a FxHashMap<String, Vec<usize>>,
    refused: FxHashSet<(String, usize)>,
}

impl Walk for Calls<'_> {
    fn expression(&mut self, value: &mut GoExpression) {
        if let GoExpression::Call { function, arguments } = value
            && let GoExpression::Identifier(name) = function.as_ref()
            && let Some(positions) = self.candidates.get(name)
        {
            for &position in positions {
                if arguments.get(position).and_then(range_bounds).is_none() {
                    self.refused.insert((name.clone(), position));
                }
            }
        }
        go_traversal::expression(self, value);
    }
}

/// Passes the bounds of each range a call passes to a parameter that takes them instead.
struct PassedBounds<'a> {
    parameters: &'a FxHashMap<String, Vec<usize>>,
}

impl Walk for PassedBounds<'_> {
    fn expression(&mut self, value: &mut GoExpression) {
        go_traversal::expression(self, value);
        let GoExpression::Call { function, arguments } = value else { return };
        let GoExpression::Identifier(name) = function.as_ref() else { return };
        let Some(positions) = self.parameters.get(name) else { return };
        for &position in positions.iter().rev() {
            let Some((first, last)) = range_bounds(&arguments[position]) else {
                unreachable!("invariant violated: every call passes a ranged parameter a range")
            };
            let bounds = [first.clone(), last.clone()];
            arguments.splice(position..=position, bounds);
        }
    }
}

/// Where a range starts, which way it counts and how far.
struct Steps {
    first: GoExpression,
    step: GoExpression,
    count: GoExpression,
}

impl Steps {
    /// The steps of a range with literal bounds, which need no counting at run time.
    fn literal(first: &GoExpression, last: &GoExpression) -> Option<Steps> {
        let (GoExpression::Integer(first), GoExpression::Integer(last)) = (first, last) else {
            return None;
        };
        let step = if first > last { -1 } else { 1 };
        let count =
            first.abs_diff(*last).checked_add(1).and_then(|count| i64::try_from(count).ok())?;
        Some(Steps {
            first: GoExpression::Integer(*first),
            step: GoExpression::Integer(step),
            count: GoExpression::Integer(count),
        })
    }

    /// `step, count := array.RangeSteps(first, last)`, `step` left out where no loop reads an
    /// element.
    fn counted(
        first: GoExpression,
        last: GoExpression,
        elements_read: bool,
        fresh: &mut dyn FnMut(&str) -> String,
    ) -> (Steps, GoStatement) {
        let step = if elements_read { fresh("step") } else { "_".into() };
        let count = fresh("count");
        let range_steps = GoExpression::qualified(GoPackage::Array, "RangeSteps");
        let definition = GoStatement::Define {
            names: vec![step.clone(), count.clone()],
            values: vec![call(range_steps, vec![first.clone(), last])],
        };
        let steps = Steps {
            first,
            step: identifier_expression(&step),
            count: identifier_expression(&count),
        };
        (steps, definition)
    }

    /// The value at `index`.
    fn value_at(&self, index: &str) -> GoExpression {
        let position = identifier_expression(index);
        let offset = match &self.step {
            GoExpression::Integer(1) => position,
            GoExpression::Integer(-1) => {
                return binary(GoBinaryOperator::Subtract, self.first.clone(), position);
            }
            step => binary(GoBinaryOperator::Multiply, position, step.clone()),
        };
        match &self.first {
            GoExpression::Integer(0) => offset,
            first => binary(GoBinaryOperator::Add, first.clone(), offset),
        }
    }

    /// The literal first and last values of a range that counts up.
    fn literal_ascending(&self) -> Option<(i64, i64)> {
        match (&self.first, &self.step, &self.count) {
            (
                GoExpression::Integer(first),
                GoExpression::Integer(1),
                GoExpression::Integer(count),
            ) => Some((*first, first.checked_add(*count)?)),
            _ => None,
        }
    }
}

/// Gives the function the bounds of each ranged parameter in its place, and counts through them.
fn take_bounds(
    declaration: &mut GoDeclaration,
    positions: &[usize],
    fresh: &mut dyn FnMut(&str) -> String,
) {
    let GoDeclaration::Function { parameters, body, .. } = declaration else { return };
    let mut definitions = vec![];
    for &position in positions.iter().rev() {
        let (array, _) = parameters[position].clone();
        let first = fresh("first");
        let last = fresh("last");
        let bounds = [(first.clone(), GoType::Int), (last.clone(), GoType::Int)];
        parameters.splice(position..=position, bounds);
        let elements_read = reads_elements(body, &array);
        let first = identifier_expression(&first);
        let last = identifier_expression(&last);
        let (steps, definition) = Steps::counted(first, last, elements_read, fresh);
        count_through(body, &array, &steps, fresh);
        definitions.push(definition);
    }
    definitions.reverse();
    let start = body.iter().take_while(|statement| matches!(statement, GoStatement::Line(_)));
    let start = start.count();
    body.splice(start..start, definitions);
}

/// Counts through each local range that its function only measures and walks.
fn count_local_ranges(declaration: &mut GoDeclaration, fresh: &mut dyn FnMut(&str) -> String) {
    let GoDeclaration::Function { body, .. } = declaration else { return };
    let mut ranges = vec![];
    go_traversal::each_block(body, |block| {
        for statement in block.iter() {
            if let GoStatement::Define { names, values } = statement
                && let ([array], [value]) = (names.as_slice(), values.as_slice())
                && range_bounds(value).is_some()
            {
                ranges.push(array.clone());
            }
        }
    });
    ranges.retain(|array| only_measured_and_walked(body, array, 1));
    if ranges.is_empty() {
        return;
    }
    let written = written_names(body);
    for array in ranges {
        let elements_read = reads_elements(body, &array);
        let mut steps = None;
        go_traversal::each_block(body, |block| {
            let Some(position) = block.iter().position(|statement| defines(statement, &array))
            else {
                return;
            };
            let GoStatement::Define { mut values, .. } = block.remove(position) else {
                unreachable!("invariant violated: a range is defined")
            };
            let Some((first, last)) =
                range_bounds(&values.remove(0)).map(|(first, last)| (first.clone(), last.clone()))
            else {
                unreachable!("invariant violated: a range is defined by its bounds")
            };
            if let Some(literal) = Steps::literal(&first, &last) {
                steps = Some(literal);
                return;
            }
            let mut definitions = vec![];
            let first = match first {
                GoExpression::Integer(_) => first,
                GoExpression::Identifier(ref name) if !written.contains(name) => first,
                first => {
                    let local = fresh("first");
                    definitions.push(GoStatement::Define {
                        names: vec![local.clone()],
                        values: vec![first],
                    });
                    identifier_expression(&local)
                }
            };
            let (counted, definition) = Steps::counted(first, last, elements_read, fresh);
            definitions.push(definition);
            block.splice(position..position, definitions);
            steps = Some(counted);
        });
        let Some(steps) = steps else {
            unreachable!("invariant violated: a local range is defined in a block")
        };
        count_through(body, &array, &steps, fresh);
    }
}

fn defines(statement: &GoStatement, array: &str) -> bool {
    matches!(statement, GoStatement::Define { names, .. } if matches!(names.as_slice(), [name] if name == array))
}

fn written_names(body: &mut [GoStatement]) -> FxHashSet<String> {
    let mut written = FxHashSet::default();
    statements_names(body, &mut |name| {
        if let Name::Written(name) = name {
            written.insert(name.clone());
        }
    });
    written
}

fn reads_elements(body: &mut [GoStatement], array: &str) -> bool {
    let mut reads = ElementReads { array, read: false };
    body.iter_mut().for_each(|statement| reads.statement(statement));
    reads.read
}

struct ElementReads<'a> {
    array: &'a str,
    read: bool,
}

impl Walk for ElementReads<'_> {
    fn statement(&mut self, statement: &mut GoStatement) {
        if let GoStatement::Range { iterable, element, .. } = statement
            && is_named(iterable, self.array)
            && element != "_"
        {
            self.read = true;
        }
        go_traversal::statement(self, statement);
    }
}

/// Reads `len(array)` as the count and walks the range's positions where a loop walked the array.
fn count_through(
    body: &mut [GoStatement],
    array: &str,
    steps: &Steps,
    fresh: &mut dyn FnMut(&str) -> String,
) {
    let mut counting = Counting { array, steps, fresh };
    body.iter_mut().for_each(|statement| counting.statement(statement));
}

struct Counting<'a, 'f> {
    array: &'a str,
    steps: &'a Steps,
    fresh: &'f mut dyn FnMut(&str) -> String,
}

impl Walk for Counting<'_, '_> {
    fn statement(&mut self, statement: &mut GoStatement) {
        go_traversal::statement(self, statement);
        let GoStatement::Range { index, element, iterable, body } = statement else { return };
        if !is_named(iterable, self.array) {
            return;
        }
        let body = std::mem::take(body);
        *statement = self.counted_loop(index.take(), std::mem::take(element), body);
    }

    fn expression(&mut self, value: &mut GoExpression) {
        if is_length_of(value, self.array) {
            *value = self.steps.count.clone();
            return;
        }
        go_traversal::expression(self, value);
    }
}

impl Counting<'_, '_> {
    fn counted_loop(
        &mut self,
        index: Option<String>,
        element: String,
        mut body: Vec<GoStatement>,
    ) -> GoStatement {
        if element == "_" {
            let count = self.steps.count.clone();
            return GoStatement::Range { index, element, iterable: count, body };
        }
        if index.is_none()
            && let Some((first, end)) = self.steps.literal_ascending()
        {
            let (start, end) = (GoExpression::Integer(first), GoExpression::Integer(end));
            return GoStatement::Counting { variable: element, start, end, body };
        }
        let index = index.unwrap_or_else(|| (self.fresh)("index"));
        let value = self.steps.value_at(&index);
        body.insert(0, GoStatement::Define { names: vec![element], values: vec![value] });
        let count = self.steps.count.clone();
        GoStatement::Range { index: Some(index), element: "_".into(), iterable: count, body }
    }
}
