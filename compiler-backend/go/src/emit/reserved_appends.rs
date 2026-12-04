//! A counted loop that appends one element at every step, among steps that do anything else, makes
//! room for all of them before it starts:
//!
//! ```go
//! items := []LineItem{}
//! for step := 0; step < count; step++ {
//!     sku := draw(stream)
//!     items = append(items, LineItem{Sku: sku})
//! }
//! ```
//!
//! is preceded by
//!
//! ```go
//! if 0 < count && count < 1<<24 {
//!     items = slices.Grow(items, count)
//! }
//! ```
//!
//! so that the slice is the size Go's `make([]LineItem, 0, count)` would make, rather than the
//! sixteen elements write-appends-by-index gives a slice without room, or every doubling up to a
//! long one. A loop whose elements are pure is filled ahead by fill-counted-appends instead.
//!
//! - **Shape in**: `for i := first; i < end; i++` or `for i := range end`, whose bounds are
//!   constants or locals the function never assigns once defined, and whose body appends one
//!   element to a slice at its top level and neither leaves the loop nor skips a step.
//! - **Shape out**: the loop preceded by the growth of the slice by the number of steps, when
//!   there is at least one and fewer than [`MOST_RESERVED`].
//! - **Why not earlier**: an `ST` or `Effect` loop's array is a local slice only once
//!   promote-references has kept it there.
//! - **Relies on**: growing a slice changing only its capacity, so that room made too early or
//!   for elements the loop does not append after all (it throws first) costs memory, never a
//!   different result; appended elements land in a new array no later than they would have.
//! - **Leaves for**: write-appends-by-index, whose growth test then finds room at every step.
//! - **Pays on**: <holdout5 order-events tuned, whose orders' line items are pushed by a loop
//!   that draws each one from a random stream>.
//! - **Fires on**:
//!   1805921301_a_counted_loop_that_pushes_once_per_step_among_effects_makes_room_once.

use rayon::prelude::*;
use rustc_hash::{FxHashMap, FxHashSet};

use super::build::{binary, call};
use super::loop_locals::local_types;
use super::scalars::Structs;
use crate::go_traversal::{self, Walk};
use crate::syntax::{
    GoBinaryOperator, GoBuiltin, GoDeclaration, GoExpression, GoPackage, GoStatement, GoType, Name,
    statements_names,
};

/// The most elements made room for at once. Fewer than fill-counted-appends allows, as a step may
/// throw before the loop appends them all.
const MOST_RESERVED: i64 = 1 << 24;

/// Whether room was made for any loop, which needs `slices` imported.
pub(super) fn reserve_counted_appends(
    declarations: &mut [GoDeclaration],
    structs: &Structs,
) -> bool {
    let reserved = declarations.par_iter_mut().map(|declaration| {
        let types = local_types(declaration, structs);
        let GoDeclaration::Function { body, .. } = declaration else { return false };
        let reassigned = reassigned(body);
        let mut reserving = Reserving { types, reassigned, reserved: false };
        reserving.block(body);
        reserving.reserved
    });
    reserved.reduce(|| false, |one, other| one || other)
}

struct Reserving {
    types: FxHashMap<String, GoType>,
    /// The locals the function assigns after defining them, which a bound may not be.
    reassigned: FxHashSet<String>,
    reserved: bool,
}

impl Walk for Reserving {
    fn block(&mut self, block: &mut Vec<GoStatement>) {
        block.iter_mut().for_each(|statement| self.statement(statement));
        let mut position = 0;
        while position < block.len() {
            match self.room_for(&block[position]) {
                Some(room) => {
                    block.insert(position, room);
                    position += 2;
                    self.reserved = true;
                }
                None => position += 1,
            }
        }
    }
}

impl Reserving {
    /// The growth of the slice the loop appends to at every step, if it is such a loop.
    fn room_for(&self, statement: &GoStatement) -> Option<GoStatement> {
        let (first, end, body) = match statement {
            GoStatement::Counting { start, end, body, .. } => (start.clone(), end, body),
            GoStatement::Range { element, iterable, body, .. } if element == "_" => {
                (GoExpression::Integer(0), iterable, body)
            }
            _ => return None,
        };
        let counted = matches!(statement, GoStatement::Counting { .. });
        if !self.is_bound(&first, counted)
            || !self.is_bound(end, counted)
            || !body.iter().all(stays)
        {
            return None;
        }
        let mut slices = body.iter().filter_map(appended);
        let slice = slices.next()?;
        if slices.next().is_some() || binds(body, slice) {
            return None;
        }
        let steps = match (&first, end) {
            (GoExpression::Integer(0), end) => end.clone(),
            (GoExpression::Integer(first), GoExpression::Integer(end)) => {
                GoExpression::Integer(end.checked_sub(*first)?)
            }
            (first, end) => binary(GoBinaryOperator::Subtract, end.clone(), first.clone()),
        };
        let grown = call(
            GoExpression::qualified(GoPackage::Slices, "Grow"),
            vec![GoExpression::Identifier(slice.to_string()), steps.clone()],
        );
        let grow = GoStatement::Assign {
            targets: vec![GoExpression::Identifier(slice.to_string())],
            values: vec![grown],
        };
        if let (GoExpression::Integer(first), GoExpression::Integer(end)) = (&first, end) {
            let count = end.checked_sub(*first)?;
            return (0 < count && count < MOST_RESERVED).then_some(grow);
        }
        let positive = binary(GoBinaryOperator::LessThan, GoExpression::Integer(0), steps.clone());
        let few = binary(GoBinaryOperator::LessThan, steps, GoExpression::Integer(MOST_RESERVED));
        let mut tests = vec![];
        if !matches!(first, GoExpression::Integer(0)) {
            // The steps are counted apart from `first < end`, as `end - first` may wrap.
            tests.push(binary(GoBinaryOperator::LessThan, first, end.clone()));
        }
        tests.extend([positive, few]);
        let condition = tests
            .into_iter()
            .reduce(|left, right| binary(GoBinaryOperator::LogicalAnd, left, right))
            .expect("tests");
        Some(GoStatement::If { condition, then: vec![grow], otherwise: vec![] })
    }

    /// An Int constant, or an Int local that keeps the value it was defined with. A counted loop's
    /// bound, an Int whatever it reads, may also be a field of a struct such a local holds.
    fn is_bound(&self, bound: &GoExpression, counted: bool) -> bool {
        match bound {
            GoExpression::Integer(_) => true,
            GoExpression::Identifier(name) => {
                self.types.get(name) == Some(&GoType::Int) && !self.reassigned.contains(name)
            }
            GoExpression::Field { value, .. } if counted => self.is_kept_struct(value),
            GoExpression::Conversion { type_: GoType::Int, value } if counted => {
                self.is_bound(value, counted)
            }
            _ => false,
        }
    }

    /// A struct, not a pointer to one, that a local keeps from its definition on, or a field of one.
    fn is_kept_struct(&self, value: &GoExpression) -> bool {
        match value {
            GoExpression::Identifier(name) => {
                let struct_ =
                    matches!(self.types.get(name), Some(GoType::Named(_) | GoType::Struct(_)));
                struct_ && !self.reassigned.contains(name)
            }
            GoExpression::Field { value, .. } => self.is_kept_struct(value),
            _ => false,
        }
    }
}

/// Whether the statements bind the name anywhere: a slice the loop body defines is a new one at
/// every step, not one in scope before the loop.
fn binds(body: &[GoStatement], name: &str) -> bool {
    let mut bound = false;
    statements_names(&mut body.to_vec(), &mut |each| {
        if let Name::Binder(binder) = each {
            bound |= binder == name;
        }
    });
    bound
}

/// The locals the statements assign or take the address of, anywhere, closures included.
fn reassigned(body: &[GoStatement]) -> FxHashSet<String> {
    let mut written = FxHashSet::default();
    statements_names(&mut body.to_vec(), &mut |name| {
        if let Name::Written(name) = name {
            written.insert(name.clone());
        }
    });
    written
}

/// Whether the statement runs on to the next step: it neither leaves the loop, returns nor skips
/// to the next step, at any depth outside a function literal.
fn stays(statement: &GoStatement) -> bool {
    let mut jumps = Jumps(false);
    jumps.statement(&mut statement.clone());
    !jumps.0
}

struct Jumps(bool);

impl Walk for Jumps {
    fn statement(&mut self, statement: &mut GoStatement) {
        match statement {
            GoStatement::Continue
            | GoStatement::Break
            | GoStatement::BreakTo(_)
            | GoStatement::Return(_)
            | GoStatement::LabeledLoop { .. } => self.0 = true,
            statement => go_traversal::statement(self, statement),
        }
    }

    fn expression(&mut self, _: &mut GoExpression) {}
}

/// The slice of `xs = append(xs, x)`, of one element.
fn appended(statement: &GoStatement) -> Option<&str> {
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
    appends.then_some(slice.as_str())
}
