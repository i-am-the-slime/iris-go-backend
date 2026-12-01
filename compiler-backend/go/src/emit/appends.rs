//! An element a loop appends to a slice is written by index into room the slice doubles:
//!
//! ```go
//! if len(xs) == cap(xs) {
//!     xs = slices.Grow(xs, len(xs)+16)
//! }
//! xs = xs[:len(xs)+1]
//! xs[len(xs)-1] = x
//! ```
//!
//! instead of `xs = append(xs, x)`. Go compiles an `append` in a loop to a growth test, a call
//! and a write of the length that take about twice the cycles of the indexed write, and grows a
//! large slice by a quarter at a time, copying it ever more often. Both write the same element
//! into the same array whenever there is room, so a slice that shares its array with another one
//! sees the same writes either way.
//!
//! An `append` that one assignment makes together with others, `state, xs = state+1, append(xs,
//! state)`, is written first and the others after it, when they do not read the slice: the
//! element is still taken before any of them is assigned.

use crate::go_traversal::{self, Walk};
use crate::syntax::{
    GoBinaryOperator, GoBuiltin, GoDeclaration, GoExpression, GoPackage, GoStatement,
};

use super::build::{binary, builtin_call, call, length};

/// The room a slice without any gets, so that a short one is not copied at every element.
const FIRST_ROOM: i64 = 16;

/// Whether any append was written by index, which needs `slices` imported.
pub(super) fn write_appends_in_loops_by_index(declarations: &mut [GoDeclaration]) -> bool {
    let mut loops = Loops { depth: 0, written: false };
    for declaration in declarations {
        go_traversal::declaration(&mut loops, declaration);
    }
    loops.written
}

struct Loops {
    depth: usize,
    written: bool,
}

impl Walk for Loops {
    fn expression(&mut self, value: &mut GoExpression) {
        if matches!(value, GoExpression::Function { .. }) {
            let outer = std::mem::replace(&mut self.depth, 0);
            go_traversal::expression(self, value);
            self.depth = outer;
        } else {
            go_traversal::expression(self, value);
        }
    }

    fn statement(&mut self, statement: &mut GoStatement) {
        let is_loop = matches!(
            statement,
            GoStatement::Loop(_)
                | GoStatement::LabeledLoop { .. }
                | GoStatement::Range { .. }
                | GoStatement::Counting { .. }
                | GoStatement::CountingDown { .. }
        );
        self.depth += usize::from(is_loop);
        go_traversal::statement(self, statement);
        self.depth -= usize::from(is_loop);
    }

    fn block(&mut self, body: &mut Vec<GoStatement>) {
        body.iter_mut().for_each(|statement| self.statement(statement));
        if self.depth > 0 && body.iter().any(|statement| appended(statement).is_some()) {
            *body = std::mem::take(body).into_iter().flat_map(written_by_index).collect();
            self.written = true;
        }
    }
}

/// The statements that write a looped append by index, else the statement itself.
fn written_by_index(statement: GoStatement) -> Vec<GoStatement> {
    let Some(position) = appended(&statement) else { return vec![statement] };
    let GoStatement::Assign { mut targets, mut values } = statement else { unreachable!() };
    let target = targets.remove(position);
    let GoExpression::Call { mut arguments, .. } = values.remove(position) else { unreachable!() };
    let element = arguments.pop().expect("an append of one element");
    let GoExpression::Identifier(slice) = target else { unreachable!() };
    let mut statements = pushed(&slice, element);
    if !targets.is_empty() {
        statements.push(GoStatement::Assign { targets, values });
    }
    statements
}

/// The position, among an assignment's, of `xs = append(xs, x)` whose element and other values do
/// not read the slice: it is lengthened before the element is written into it.
fn appended(statement: &GoStatement) -> Option<usize> {
    let GoStatement::Assign { targets, values } = statement else { return None };
    if targets.len() != values.len() {
        return None;
    }
    let names: Option<Vec<&str>> = targets
        .iter()
        .map(|target| match target {
            GoExpression::Identifier(name) => Some(name.as_str()),
            _ => None,
        })
        .collect();
    let names = names?;
    let position =
        values.iter().zip(&names).position(|(value, name)| appends_one_to(value, name))?;
    let GoExpression::Call { arguments, .. } = &values[position] else { return None };
    let element = &arguments[1];
    let slice = names[position];
    let others_read_slice =
        values.iter().enumerate().any(|(index, value)| index != position && reads(value, slice));
    (!reads(element, slice) && !others_read_slice).then_some(position)
}

fn appends_one_to(value: &GoExpression, slice: &str) -> bool {
    let GoExpression::Call { function, arguments } = value else { return false };
    function.is_builtin(GoBuiltin::Append)
        && matches!(arguments.as_slice(),
            [GoExpression::Identifier(onto), element]
                if onto == slice && !matches!(element, GoExpression::Spread(_)))
}

fn pushed(slice: &str, element: GoExpression) -> Vec<GoStatement> {
    let named = || GoExpression::Identifier(slice.to_string());
    let room = builtin_call(GoBuiltin::Cap, vec![named()]);
    let full = binary(GoBinaryOperator::Equal, length(named()), room);
    let more = binary(GoBinaryOperator::Add, length(named()), GoExpression::Integer(FIRST_ROOM));
    let grown = call(GoExpression::qualified(GoPackage::Slices, "Grow"), vec![named(), more]);
    let grow = GoStatement::Assign { targets: vec![named()], values: vec![grown] };
    let longer = binary(GoBinaryOperator::Add, length(named()), GoExpression::Integer(1));
    let lengthened =
        GoExpression::Slice { value: Box::new(named()), low: None, high: Some(Box::new(longer)) };
    let last = binary(GoBinaryOperator::Subtract, length(named()), GoExpression::Integer(1));
    let at_last = GoExpression::Index { value: Box::new(named()), index: Box::new(last) };
    vec![
        GoStatement::If { condition: full, then: vec![grow], otherwise: vec![] },
        GoStatement::Assign { targets: vec![named()], values: vec![lengthened] },
        GoStatement::Assign { targets: vec![at_last], values: vec![element] },
    ]
}

fn reads(value: &GoExpression, name: &str) -> bool {
    let mut reading = Reading { name, found: false };
    reading.expression(&mut value.clone());
    reading.found
}

struct Reading<'a> {
    name: &'a str,
    found: bool,
}

impl Walk for Reading<'_> {
    fn expression(&mut self, value: &mut GoExpression) {
        if matches!(value, GoExpression::Identifier(name) if name == self.name) {
            self.found = true;
        }
        go_traversal::expression(self, value);
    }
}
