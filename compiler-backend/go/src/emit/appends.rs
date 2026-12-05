//! An element a loop appends to a slice, here of ints, is written by index into room the slice
//! doubles:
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
//! The room a slice first gets is [`FIRST_ROOM_BYTES`] of its elements, sixteen ints or a hundred
//! and twenty-eight bytes, so that a short slice is not copied at every element; a slice of
//! structs, or of elements whose size the declaration does not tell, gets room for one more. A
//! short slice of large elements that ends up in a long-lived value then keeps little room: a
//! lexer that collects the one or two comments after each token into its tokens held room for
//! sixteen with each.
//!
//! An `append` that one assignment makes together with others, `state, xs = state+1, append(xs,
//! state)`, is written first and the others after it, when they do not read the slice: the
//! element is still taken before any of them is assigned.

use rustc_hash::FxHashMap;

use crate::go_traversal::{self, Walk};
use crate::syntax::{
    GoBinaryOperator, GoBuiltin, GoDeclaration, GoExpression, GoPackage, GoStatement, GoType,
    GoUnaryOperator,
};

use super::build::{binary, builtin_call, call, length};

/// The bytes of room a slice without any gets, so that a short one is not copied at every
/// element.
const FIRST_ROOM_BYTES: usize = 128;

/// Whether any append was written by index, which needs `slices` imported.
pub(super) fn write_appends_in_loops_by_index(declarations: &mut [GoDeclaration]) -> bool {
    let mut loops = Loops { depth: 0, written: false, types: FxHashMap::default() };
    for declaration in declarations {
        if let GoDeclaration::Function { parameters, .. } = declaration {
            for (name, type_) in parameters.iter() {
                loops.declare(name, type_);
            }
        }
        go_traversal::declaration(&mut loops, declaration);
    }
    loops.written
}

struct Loops {
    depth: usize,
    written: bool,
    /// The type a declaration spells for each name.
    types: FxHashMap<String, GoType>,
}

impl Loops {
    fn declare(&mut self, name: &str, type_: &GoType) {
        self.types.insert(name.to_string(), type_.clone());
    }

    /// The type a defined value spells: a literal's, a conversion's, a `make`'s, or that of
    /// a name it copies or a pointer it reads through.
    fn spelled_type(&self, value: &GoExpression) -> Option<GoType> {
        match value {
            GoExpression::Composite { type_, .. } | GoExpression::Conversion { type_, .. } => {
                Some(type_.clone())
            }
            GoExpression::Call { function, arguments } if function.is_builtin(GoBuiltin::Make) => {
                match arguments.first() {
                    Some(GoExpression::Type(type_)) => Some(type_.clone()),
                    _ => None,
                }
            }
            GoExpression::Identifier(name) => self.types.get(name).cloned(),
            GoExpression::Unary { operator: GoUnaryOperator::Dereference, operand } => {
                match self.spelled_type(operand)? {
                    GoType::Pointer(pointed) => Some(*pointed),
                    _ => None,
                }
            }
            _ => None,
        }
    }

    /// The room a full slice named `slice` gains beyond its length.
    fn room(&self, slice: &str) -> i64 {
        let size = match self.types.get(slice) {
            Some(GoType::Slice(element)) => element_size(element),
            _ => None,
        };
        let room = size.map_or(1, |size| (FIRST_ROOM_BYTES / size.max(1)).max(1));
        room as i64
    }
}

/// The bytes Go gives an element of the type, when the type tells.
fn element_size(type_: &GoType) -> Option<usize> {
    match type_ {
        GoType::Bool => Some(1),
        GoType::Rune => Some(4),
        GoType::Int | GoType::Float64 | GoType::Pointer(_) | GoType::Map(..) => Some(8),
        GoType::Function { .. } => Some(8),
        GoType::String | GoType::Any | GoType::Erased(_) => Some(16),
        GoType::Slice(_) => Some(24),
        GoType::EmptyStruct => Some(0),
        GoType::Named(name) => match name.as_str() {
            "byte" | "uint8" | "int8" => Some(1),
            "int16" | "uint16" => Some(2),
            "int32" | "uint32" | "float32" => Some(4),
            "int64" | "uint64" | "uintptr" | "complex64" => Some(8),
            _ => None,
        },
        _ => None,
    }
}

impl Walk for Loops {
    fn expression(&mut self, value: &mut GoExpression) {
        if let GoExpression::Function { parameters, .. } = value {
            for (name, type_) in parameters.iter() {
                self.declare(name, type_);
            }
            let outer = std::mem::replace(&mut self.depth, 0);
            go_traversal::expression(self, value);
            self.depth = outer;
        } else {
            go_traversal::expression(self, value);
        }
    }

    fn statement(&mut self, statement: &mut GoStatement) {
        match statement {
            GoStatement::Variable { name, type_, .. } => self.declare(name, type_),
            GoStatement::Define { names, values } if names.len() == values.len() => {
                for (name, value) in names.iter().zip(values.iter()) {
                    match self.spelled_type(value) {
                        Some(type_) => self.declare(name, &type_),
                        None => _ = self.types.remove(name),
                    }
                }
            }
            _ => {}
        }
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
            *body = std::mem::take(body)
                .into_iter()
                .flat_map(|statement| written_by_index(statement, |slice| self.room(slice)))
                .collect();
            self.written = true;
        }
    }
}

/// The statements that write a looped append by index, else the statement itself.
fn written_by_index(statement: GoStatement, room: impl Fn(&str) -> i64) -> Vec<GoStatement> {
    let Some(position) = appended(&statement) else { return vec![statement] };
    let GoStatement::Assign { mut targets, mut values } = statement else { unreachable!() };
    let target = targets.remove(position);
    let GoExpression::Call { mut arguments, .. } = values.remove(position) else { unreachable!() };
    let element = arguments.pop().expect("an append of one element");
    let GoExpression::Identifier(slice) = target else { unreachable!() };
    let mut statements = pushed(&slice, element, room(&slice));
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

pub(super) fn appends_one_to(value: &GoExpression, slice: &str) -> bool {
    let GoExpression::Call { function, arguments } = value else { return false };
    function.is_builtin(GoBuiltin::Append)
        && matches!(arguments.as_slice(),
            [GoExpression::Identifier(onto), element]
                if onto == slice && !matches!(element, GoExpression::Spread(_)))
}

fn pushed(slice: &str, element: GoExpression, room: i64) -> Vec<GoStatement> {
    let named = GoExpression::Identifier(slice.to_string());
    let more = binary(GoBinaryOperator::Add, length(named), GoExpression::Integer(room));
    pushed_into(slice, element, more)
}

/// The statements that write `element` by index after `slice`'s last one, growing it by `more`
/// elements first when it has no room left.
pub(super) fn pushed_into(
    slice: &str,
    element: GoExpression,
    more: GoExpression,
) -> Vec<GoStatement> {
    let named = || GoExpression::Identifier(slice.to_string());
    let capacity = builtin_call(GoBuiltin::Cap, vec![named()]);
    let full = binary(GoBinaryOperator::Equal, length(named()), capacity);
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
