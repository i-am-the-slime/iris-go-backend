//! purescript-int32's `Int32`s as Go's `int32`, which the library's Go declares them as.
//!
//! Go's operators on `int32` wrap at 32 bits as the library's JavaScript does, so an operation
//! is the operator itself: `hash * 16777619`, `hash ^ int32(byte)`, `bits << (count & 31)`.
//! Go checks constant expressions for overflow instead, so an operation whose operands are all
//! constants is worked out here, with wrapping, and written as one constant, `int32(-2128831035)`.

use super::{Emitter, binary, call};
use crate::primitives::Int32Operation;
use crate::syntax::{GoBinaryOperator, GoExpression, GoPackage, GoType, GoUnaryOperator};

impl<'p, Q> Emitter<'p, '_, '_, Q>
where
    Q: checking::ExternalQueries,
{
    pub(super) fn int32_operation(
        &mut self,
        operation: Int32Operation,
        mut values: Vec<GoExpression>,
    ) -> GoExpression {
        use Int32Operation as Operation;
        if let Some(folded) = self.int32_folded(operation, &values) {
            return folded;
        }
        match operation {
            Operation::Constant(value) => int32_literal(i64::from(value)),
            Operation::FromInt => converted("int32", values.remove(0)),
            Operation::ToInt => {
                GoExpression::Conversion { type_: GoType::Int, value: Box::new(values.remove(0)) }
            }
            Operation::ToNumber => GoExpression::Conversion {
                type_: GoType::Float64,
                value: Box::new(values.remove(0)),
            },
            Operation::ToUnsignedNumber => GoExpression::Conversion {
                type_: GoType::Float64,
                value: Box::new(converted("uint32", values.remove(0))),
            },
            Operation::Add => arithmetic(GoBinaryOperator::Add, values),
            Operation::Subtract => arithmetic(GoBinaryOperator::Subtract, values),
            Operation::Multiply => arithmetic(GoBinaryOperator::Multiply, values),
            Operation::Quotient => self.int32_euclidean("IntDiv", values),
            Operation::Remainder => self.int32_euclidean("IntMod", values),
            Operation::And => arithmetic(GoBinaryOperator::BitwiseAnd, values),
            Operation::Or => arithmetic(GoBinaryOperator::BitwiseOr, values),
            Operation::Xor => arithmetic(GoBinaryOperator::BitwiseXor, values),
            Operation::Equal => arithmetic(GoBinaryOperator::Equal, values),
            Operation::ShiftLeft => shifted(GoBinaryOperator::ShiftLeft, values),
            Operation::ShiftRight => shifted(GoBinaryOperator::ShiftRight, values),
            Operation::ZeroFillShiftRight => {
                let count = shift_count(values.remove(1));
                let unsigned = converted("uint32", values.remove(0));
                converted("int32", binary(GoBinaryOperator::ShiftRight, unsigned, count))
            }
            Operation::RotateLeft => {
                let count = shift_count(values.remove(1));
                let unsigned = converted("uint32", values.remove(0));
                let rotate = self.qualified(GoPackage::MathBits, "RotateLeft32");
                converted("int32", call(rotate, vec![unsigned, count]))
            }
            Operation::Complement => GoExpression::Unary {
                operator: GoUnaryOperator::Complement,
                operand: Box::new(values.remove(0)),
            },
            Operation::PopulationCount => {
                let ones = self.qualified(GoPackage::MathBits, "OnesCount32");
                call(ones, vec![converted("uint32", values.remove(0))])
            }
        }
    }

    /// The operation on constant operands, as one constant.
    fn int32_folded(
        &mut self,
        operation: Int32Operation,
        values: &[GoExpression],
    ) -> Option<GoExpression> {
        use Int32Operation as Operation;
        let constants: Option<Vec<i64>> = values.iter().map(constant).collect();
        let constants = constants?;
        Some(match operation {
            Operation::ToNumber => self.number_constant(f64::from(constants[0] as i32)),
            Operation::ToUnsignedNumber => {
                self.number_constant(f64::from(constants[0] as i32 as u32))
            }
            Operation::Equal => GoExpression::Boolean(constants[0] == constants[1]),
            Operation::ToInt | Operation::PopulationCount => {
                GoExpression::Integer(operation.evaluate(&constants)?)
            }
            operation => int32_literal(operation.evaluate(&constants)?),
        })
    }

    /// `div` and `mod` as Int's, on the Int32s widened to Ints: Euclidean, zero for a zero
    /// divisor, and the lowest Int32 divided by -1 is 2147483648, which wraps back to it.
    fn int32_euclidean(&mut self, name: &str, values: Vec<GoExpression>) -> GoExpression {
        let widened = values.into_iter().map(|value| match constant(&value) {
            Some(value) => GoExpression::Integer(value),
            None => GoExpression::Conversion { type_: GoType::Int, value: Box::new(value) },
        });
        let function = self.qualified(GoPackage::Prim, name);
        converted("int32", call(function, widened.collect()))
    }
}

/// A binary operator on two Int32s, or an Int32 and a constant, which Go gives the other
/// operand's type. Adding a negative constant subtracts it, `hash - 430675100`, and the other
/// way round.
fn arithmetic(operator: GoBinaryOperator, mut values: Vec<GoExpression>) -> GoExpression {
    let right = values.pop().expect("invariant violated: binary operator arity");
    let left = values.pop().expect("invariant violated: binary operator arity");
    let opposite = match operator {
        GoBinaryOperator::Add => Some(GoBinaryOperator::Subtract),
        GoBinaryOperator::Subtract => Some(GoBinaryOperator::Add),
        _ => None,
    };
    match (constant(&left), constant(&right), opposite) {
        (None, Some(right), Some(opposite)) if right < 0 && right > i64::from(i32::MIN) => {
            binary(opposite, left, GoExpression::Integer(-right))
        }
        (None, Some(right), _) => binary(operator, left, GoExpression::Integer(right)),
        (Some(left), None, _) => binary(operator, GoExpression::Integer(left), right),
        _ => binary(operator, left, right),
    }
}

/// A shift of an Int32 by an Int count, which JavaScript takes modulo 32.
fn shifted(operator: GoBinaryOperator, mut values: Vec<GoExpression>) -> GoExpression {
    let count = shift_count(values.remove(1));
    binary(operator, values.remove(0), count)
}

fn shift_count(count: GoExpression) -> GoExpression {
    match constant(&count) {
        Some(count) => GoExpression::Integer(count & 31),
        None => binary(GoBinaryOperator::BitwiseAnd, count, GoExpression::Integer(31)),
    }
}

fn converted(type_: &str, value: GoExpression) -> GoExpression {
    GoExpression::Conversion { type_: GoType::Named(type_.into()), value: Box::new(value) }
}

/// `int32(-5)`: an Int32 constant.
fn int32_literal(value: i64) -> GoExpression {
    converted("int32", GoExpression::Integer(value))
}

/// The value of an Int32 constant `int32_literal` wrote, or of an Int constant.
fn constant(expression: &GoExpression) -> Option<i64> {
    match expression {
        GoExpression::Integer(value) => Some(*value),
        GoExpression::Unary { operator: GoUnaryOperator::Negate, operand } => match **operand {
            GoExpression::Integer(value) => value.checked_neg(),
            _ => None,
        },
        GoExpression::Conversion { type_: GoType::Named(type_), value } if type_ == "int32" => {
            constant(value)
        }
        _ => None,
    }
}
