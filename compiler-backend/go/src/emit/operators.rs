use super::{Emitter, binary, builtin_call, call, negated};
use crate::foreign::{Comparison, Operator};
use crate::numeric::fold_bitwise;
use crate::syntax::{
    GoBinaryOperator, GoBuiltin, GoExpression, GoPackage, GoType, GoUnaryOperator,
};

impl<'q, Q> Emitter<'_, '_, 'q, Q>
where
    Q: checking::ExternalQueries,
{
    fn fold_number(
        &mut self,
        operator: Operator,
        left: &GoExpression,
        right: &GoExpression,
    ) -> Option<GoExpression> {
        let fold: fn(f64, f64) -> f64 = match operator {
            Operator::NumberAdd => |left, right| left + right,
            Operator::NumberSubtract => |left, right| left - right,
            Operator::NumberMultiply => |left, right| left * right,
            Operator::NumberDivide => |left, right| left / right,
            _ => return None,
        };
        let folded = fold(float_constant(left)?, float_constant(right)?);
        Some(self.number_constant(folded))
    }

    pub(super) fn number_constant(&mut self, value: f64) -> GoExpression {
        if value.is_nan() {
            return call(self.qualified(GoPackage::Math, "NaN"), vec![]);
        }
        if value.is_infinite() {
            let sign = if value < 0.0 { -1 } else { 1 };
            return call(self.qualified(GoPackage::Math, "Inf"), vec![GoExpression::Integer(sign)]);
        }
        if value == 0.0 && value.is_sign_negative() {
            let zero = GoExpression::Integer(0);
            return call(
                self.qualified(GoPackage::Math, "Copysign"),
                vec![zero, GoExpression::Integer(-1)],
            );
        }
        GoExpression::Float(format!("{value:?}"))
    }

    pub(super) fn string_ordering(
        &mut self,
        comparison: Comparison,
        values: Vec<GoExpression>,
    ) -> GoExpression {
        // Go orders strings by their UTF-8 bytes, which is the order of code points; PureScript
        // by UTF-16 code units, which agrees but between a character past U+FFFF and one from
        // U+E000. Text below U+D800 has neither, so each order meets it the same way.
        let below_surrogates = |value: &GoExpression| matches!(value, GoExpression::String(text) if text.chars().all(|character| character <= '\u{D7FF}'));
        if values.iter().any(below_surrogates) {
            return self.operator(Operator::Compare(comparison), values);
        }
        let function = self.qualified(GoPackage::Prim, "CompareString");
        let ordering = call(function, values);
        let zero = GoExpression::Integer(0);
        self.operator(Operator::Compare(comparison), vec![ordering, zero])
    }

    pub(super) fn operator(
        &mut self,
        operator: Operator,
        mut values: Vec<GoExpression>,
    ) -> GoExpression {
        let unary = |operator: GoUnaryOperator, values: &mut Vec<GoExpression>| {
            GoExpression::Unary { operator, operand: Box::new(values.remove(0)) }
        };
        if operator.arity() == 1 {
            return match operator {
                Operator::NumberNegate => match float_constant(&values[0]) {
                    Some(value) => self.number_constant(-value),
                    None => negated(values.remove(0)),
                },
                Operator::IntNegate => match int_constant(&values[0]) {
                    Some(value) => GoExpression::Integer(value.wrapping_neg()),
                    None => negated(values.remove(0)),
                },
                Operator::BooleanNot => super::conditions::negated(&values.remove(0)),
                Operator::ArrayLength => builtin_call(GoBuiltin::Len, values),
                Operator::IntToNumber => GoExpression::Conversion {
                    type_: GoType::Float64,
                    value: Box::new(values.remove(0)),
                },
                Operator::IntComplement => unary(GoUnaryOperator::Complement, &mut values),
                Operator::IntPopulationCount => match int_constant(&values[0]) {
                    Some(value) => GoExpression::Integer(i64::from(value.count_ones())),
                    None => match below_lowest_set_bit(&values[0]) {
                        Some(word) => self.trailing_zeros(word),
                        None => self.ones_count(values.remove(0)),
                    },
                },
                _ => unreachable!(),
            };
        }
        let right = values.pop().expect("invariant violated: binary operator arity");
        let left = values.pop().expect("invariant violated: binary operator arity");
        if let Operator::ArrayIndex = operator {
            return GoExpression::Index { value: Box::new(left), index: Box::new(right) };
        }
        if let Operator::StringAppend = operator {
            return self.string_append(left, right);
        }
        if let Some(bitwise) = bitwise(operator, left.clone(), right.clone()) {
            return bitwise;
        }
        if let Operator::IntMultiply = operator {
            // int multiplication wraps, as PureScript's Int does in Go.
            if let (Some(x), Some(y)) = (int_constant(&left), int_constant(&right)) {
                return GoExpression::Integer(x.wrapping_mul(y));
            }
            return binary(GoBinaryOperator::Multiply, left, right);
        }
        let wrapping: Option<fn(i64, i64) -> i64> = match operator {
            Operator::IntAdd => Some(i64::wrapping_add),
            Operator::IntSubtract => Some(i64::wrapping_sub),
            _ => None,
        };
        // Go would reject a constant sum past int's range, where the Int wraps.
        if let (Some(wrapping), Some(x), Some(y)) =
            (wrapping, int_constant(&left), int_constant(&right))
        {
            return GoExpression::Integer(wrapping(x, y));
        }
        if let Some(folded) = self.fold_number(operator, &left, &right) {
            return folded;
        }
        if let Operator::NumberDivide = operator
            && is_untyped_constant(&left)
            && is_untyped_constant(&right)
        {
            let left = GoExpression::Conversion { type_: GoType::Float64, value: Box::new(left) };
            return binary(GoBinaryOperator::Divide, left, right);
        }
        // Go folds untyped constants exactly; JavaScript rounds every step.
        let left = match operator {
            Operator::NumberAdd | Operator::NumberSubtract | Operator::NumberMultiply
                if is_untyped_constant(&left) && is_untyped_constant(&right) =>
            {
                GoExpression::Conversion { type_: GoType::Float64, value: Box::new(left) }
            }
            _ => left,
        };
        let negated_opposite = match operator {
            Operator::Compare(Comparison::GreaterThanOrUnordered) => {
                Some(GoBinaryOperator::LessThanOrEqual)
            }
            Operator::Compare(Comparison::GreaterThanOrEqualOrUnordered) => {
                Some(GoBinaryOperator::LessThan)
            }
            _ => None,
        };
        if let Some(folded) = folded_test(operator, &left, &right) {
            return folded;
        }
        if let Some(opposite) = negated_opposite {
            let opposite = binary(opposite, left, right);
            return GoExpression::Unary {
                operator: GoUnaryOperator::Not,
                operand: Box::new(opposite),
            };
        }
        let go_operator = match operator {
            Operator::IntAdd | Operator::NumberAdd | Operator::StringAppend => {
                GoBinaryOperator::Add
            }
            Operator::IntSubtract | Operator::NumberSubtract => GoBinaryOperator::Subtract,
            Operator::NumberMultiply => GoBinaryOperator::Multiply,
            Operator::NumberDivide => GoBinaryOperator::Divide,
            Operator::BooleanAnd => GoBinaryOperator::LogicalAnd,
            Operator::BooleanOr => GoBinaryOperator::LogicalOr,
            Operator::Compare(comparison) => match comparison {
                Comparison::Equal => GoBinaryOperator::Equal,
                Comparison::NotEqual => GoBinaryOperator::NotEqual,
                Comparison::LessThan => GoBinaryOperator::LessThan,
                Comparison::LessThanOrEqual => GoBinaryOperator::LessThanOrEqual,
                Comparison::GreaterThan => GoBinaryOperator::GreaterThan,
                Comparison::GreaterThanOrEqual => GoBinaryOperator::GreaterThanOrEqual,
                Comparison::GreaterThanOrUnordered | Comparison::GreaterThanOrEqualOrUnordered => {
                    unreachable!()
                }
            },
            _ => unreachable!(),
        };
        binary(go_operator, left, right)
    }
}

/// The Data.Int.Bits operators on Go's `int`: shift counts are taken modulo its width, as
/// JavaScript takes them modulo 32, and `zshr` shifts the unsigned bits. Constant operands are
/// folded at 64 bits.
fn bitwise(operator: Operator, left: GoExpression, right: GoExpression) -> Option<GoExpression> {
    let go_operator = match operator {
        Operator::IntAnd => GoBinaryOperator::BitwiseAnd,
        Operator::IntOr => GoBinaryOperator::BitwiseOr,
        Operator::IntXor => GoBinaryOperator::BitwiseXor,
        Operator::IntShiftLeft => GoBinaryOperator::ShiftLeft,
        Operator::IntShiftRight | Operator::IntZeroFillShiftRight => GoBinaryOperator::ShiftRight,
        _ => return None,
    };
    if let (Some(x), Some(y)) = (int_constant(&left), int_constant(&right)) {
        return Some(GoExpression::Integer(fold_bitwise(operator, x, y)));
    }
    let shifts = !matches!(operator, Operator::IntAnd | Operator::IntOr | Operator::IntXor);
    if !shifts {
        return Some(binary(go_operator, left, right));
    }
    let count = match int_constant(&right) {
        Some(count) => GoExpression::Integer(count & 63),
        None => binary(GoBinaryOperator::BitwiseAnd, right, GoExpression::Integer(63)),
    };
    if let Operator::IntZeroFillShiftRight = operator {
        // Go rejects `uint(c)` for a negative constant `c`, so its bits are spelled as a `uint`.
        let unsigned = match int_constant(&left) {
            Some(x) if x < 0 => GoExpression::Identifier((x as u64).to_string()),
            Some(x) => GoExpression::Integer(x),
            None => left,
        };
        let unsigned = GoExpression::Conversion {
            type_: GoType::Named("uint".into()),
            value: Box::new(unsigned),
        };
        return Some(GoExpression::Conversion {
            type_: GoType::Int,
            value: Box::new(binary(go_operator, unsigned, count)),
        });
    }
    let left = match is_untyped_constant(&left) {
        true => GoExpression::Conversion { type_: GoType::Int, value: Box::new(left) },
        false => left,
    };
    Some(binary(go_operator, left, count))
}

pub(super) fn float_constant(expression: &GoExpression) -> Option<f64> {
    match expression {
        GoExpression::Integer(value) => Some(*value as f64),
        GoExpression::Float(value) => value.parse().ok(),
        GoExpression::Unary { operator: GoUnaryOperator::Negate, operand } => {
            float_constant(operand).map(|value| -value)
        }
        _ => None,
    }
}

fn int_constant(expression: &GoExpression) -> Option<i64> {
    match expression {
        GoExpression::Integer(value) => Some(*value),
        GoExpression::Unary { operator: GoUnaryOperator::Negate, operand } => {
            match operand.as_ref() {
                GoExpression::Integer(value) => value.checked_neg(),
                _ => None,
            }
        }
        _ => None,
    }
}

pub(super) fn is_untyped_constant(expression: &GoExpression) -> bool {
    match expression {
        GoExpression::Integer(_) | GoExpression::Float(_) | GoExpression::Rune(_) => true,
        GoExpression::Identifier(_) => expression.is_nil(),
        GoExpression::Unary { operand, .. } => is_untyped_constant(operand),
        GoExpression::Binary { left, right, .. } => {
            is_untyped_constant(left) && is_untyped_constant(right)
        }
        _ => false,
    }
}

/// An integer literal, negated or not, which Go types as an `int` where nothing else types it.
pub(super) fn is_integer_constant(expression: &GoExpression) -> bool {
    match expression {
        GoExpression::Integer(_) => true,
        GoExpression::Unary { operator: GoUnaryOperator::Negate, operand } => {
            matches!(operand.as_ref(), GoExpression::Integer(_))
        }
        _ => false,
    }
}

impl<'q, Q> Emitter<'_, '_, 'q, Q>
where
    Q: checking::ExternalQueries,
{
    /// `bits.OnesCount(uint(value))`: the set bits of the Int's two's complement.
    fn ones_count(&mut self, value: GoExpression) -> GoExpression {
        let ones = self.qualified(GoPackage::MathBits, "OnesCount");
        let unsigned = GoExpression::Conversion {
            type_: GoType::Named("uint".into()),
            value: Box::new(value),
        };
        call(ones, vec![unsigned])
    }

    /// `bits.TrailingZeros(uint(word))`: how many zeros end the Int's two's complement bits.
    fn trailing_zeros(&mut self, word: GoExpression) -> GoExpression {
        let zeros = self.qualified(GoPackage::MathBits, "TrailingZeros");
        let unsigned =
            GoExpression::Conversion { type_: GoType::Named("uint".into()), value: Box::new(word) };
        call(zeros, vec![unsigned])
    }
}

/// The word whose trailing zeros `value` sets, when it is `(word & -word) - 1` or
/// `^word & (word - 1)`: the ones below the lowest set bit, all of them when the word is zero.
/// Counting them counts the word's trailing zeros, at zero too, so a population count of
/// either is one `bits.TrailingZeros`. The word is a variable, so naming it once is the same.
fn below_lowest_set_bit(value: &GoExpression) -> Option<GoExpression> {
    let GoExpression::Binary { operator, left, right } = value else { return None };
    let word = match operator {
        GoBinaryOperator::Subtract if int_constant(right) == Some(1) => lowest_set_bit(left)?,
        GoBinaryOperator::BitwiseAnd => one_less_than_complement(left, right)
            .or_else(|| one_less_than_complement(right, left))?,
        _ => return None,
    };
    matches!(word, GoExpression::Identifier(_)).then(|| word.clone())
}

/// The word of `word & -word`, either way round.
fn lowest_set_bit(value: &GoExpression) -> Option<&GoExpression> {
    let GoExpression::Binary { operator: GoBinaryOperator::BitwiseAnd, left, right } = value else {
        return None;
    };
    let negation_of = |negated: &GoExpression, word: &GoExpression| matches!(negated, GoExpression::Unary { operator: GoUnaryOperator::Negate, operand } if **operand == *word);
    if negation_of(right, left) {
        Some(left)
    } else if negation_of(left, right) {
        Some(right)
    } else {
        None
    }
}

/// The word of `^word & (word - 1)`, given its two sides.
fn one_less_than_complement<'e>(
    complemented: &'e GoExpression,
    one_less: &GoExpression,
) -> Option<&'e GoExpression> {
    let GoExpression::Unary { operator: GoUnaryOperator::Complement, operand: word } = complemented
    else {
        return None;
    };
    let is_one_less = matches!(one_less, GoExpression::Binary { operator: GoBinaryOperator::Subtract, left, right } if **left == **word && int_constant(right) == Some(1));
    is_one_less.then_some(word.as_ref())
}

/// A comparison of two Int constants, or `&&` and `||` with a constant side, as the Boolean or
/// the side it comes to: Go rejects some code under a test that cannot hold, such as an index
/// `xs[-10]` that a fold unrolled into a constant, so such a test is decided here.
fn folded_test(
    operator: Operator,
    left: &GoExpression,
    right: &GoExpression,
) -> Option<GoExpression> {
    let boolean = |value: &GoExpression| match value.unattributed() {
        GoExpression::Boolean(value) => Some(*value),
        _ => None,
    };
    match operator {
        Operator::Compare(comparison) => {
            let (x, y) = (int_constant(left.unattributed())?, int_constant(right.unattributed())?);
            let holds = match comparison {
                Comparison::Equal => x == y,
                Comparison::NotEqual => x != y,
                Comparison::LessThan => x < y,
                Comparison::LessThanOrEqual => x <= y,
                Comparison::GreaterThan | Comparison::GreaterThanOrUnordered => x > y,
                Comparison::GreaterThanOrEqual | Comparison::GreaterThanOrEqualOrUnordered => {
                    x >= y
                }
            };
            Some(GoExpression::Boolean(holds))
        }
        Operator::BooleanAnd => match (boolean(left), boolean(right)) {
            (Some(false), _) | (_, Some(false)) => Some(GoExpression::Boolean(false)),
            (Some(true), _) => Some(right.clone()),
            (_, Some(true)) => Some(left.clone()),
            _ => None,
        },
        Operator::BooleanOr => match (boolean(left), boolean(right)) {
            (Some(true), _) | (_, Some(true)) => Some(GoExpression::Boolean(true)),
            (Some(false), _) => Some(right.clone()),
            (_, Some(false)) => Some(left.clone()),
            _ => None,
        },
        _ => None,
    }
}
