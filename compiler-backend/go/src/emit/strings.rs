//! A PureScript string is a sequence of UTF-16 code units; go-support's prim package holds it in a
//! Go string as WTF-8, where a lone leading surrogate directly followed by a lone trailing one must
//! be spelled as the code point they form. Two such halves can only meet where two strings are
//! appended, and only where neither side of the join is known to end in whole characters: a
//! non-empty string constant, or the result of a go-support function that always begins and ends
//! in ASCII, such as `prim.ShowInt`. So an append is Go's own `+` wherever every join has such an
//! operand on one side, and `prim.Append` or `prim.Concat`, which join the halves, otherwise. Text leaving
//! the program goes through `prim.ToUTF8`, which writes each lone surrogate as U+FFFD.

use super::{Emitter, binary, builtin_call, call};
use crate::foreign::GoFunction;
use crate::syntax::{GoBinaryOperator, GoBuiltin, GoExpression, GoPackage};

impl<'q, Q> Emitter<'_, '_, 'q, Q>
where
    Q: checking::ExternalQueries,
{
    /// `left <> right` for strings, with the appends either side already emitted flattened into
    /// one chain.
    pub(super) fn string_append(
        &mut self,
        left: GoExpression,
        right: GoExpression,
    ) -> GoExpression {
        let mut operands = vec![];
        flatten(left, &mut operands);
        flatten(right, &mut operands);
        let operands = joined_constants(operands);
        if let [operand] = operands.as_slice() {
            return operand.clone();
        }
        if operands.windows(2).all(|join| has_whole_ends(&join[0]) || has_whole_ends(&join[1])) {
            return operands
                .into_iter()
                .reduce(|left, right| binary(GoBinaryOperator::Add, left, right))
                .expect("invariant violated: an append has two operands");
        }
        let name = if operands.len() == 2 { "Append" } else { "Concat" };
        call(self.go_function(GoFunction { package: GoPackage::Prim, name }), operands)
    }

    /// The appending of `suffix` to a string accumulated in a byte buffer.
    pub(super) fn buffer_append(
        &mut self,
        buffer: GoExpression,
        suffix: GoExpression,
    ) -> GoExpression {
        let appended = appended_to_buffer(buffer, suffix);
        if matches!(&appended, GoExpression::Call { function, .. } if function.name_in(GoPackage::Prim).is_some())
        {
            self.import(GoPackage::Prim);
        }
        appended
    }
}

/// `suffix` appended to a byte buffer: a byte or a string with whole ends by Go's `append`, a
/// character by `prim.AppendRune` and any other string by `prim.AppendString`, which join a lone
/// trailing surrogate to a leading one the buffer ends in.
pub(super) fn appended_to_buffer(buffer: GoExpression, suffix: GoExpression) -> GoExpression {
    if let GoExpression::String(text) = &suffix
        && let [byte] = text.as_bytes()
        && byte.is_ascii()
    {
        let byte = GoExpression::Rune(char::from(*byte));
        return builtin_call(GoBuiltin::Append, vec![buffer, byte]);
    }
    if has_whole_ends(&suffix) {
        let spread = GoExpression::Spread(Box::new(suffix));
        return builtin_call(GoBuiltin::Append, vec![buffer, spread]);
    }
    if let GoExpression::Call { function, arguments } = suffix.unattributed()
        && function.is_qualified(GoPackage::Prim, "CharSingleton")
        && let [character] = arguments.as_slice()
    {
        let append = GoExpression::qualified(GoPackage::Prim, "AppendRune");
        return call(append, vec![buffer, character.clone()]);
    }
    call(GoExpression::qualified(GoPackage::Prim, "AppendString"), vec![buffer, suffix])
}

/// The operands of an append chain: a string `+` is one already emitted, and so are calls to
/// `prim.Append` and `prim.Concat`.
pub(super) fn flatten(expression: GoExpression, operands: &mut Vec<GoExpression>) {
    match expression {
        GoExpression::Binary { operator: GoBinaryOperator::Add, left, right } => {
            flatten(*left, operands);
            flatten(*right, operands);
        }
        GoExpression::Call { function, arguments } if is_prim_append(&function) => {
            operands.extend(arguments);
        }
        expression => operands.push(expression),
    }
}

/// The operands with each run of string constants written as one, `"x2"` for `"x" + "2"`.
fn joined_constants(operands: Vec<GoExpression>) -> Vec<GoExpression> {
    let mut joined: Vec<GoExpression> = Vec::with_capacity(operands.len());
    for operand in operands {
        if let (Some(GoExpression::String(previous)), GoExpression::String(text)) =
            (joined.last_mut(), &operand)
        {
            previous.push_str(text);
            continue;
        }
        joined.push(operand);
    }
    joined
}

fn is_prim_append(function: &GoExpression) -> bool {
    matches!(function.name_in(GoPackage::Prim), Some("Append" | "Concat"))
}

/// A string that begins and ends with whole code points: a non-empty constant of valid UTF-8, or
/// what a go-support function returns that never returns an empty string and always begins and
/// ends in ASCII (digits, signs, quotes and brackets).
pub(super) fn has_whole_ends(expression: &GoExpression) -> bool {
    match expression {
        GoExpression::String(text) => !text.is_empty(),
        GoExpression::Call { function, .. } => {
            super::standard::is_ascii_ended(function)
                || function.name_in(GoPackage::Prim).is_some_and(|name| ASCII_ENDED.contains(&name))
        }
        _ => false,
    }
}

/// Whether a call of the function only joins or shows values as text: it has no effect and
/// cannot fail, so a call whose text goes unread can be left out.
pub(super) fn only_writes_text(function: &GoExpression) -> bool {
    super::standard::is_ascii_ended(function)
        || is_prim_append(function)
        || matches!(
            function.name_in(GoPackage::Prim),
            Some("ShowInt" | "ShowNumber" | "ShowString" | "ShowChar")
        )
}

/// The go-support prim functions whose result is never empty and begins and ends in ASCII.
const ASCII_ENDED: &[&str] = &[
    "ShowInt",
    "ShowNumber",
    "ShowString",
    "ShowChar",
    "ShowArray",
    "IntToStringAs",
    "NumberToString",
    "NumberToFixed",
    "NumberToPrecision",
    "NumberToExponential",
];
