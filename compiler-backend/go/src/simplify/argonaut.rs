//! The fork of argonaut-codecs' `decodeJsonStringImpl abi fallback decoder text`, which is
//! `fallback text`: when the decoder is a typed `decodeJson` (`specialize::argonaut`), the text
//! is read straight into its type, `fallback text` only reading text that does not decode.

use super::Simplifier;
use crate::foreign::{Argonaut, Foreign};
use crate::monomorphic::{Expression, ExpressionKind, FunctionId, LocalId};
use crate::monotype::MonotypeId;

impl Simplifier<'_> {
    pub(super) fn argonaut_decode_string(
        &mut self,
        mut arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Expression {
        let Some(leaves) = self.typed_argonaut_leaves(&arguments[2], 0) else {
            // The decoder may be a parameter still, of a function copied into its callers.
            let foreign = Foreign::Argonaut(Argonaut::DecodeString).interned();
            return Expression::new(ExpressionKind::Foreign { foreign, arguments }, monotype);
        };
        let text = arguments.pop().expect("invariant violated: decodeJsonStringImpl takes four");
        let fallback = arguments.swap_remove(1);
        let slow = self.apply(fallback, vec![text.clone()], monotype);
        let foreign = Foreign::Argonaut(Argonaut::ReadText { leaves: leaves.len() }).interned();
        let mut arguments = vec![slow, text];
        arguments.extend(leaves);
        Expression::new(ExpressionKind::Foreign { foreign, arguments }, monotype)
    }

    /// The leaf decoders of a typed `decodeJson`, when the decoder is one: such a lambda, or a
    /// function that is one or names one.
    fn typed_argonaut_leaves(&self, decoder: &Expression, depth: usize) -> Option<Vec<Expression>> {
        match &decoder.kind {
            ExpressionKind::Lambda { parameters, body } => match parameters.as_slice() {
                [parameter] => typed_body_leaves(body, parameter.id),
                _ => None,
            },
            ExpressionKind::Function(id) if depth < 8 => self.function_leaves(*id, depth),
            _ => None,
        }
    }

    fn function_leaves(&self, id: FunctionId, depth: usize) -> Option<Vec<Expression>> {
        let function = self.functions[id.0 as usize].as_ref()?;
        match function.parameters.as_slice() {
            [] => self.typed_argonaut_leaves(&function.body, depth + 1),
            [parameter] => typed_body_leaves(&function.body, parameter.id),
            _ => None,
        }
    }
}

/// The leaf decoders of `Argonaut(Decode)(ordinary, parameter, leaves…)`.
fn typed_body_leaves(body: &Expression, parameter: LocalId) -> Option<Vec<Expression>> {
    let ExpressionKind::Foreign { foreign: Foreign::Argonaut(Argonaut::Decode { .. }), arguments } =
        &body.kind
    else {
        return None;
    };
    match &arguments[1].kind {
        ExpressionKind::Local(local) if *local == parameter => Some(arguments[2..].to_vec()),
        _ => None,
    }
}
