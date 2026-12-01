//! argonaut-codecs' typed decoding (`specialize::argonaut`): text read straight into a type of
//! records, arrays, Maybes and scalars by the same decoders as Yoga.JSON's typed reads
//! (`emit::json`), whose leaves each parse their value as a Json and decode it by the program's
//! own `decodeJson`. Argonaut reads JSON as Yoga.JSON does: numbers, Ints by `fromNumber`,
//! strings, booleans, null or a missing member as a Maybe's Nothing, other members ignored.

use super::maybe::constructor_field;
use super::{Emitter, Mode, Sink, call, identifier_expression};
use crate::error::GoResult;
use crate::foreign::Argonaut;
use crate::monomorphic::{Expression, ExpressionKind, Local, LocalId};
use crate::monotype::MonotypeId;
use crate::syntax::{GoExpression, GoPackage, GoStatement};

/// The local a leaf's decoder body binds its parsed Json to, out of the way of the program's.
const LEAF_JSON: LocalId = LocalId(u32::MAX);

impl<'p, Q> Emitter<'p, '_, '_, Q>
where
    Q: checking::ExternalQueries,
{
    /// `Argonaut(Decode)(ordinary, json, …)`: the ordinary decoder applied to the Json; and
    /// `Argonaut(DecodeString)(abi, fallback, decoder, text)` that the simplifier left: `fallback
    /// text`.
    pub(super) fn argonaut_decode(
        &mut self,
        hook: Argonaut,
        arguments: &[Expression],
        monotype: MonotypeId,
        mode: Mode,
        sink: Sink,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<()> {
        let (function, argument) = match hook {
            Argonaut::DecodeString => (&arguments[1], &arguments[3]),
            _ => (&arguments[0], &arguments[1]),
        };
        let apply = ExpressionKind::Apply {
            function: Box::new(function.clone()),
            arguments: vec![argument.clone()],
        };
        self.sink(&Expression::new(apply, monotype), mode, sink, out)
    }

    /// `Argonaut(ReadText)(slow, text, leaves…)`: the text read straight into the result's type,
    /// or else `slow`. Leaves that are not global functions leave only `slow`.
    pub(super) fn argonaut_read(
        &mut self,
        arguments: &[Expression],
        result: MonotypeId,
        sink: Sink,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<()> {
        for leaf in &arguments[2..] {
            if !matches!(leaf.kind, ExpressionKind::Function(_)) {
                return self.sink(&arguments[0], Mode::Value, sink, out);
            }
        }
        for leaf in &arguments[2..] {
            let Some((_, either)) = self.monotypes.function_parts(leaf.monotype) else {
                return self.sink(&arguments[0], Mode::Value, sink, out);
            };
            let read = self.constructor_field_monotype(either, "Right", 0)?;
            self.argonaut_leaves.entry(read).or_insert_with(|| leaf.clone());
        }
        let outer = std::mem::replace(&mut self.reading_argonaut, true);
        let read = self.json_read(&arguments[0], &arguments[1], result, sink, out);
        self.reading_argonaut = outer;
        read
    }

    /// The body of a leaf's decoder: `json := argonaut.Read(d)`, decoded by the program's
    /// `decodeJson`, and the decode failing where that does.
    pub(super) fn argonaut_leaf_body(
        &mut self,
        decoder: &Expression,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        self.import(GoPackage::Argonaut);
        let Some((json_monotype, either)) = self.monotypes.function_parts(decoder.monotype) else {
            unreachable!("invariant violated: a leaf's decoder is a function")
        };
        let json = Local { id: LEAF_JSON, name: "json".into(), monotype: json_monotype };
        out.push(GoStatement::Define {
            names: vec!["json".into()],
            values: vec![call(
                GoExpression::qualified(GoPackage::Argonaut, "Read"),
                vec![identifier_expression(super::json::DECODER)],
            )],
        });
        self.locals.insert(LEAF_JSON, identifier_expression("json"));
        let apply = ExpressionKind::Apply {
            function: Box::new(decoder.clone()),
            arguments: vec![json.expression()],
        };
        let decoded = self.value(&Expression::new(apply, either), out)?;
        self.locals.remove(&LEAF_JSON);
        let decoded = self.hoist(decoded, "decoded", out);
        let (data, right) = self.constructor_named(either, "Right")?;
        let layout = self.data_layout(&data)?;
        if let Some(is_right) = self.constructor_test(&layout, right, decoded.clone()) {
            out.push(GoStatement::If {
                condition: super::conditions::negated(&is_right),
                then: vec![GoStatement::Expression(call(
                    super::field(identifier_expression(super::json::DECODER), "Fail"),
                    vec![],
                ))],
                otherwise: vec![],
            });
        }
        Ok(constructor_field(&layout, right, 0, decoded))
    }
}
