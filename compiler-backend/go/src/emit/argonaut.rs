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
use crate::monotype::{Monotype, MonotypeId};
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
        let ordinary = Expression::new(apply, monotype);
        let plain_sink = !matches!(sink, Sink::Write(_) | Sink::Append(_));
        let at_local = matches!(argument.kind, ExpressionKind::Local(_));
        if mode != Mode::Value || !plain_sink || !at_local {
            return self.sink(&ordinary, mode, sink, out);
        }
        if let Argonaut::Decode { .. } = hook
            && let Some(value) = self.text_decoded_member(argument, out)?
        {
            let (data, right) = self.constructor_named(monotype, "Right")?;
            let succeeded = self.construct(&data, right, vec![value])?;
            return self.deliver(succeeded, monotype, sink, out);
        }
        match hook {
            Argonaut::ObjectOf => self.argonaut_object_of(argument, &ordinary, monotype, sink, out),
            Argonaut::Decode { .. } if self.reads_text_into(monotype)? => {
                self.argonaut_raw_read(arguments, &ordinary, monotype, sink, out)
            }
            Argonaut::Decode { leaves: 0 }
                if let Some(reader) = self.scalar_reader(monotype)? =>
            {
                self.argonaut_direct(reader, argument, &ordinary, monotype, sink, out)
            }
            _ => self.sink(&ordinary, mode, sink, out),
        }
    }

    /// Whether the success of the Either is a record or an array, which a typed decoder reads
    /// from a raw Json's text rather than through its parsed values.
    fn reads_text_into(&mut self, either: MonotypeId) -> GoResult<bool> {
        let read = self.constructor_field_monotype(either, "Right", 0)?;
        Ok(matches!(self.monotypes.get(read), Monotype::Record(_) | Monotype::Array(_)))
    }

    /// `if text, raw := argonaut.RawText(json); raw { read the text } else { ordinary }`.
    fn argonaut_raw_read(
        &mut self,
        arguments: &[Expression],
        ordinary: &Expression,
        result: MonotypeId,
        sink: Sink,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<()> {
        if !self.register_argonaut_leaves(&arguments[2..])? {
            return self.sink(ordinary, Mode::Value, sink, out);
        }
        self.import(GoPackage::Argonaut);
        let json = self.value(&arguments[1], out)?;
        let text = self.temporary("text");
        let raw = self.temporary("raw");
        out.push(GoStatement::Define {
            names: vec![text.clone(), raw.clone()],
            values: vec![call(GoExpression::qualified(GoPackage::Argonaut, "RawText"), vec![json])],
        });
        let sink = self.declared(sink, result, out)?;
        let mut then = vec![];
        let outer = std::mem::replace(&mut self.reading_argonaut, true);
        let read = self.json_read_text(
            ordinary,
            identifier_expression(&text),
            result,
            sink.clone(),
            &mut then,
        );
        self.reading_argonaut = outer;
        read?;
        let mut otherwise = vec![];
        self.sink(ordinary, Mode::Value, sink, &mut otherwise)?;
        out.push(GoStatement::If { condition: identifier_expression(&raw), then, otherwise });
        Ok(())
    }

    /// `if table, ok := argonaut.ObjectTable(json); ok { Right(table) } else { ordinary }`.
    fn argonaut_object_of(
        &mut self,
        json: &Expression,
        ordinary: &Expression,
        result: MonotypeId,
        sink: Sink,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<()> {
        if let Some(nothing) = self.text_object(json, out)? {
            let (data, right) = self.constructor_named(result, "Right")?;
            let succeeded = self.construct(&data, right, vec![nothing])?;
            return self.deliver(succeeded, result, sink, out);
        }
        self.argonaut_direct("ObjectTable", json, ordinary, result, sink, out)
    }

    /// `if value, ok := argonaut.<reader>(json); ok { Right(value) } else { ordinary }`: a decoder
    /// that only looks at what the Json is, without the ordinary decoder's calls.
    fn argonaut_direct(
        &mut self,
        reader: &'static str,
        json: &Expression,
        ordinary: &Expression,
        result: MonotypeId,
        sink: Sink,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<()> {
        self.import(GoPackage::Argonaut);
        let json = self.value(json, out)?;
        let value = self.temporary("value");
        let ok = self.temporary("ok");
        out.push(GoStatement::Define {
            names: vec![value.clone(), ok.clone()],
            values: vec![call(GoExpression::qualified(GoPackage::Argonaut, reader), vec![json])],
        });
        let sink = self.declared(sink, result, out)?;
        let (data, right) = self.constructor_named(result, "Right")?;
        let succeeded = self.construct(&data, right, vec![identifier_expression(&value)])?;
        let mut then = vec![];
        self.deliver(succeeded, result, sink.clone(), &mut then)?;
        let mut otherwise = vec![];
        self.sink(ordinary, Mode::Value, sink, &mut otherwise)?;
        out.push(GoStatement::If { condition: identifier_expression(&ok), then, otherwise });
        Ok(())
    }

    /// The reader of a scalar the Either's success is, if it is one.
    fn scalar_reader(&mut self, either: MonotypeId) -> GoResult<Option<&'static str>> {
        let read = self.constructor_field_monotype(either, "Right", 0)?;
        Ok(match self.monotypes.get(read) {
            Monotype::String => Some("AsString"),
            Monotype::Number => Some("AsNumber"),
            Monotype::Int => Some("AsInt"),
            Monotype::Boolean => Some("AsBoolean"),
            _ => None,
        })
    }

    /// A sink that two branches can both deliver to: a variable they define is declared first.
    fn declared(
        &mut self,
        sink: Sink,
        result: MonotypeId,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<Sink> {
        Ok(match sink {
            Sink::Define(name) => {
                let type_ = self.go_type(result)?;
                out.push(GoStatement::Variable { name: name.clone(), type_, value: None });
                Sink::Assign(name)
            }
            sink => sink,
        })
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
        if !self.register_argonaut_leaves(&arguments[2..])? {
            return self.sink(&arguments[0], Mode::Value, sink, out);
        }
        let outer = std::mem::replace(&mut self.reading_argonaut, true);
        let read = self.json_read(&arguments[0], &arguments[1], result, sink, out);
        self.reading_argonaut = outer;
        read
    }

    /// Records the program's decoders of the leaves of a typed decoder, which must be global
    /// functions for the decoders declared at the top to call them.
    fn register_argonaut_leaves(&mut self, leaves: &[Expression]) -> GoResult<bool> {
        let mut reads = Vec::with_capacity(leaves.len());
        for leaf in leaves {
            let global = matches!(leaf.kind, ExpressionKind::Function(_));
            let Some((_, either)) = self.monotypes.function_parts(leaf.monotype).filter(|_| global)
            else {
                return Ok(false);
            };
            reads.push((self.constructor_field_monotype(either, "Right", 0)?, leaf));
        }
        for (read, leaf) in reads {
            self.argonaut_leaves.entry(read).or_insert_with(|| leaf.clone());
        }
        Ok(true)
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
        let decoded = match self.text_decoded(decoder, either, out)? {
            Some(decoded) => decoded,
            None => {
                let json = Local { id: LEAF_JSON, name: "json".into(), monotype: json_monotype };
                out.push(GoStatement::Define {
                    names: vec!["json".into()],
                    values: vec![call(
                        GoExpression::qualified(GoPackage::Argonaut, "ReadMembers"),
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
                decoded
            }
        };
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

impl<'p, Q> Emitter<'p, '_, '_, Q>
where
    Q: checking::ExternalQueries,
{
    /// What a leaf's decoder returns when it is a program's object decoder, its body emitted
    /// here from the text (`argonaut_objects`).
    fn text_decoded(
        &mut self,
        decoder: &Expression,
        either: MonotypeId,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<Option<GoExpression>> {
        let ExpressionKind::Function(id) = decoder.kind else { return Ok(None) };
        let program = self.program;
        let function = program.function(id);
        let Some(found) = super::argonaut_objects::object_decoder(id, function) else {
            return Ok(None);
        };
        let mut decoded = Vec::with_capacity(found.keys.len());
        for decoding in &found.decodings {
            let early = match decoding {
                Some(decoding) => {
                    self.decodes_early(decoding.either)?
                        && self.register_argonaut_leaves(&decoding.leaves)?
                }
                None => false,
            };
            decoded.push(early.then(|| self.temporary("member")));
        }
        let text = super::argonaut_objects::TextObject {
            json: found.json,
            object: found.object,
            keys: found.keys,
            members: self.temporary("members"),
            decoded,
            bound: found.members,
            decodings: found.decodings,
        };
        let json = text.json;
        let outer = self.argonaut_text.replace(text);
        self.locals.insert(json, GoExpression::nil());
        let decoded = self.temporary("decoded");
        let type_ = self.go_type(either)?;
        out.push(GoStatement::Variable { name: decoded.clone(), type_, value: None });
        let emitted = self.sink(&function.body, Mode::Value, Sink::Assign(decoded.clone()), out);
        self.argonaut_text = outer;
        emitted?;
        Ok(Some(identifier_expression(&decoded)))
    }
}
