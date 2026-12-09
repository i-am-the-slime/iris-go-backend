//! A string that a loop only appends to, `acc <> s`, is built in a `[]byte` that grows in place,
//! and becomes a string once, where the loop ends. Go strings are immutable, so `acc + s` copies
//! the whole accumulated string at every step, which is quadratic; JavaScript engines build ropes.
//!
//! The ownership analysis decides when this is safe: the step reads the accumulator only to append
//! to it or to pass it on unchanged, so no one sees the buffer while it still grows.

mod branched;
mod carried;

pub(super) use branched::append_branch_values;
pub(super) use carried::build_carried_strings_in_buffers;

use super::iteration::Callback;
use super::ownership::{self, Carried, Place};
use super::{Emitter, Mode, Sink, identifier_expression};
use crate::error::GoResult;
use crate::monomorphic::{Expression, ExpressionKind, Function, FunctionId, LocalId};
use crate::monotype::{Monotype, MonotypeId};
use crate::syntax::{GoExpression, GoStatement, GoType};

impl<'q, Q> Emitter<'_, '_, 'q, Q>
where
    Q: checking::ExternalQueries,
{
    /// `append(buffer, s...)` for an owned `acc <> s`.
    pub(super) fn append_to_buffer(
        &mut self,
        arguments: &[Expression],
        out: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        let buffer = match &arguments[0].kind {
            ExpressionKind::Local(id) if let Some(buffer) = self.byte_buffers.get(id) => {
                identifier_expression(buffer)
            }
            _ => self.value(&arguments[0], out)?,
        };
        if let GoExpression::Identifier(name) = &buffer {
            self.sink(&arguments[1], Mode::Value, Sink::Write(name.clone()), out)?;
            return Ok(buffer);
        }
        let suffix = self.value(&arguments[1], out)?;
        Ok(self.buffer_append(buffer, suffix))
    }

    /// The string parameter of a self-recursive loop that grows in `place`, a `[]byte` of its own.
    pub(super) fn buffered_local(&self, place: &GoExpression) -> Option<LocalId> {
        let GoExpression::Identifier(name) = place else { return None };
        let mut buffered = self.byte_buffers.iter();
        buffered.find(|(_, buffer)| *buffer == name).map(|(local, _)| *local)
    }

    /// Hands the string a tail call passes on to the buffer its loop grows: an owned `acc <> s`
    /// appends `s` to it, and a branch picking `acc <> s` or `acc` appends in the branch that
    /// appends and leaves the buffer alone in the other. Within the argument the accumulator is
    /// the buffer itself, as a fold's is, so a branch's value is never a string set from bytes.
    pub(super) fn sink_into_buffer(
        &mut self,
        local: LocalId,
        argument: &Expression,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<()> {
        let buffer = self.byte_buffers[&local].clone();
        let as_text = self.locals.insert(local, identifier_expression(&buffer));
        let sunk = self.sink(argument, Mode::Value, Sink::Assign(buffer), out);
        if let Some(as_text) = as_text {
            self.locals.insert(local, as_text);
        }
        sunk.map(|_| ())
    }

    /// Whether a call only peeks at one of its arguments, as a function that borrows it does.
    /// Whether a write changes its operand, an array, object or hash map, in place: the loop or fold
    /// being emitted owns it, or every caller of the function passes it unique.
    pub(super) fn owns_operand(&self, operand: &Expression) -> bool {
        self.owned_snocs.contains(&std::ptr::from_ref(operand))
            || self.ownership.writes_in_place(operand)
    }

    pub(super) fn borrowed(&self) -> impl Fn(&Expression, &Expression) -> bool + use<'_, Q> {
        let program = self.program;
        let summaries = &self.summaries;
        move |call, argument| summaries.borrowed_by(program, call, argument)
    }

    /// The appends of a fold's step that extend its string accumulator in place.
    pub(super) fn owned_string_appends<'e>(
        &self,
        callback: &Callback<'e>,
        accumulator_position: usize,
        monotype: MonotypeId,
    ) -> Vec<&'e Expression> {
        let Callback::Inline { parameters, body } = callback else { return vec![] };
        if !self.writes.in_place() || !matches!(self.monotypes.get(monotype), Monotype::String) {
            return vec![];
        }
        let borrowed = self.borrowed();
        let carried = Carried::new(parameters[accumulator_position].id, &Place::Whole);
        let carried = carried.borrowing(&borrowed);
        ownership::owned_snocs(carried, body).unwrap_or_default()
    }

    /// The string parameters of a self-recursive loop that its tail calls only append to, with
    /// the appends; not the ones a closure captures.
    pub(super) fn owned_loop_strings(
        &self,
        id: FunctionId,
        function: &Function,
        captured: &[usize],
    ) -> Vec<(usize, Vec<*const Expression>)> {
        if !self.writes.in_place() {
            return vec![];
        }
        let arity = function.parameters.len();
        let mut owned = vec![];
        for (position, parameter) in function.parameters.iter().enumerate() {
            if captured.contains(&position)
                || !matches!(self.monotypes.get(parameter.monotype), Monotype::String)
            {
                continue;
            }
            let tail_call = ownership::TailCall { function: id, arity, position };
            let borrowed = self.borrowed();
            let carried = Carried::new(parameter.id, &Place::Whole).borrowing(&borrowed);
            let Some(nodes) = ownership::owned_loop_snocs(carried, &function.body, tail_call)
            else {
                continue;
            };
            if !nodes.is_empty() {
                owned.push((position, nodes.into_iter().map(std::ptr::from_ref).collect()));
            }
        }
        owned
    }
}

pub(super) fn byte_slice() -> GoType {
    GoType::Slice(Box::new(GoType::Named("byte".into())))
}

/// `[]byte(value)`: a buffer of its own, whatever shares the string.
pub(super) fn to_bytes(value: GoExpression) -> GoExpression {
    // An empty buffer is nil, which `append` grows as it would any other.
    if matches!(&value, GoExpression::String(text) if text.is_empty()) {
        let nil = GoExpression::nil();
        return GoExpression::Conversion { type_: byte_slice(), value: Box::new(nil) };
    }
    GoExpression::Conversion { type_: byte_slice(), value: Box::new(value) }
}

pub(super) fn to_string(buffer: GoExpression) -> GoExpression {
    GoExpression::Conversion { type_: GoType::String, value: Box::new(buffer) }
}
