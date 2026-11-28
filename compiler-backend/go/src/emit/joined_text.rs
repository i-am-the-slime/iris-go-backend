use super::fusion::{Demand, Mapped, Need, Pipeline};
use super::iteration::{Callback, Found};
use super::{Emitter, Mode, Sink, binary, call, identifier_expression};
use crate::error::GoResult;
use crate::foreign::{Foreign, GoFunction};
use crate::monomorphic::traversal::{for_each_child_mut, visit};
use crate::monomorphic::{Expression, ExpressionKind, FunctionId, Local, LocalId};
use crate::monotype::Monotype;
use crate::purity::{can_fail, is_cheap, occurrences};
use crate::syntax::{GoBinaryOperator, GoExpression, GoPackage, GoStatement};

struct ComposedMap<'e> {
    indexed: bool,
    parameters: Vec<Local>,
    body: Expression,
    source: &'e Expression,
}

impl<'q, Q> Emitter<'_, '_, 'q, Q>
where
    Q: checking::ExternalQueries,
{
    pub(super) fn joins_mapped_text(&self, expression: &Expression) -> bool {
        match joined_parts(expression) {
            Some((_, array)) => self.mapped_parts(array).is_some(),
            None => false,
        }
    }

    pub(super) fn write_joined(
        &mut self,
        separator: &Expression,
        array: &Expression,
        buffer: &str,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<()> {
        let separator = self.value(separator, out)?;
        let separator = self.hoist(separator, "separator", out);
        let Some(outer) = self.mapped_parts(array) else {
            return self.write_joined_elements(&separator, array, None, buffer, out);
        };
        let Some(composed) = self.composed_map(&outer) else {
            let callback = Some((outer.indexed, outer.callback));
            return self.write_joined_elements(&separator, outer.source, callback, buffer, out);
        };
        let parameters = composed.parameters.iter().collect();
        let callback = Found::Inline { parameters, body: &composed.body };
        let callback = Some((composed.indexed, callback));
        self.write_joined_elements(&separator, composed.source, callback, buffer, out)
    }

    pub(super) fn write_joining_call(
        &mut self,
        id: FunctionId,
        arguments: &[Expression],
        buffer: &str,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<bool> {
        if self.joining_calls.contains(&id) || !self.is_writable(id) {
            return Ok(false);
        }
        let function = self.program.function(id);
        let joined = function.parameters.iter().zip(arguments).position(|(parameter, argument)| {
            parameter.monotype == argument.monotype
                && self.mapped_parts(argument).is_some()
                && !can_fail(argument)
                && self.joins_parameter(&function.body, parameter.id)
        });
        let Some(joined) = joined else { return Ok(false) };
        let body =
            substituted(function.body.clone(), function.parameters[joined].id, &arguments[joined]);
        let mut previous = vec![];
        for (position, (parameter, argument)) in
            function.parameters.iter().zip(arguments).enumerate()
        {
            if position == joined {
                continue;
            }
            let value = self.value(argument, out)?;
            let value = self.hoist(value, &parameter.name, out);
            previous.push((parameter.id, self.locals.insert(parameter.id, value)));
        }
        self.joining_calls.push(id);
        let written = self.sink(&body, Mode::Value, Sink::Write(buffer.to_string()), out);
        self.joining_calls.pop();
        for (parameter, value) in previous {
            match value {
                Some(value) => self.locals.insert(parameter, value),
                None => self.locals.remove(&parameter),
            };
        }
        written.map(|()| true)
    }

    fn joins_parameter(&self, body: &Expression, parameter: LocalId) -> bool {
        let uses = occurrences(body, parameter);
        if uses.total != 1 || uses.under_lambda != 0 {
            return false;
        }
        let mut joined = false;
        visit(body, &mut |node| {
            if let Some((_, array)) = joined_parts(node) {
                joined |= self.maps_local(array, parameter);
            }
        });
        joined
    }

    fn maps_local(&self, array: &Expression, local: LocalId) -> bool {
        match self.mapped_parts(array) {
            Some(mapped) => self.maps_local(mapped.source, local),
            None => matches!(array.kind, ExpressionKind::Local(id) if id == local),
        }
    }

    fn composed_map<'e>(&self, outer: &Mapped<'e>) -> Option<ComposedMap<'e>> {
        let Found::Inline { parameters, body } = &outer.callback else { return None };
        let [parameter] = parameters.as_slice() else { return None };
        let uses = occurrences(body, parameter.id);
        if outer.indexed || uses.total != 1 || uses.under_lambda != 0 {
            return None;
        }
        let inner = self.mapped_parts(outer.source)?;
        let (parameters, produced) = match inner.callback {
            Found::Inline { parameters, body: produced } => {
                if can_fail(produced) || produced.monotype != parameter.monotype {
                    return None;
                }
                let parameters = parameters.into_iter().cloned().collect();
                (parameters, produced.clone())
            }
            Found::Direct { .. } if !inner.indexed => {
                let (function, leading) = match &inner.function.kind {
                    ExpressionKind::Apply { function, arguments } => {
                        (function.as_ref(), arguments.as_slice())
                    }
                    _ => (inner.function, &[][..]),
                };
                if !leading.iter().all(|argument| is_cheap(argument) && !can_fail(argument)) {
                    return None;
                }
                let Monotype::Array(element) = self.monotypes.get(inner.source.monotype) else {
                    return None;
                };
                let name = parameter.name.clone();
                let element = Local { id: parameter.id, name, monotype: *element };
                let mut arguments = leading.to_vec();
                arguments.push(element.expression());
                let function = Box::new(function.clone());
                let applied = ExpressionKind::Apply { function, arguments };
                (vec![element], Expression::new(applied, parameter.monotype))
            }
            Found::Direct { .. } => return None,
        };
        let body = substituted((*body).clone(), parameter.id, &produced);
        Some(ComposedMap { indexed: inner.indexed, parameters, body, source: inner.source })
    }

    fn write_joined_elements(
        &mut self,
        separator: &GoExpression,
        source: &Expression,
        callback: Option<(bool, Found<'_>)>,
        buffer: &str,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<()> {
        let (indexed, callback) = match callback {
            Some((indexed, found)) => (indexed, Some(self.capture(found, out)?)),
            None => (false, None),
        };
        let need = match &callback {
            Some(callback) => Need::Argument { callback, position: usize::from(indexed) },
            None => Need::Value,
        };
        let demand = Demand { positions: indexed, ..Demand::FORWARD };
        let pipeline = self.pipeline(source, demand, need, out)?;
        let separated = !matches!(separator, GoExpression::String(text) if text.is_empty());
        let counted = separated && pipeline.keeps_positions();
        let flag = (separated && !counted).then(|| self.temporary("separated"));
        if let Some(flag) = &flag {
            let names = vec![flag.clone()];
            out.push(GoStatement::Define { names, values: vec![GoExpression::Boolean(false)] });
        }
        let separation = match (counted, flag) {
            (true, _) => Separation::Counted,
            (false, Some(flag)) => Separation::Flagged(flag),
            (false, None) => Separation::Never,
        };
        let index_base = (counted || indexed).then_some("index");
        let saved = self.tail_loop.take();
        let written = self.write_joined_loop(
            pipeline,
            need,
            index_base,
            (separator, &separation),
            callback.as_ref().map(|callback| (indexed, callback)),
            buffer,
        );
        self.tail_loop = saved;
        out.push(written?);
        Ok(())
    }

    fn write_joined_loop(
        &mut self,
        pipeline: Pipeline<'_>,
        need: Need<'_, '_>,
        index_base: Option<&str>,
        (separator, separation): (&GoExpression, &Separation),
        callback: Option<(bool, &Callback<'_>)>,
        buffer: &str,
    ) -> GoResult<GoStatement> {
        let mut opened = self.open(pipeline, need, index_base)?;
        let index = opened.index.clone();
        let element = opened.element.clone();
        let body = opened.body.body();
        let Some((indexed, callback)) = callback else {
            let joined = match opened.spread {
                true => {
                    let part = self.temporary("part");
                    let mut inner = self.separate(separator, separation, index.as_deref(), buffer);
                    inner.push(self.appended(buffer, identifier_expression(&part)));
                    vec![GoStatement::Range {
                        index: None,
                        element: part,
                        iterable: element,
                        body: inner,
                    }]
                }
                false => {
                    let mut written =
                        self.separate(separator, separation, index.as_deref(), buffer);
                    written.push(self.appended(buffer, element));
                    written
                }
            };
            body.extend(joined);
            return Ok(self.close(opened.body));
        };
        let separated = self.separate(separator, separation, index.as_deref(), buffer);
        body.extend(separated);
        let mut arguments = vec![element];
        if indexed {
            let position = index.as_deref().expect("invariant violated: an indexed join counts");
            let name = self.loop_variable(callback, 0, "index");
            if name != "_" {
                body.push(GoStatement::Define {
                    names: vec![name.clone()],
                    values: vec![identifier_expression(position)],
                });
            }
            arguments.insert(0, identifier_expression(&name));
        }
        self.write_callback(callback, arguments, buffer, body)?;
        Ok(self.close(opened.body))
    }

    fn write_callback(
        &mut self,
        callback: &Callback<'_>,
        arguments: Vec<GoExpression>,
        buffer: &str,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<()> {
        match callback {
            Callback::Inline { body, .. } => {
                self.sink(body, Mode::Value, Sink::Write(buffer.to_string()), out)
            }
            Callback::Direct { function, callee, leading } => {
                let mut values = leading.clone();
                values.extend(arguments);
                self.write_direct(function, *callee, values, buffer, out)
            }
        }
    }

    fn write_direct(
        &mut self,
        function: &GoExpression,
        callee: FunctionId,
        mut values: Vec<GoExpression>,
        buffer: &str,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<()> {
        let saturated = values.len() == self.program.function(callee).parameters.len();
        if saturated && self.is_inlined_writer(callee) {
            return self.write_inlined(callee, values, buffer, out);
        }
        if saturated && let Some(writer) = self.writer_for(callee) {
            values.insert(0, identifier_expression(buffer));
            let written = call(identifier_expression(&writer), values);
            out.push(GoStatement::Assign {
                targets: vec![identifier_expression(buffer)],
                values: vec![written],
            });
            return Ok(());
        }
        let value = call(function.clone(), values);
        out.push(self.appended(buffer, value));
        Ok(())
    }

    fn separate(
        &mut self,
        separator: &GoExpression,
        separation: &Separation,
        index: Option<&str>,
        buffer: &str,
    ) -> Vec<GoStatement> {
        let written = self.appended(buffer, separator.clone());
        match separation {
            Separation::Never => vec![],
            Separation::Counted => {
                let index = index.expect("invariant violated: a counted join has positions");
                let condition = binary(
                    GoBinaryOperator::GreaterThan,
                    identifier_expression(index),
                    GoExpression::Integer(0),
                );
                vec![GoStatement::If { condition, then: vec![written], otherwise: vec![] }]
            }
            Separation::Flagged(flag) => {
                let condition = identifier_expression(flag);
                let raised = GoStatement::Assign {
                    targets: vec![identifier_expression(flag)],
                    values: vec![GoExpression::Boolean(true)],
                };
                vec![GoStatement::If { condition, then: vec![written], otherwise: vec![] }, raised]
            }
        }
    }

    fn appended(&mut self, buffer: &str, value: GoExpression) -> GoStatement {
        let appended = self.text_append(buffer, value);
        GoStatement::Assign { targets: vec![identifier_expression(buffer)], values: vec![appended] }
    }
}

enum Separation {
    Never,
    Counted,
    Flagged(String),
}

fn joined_parts(expression: &Expression) -> Option<(&Expression, &Expression)> {
    let ExpressionKind::Foreign { foreign, arguments } = &expression.kind else { return None };
    let Foreign::Call { function, .. } = foreign else { return None };
    if *function != (GoFunction { package: GoPackage::Prim, name: "StringJoinWith" }) {
        return None;
    }
    match arguments.as_slice() {
        [separator, array] => Some((separator, array)),
        _ => None,
    }
}

fn substituted(mut expression: Expression, local: LocalId, value: &Expression) -> Expression {
    substitute(&mut expression, local, value);
    expression
}

fn substitute(expression: &mut Expression, local: LocalId, value: &Expression) {
    if let ExpressionKind::Local(id) = expression.kind
        && id == local
    {
        *expression = value.clone();
        return;
    }
    for_each_child_mut(expression, &mut |child| substitute(child, local, value));
}
