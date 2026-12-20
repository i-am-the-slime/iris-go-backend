use smol_str::format_smolstr;

use super::trampolines::Trampolines;
use crate::foreign::{ARRAY_APPEND, Foreign, Operator};
use crate::monomorphic::traversal::{
    for_each_child, for_each_child_mut, mentions_local, rename_local,
};
use crate::monomorphic::{
    Expression, ExpressionKind, Function, FunctionId, FunctionSpelling, Local, LocalId,
};
use crate::monotype::{MonotypeId, Monotypes};

pub(super) fn accumulate_written_values(
    functions: &mut Vec<Function>,
    monotypes: &mut Monotypes,
    next_local: &mut u32,
    trampolines: &Trampolines,
) {
    if trampolines.is_empty() {
        return;
    }
    for index in 0..functions.len() {
        if !trampolines.answers(functions[index].result, monotypes) {
            continue;
        }
        let id = FunctionId(index as u32);
        let Some(written) = Written::of(&functions[index], id, monotypes) else { continue };
        let accumulating = FunctionId(functions.len() as u32);
        let made = written.split(&mut functions[index], accumulating, monotypes, next_local);
        functions.push(made);
    }
}

struct Written {
    function: FunctionId,
    arity: usize,
    position: usize,
    continuation: LocalId,
    given: usize,
    slot: usize,
    operator: &'static Foreign,
    written: MonotypeId,
}

struct Prefixed<'e> {
    prefix: &'e Expression,
}

impl Written {
    fn of(function: &Function, id: FunctionId, monotypes: &Monotypes) -> Option<Written> {
        function.parameters.iter().enumerate().find_map(|(position, parameter)| {
            let mut given = vec![];
            let mut result = parameter.monotype;
            while !monotypes.same_without_causes(result, function.result) {
                let (argument, rest) = monotypes.function_parts(result)?;
                given.push(argument);
                result = rest;
            }
            if given.is_empty() {
                return None;
            }
            let mut search = Search {
                function: id,
                arity: function.parameters.len(),
                position,
                continuation: parameter.id,
                given: given.len(),
                found: None,
                fits: true,
            };
            search.visit(&function.body);
            let (slot, operator) = search.found?;
            search.fits.then(|| Written {
                function: id,
                arity: function.parameters.len(),
                position,
                continuation: parameter.id,
                given: given.len(),
                slot,
                operator,
                written: given[slot],
            })
        })
    }

    fn split(
        &self,
        original: &mut Function,
        accumulating: FunctionId,
        monotypes: &mut Monotypes,
        next_local: &mut u32,
    ) -> Function {
        let accumulated = Local::fresh(next_local, "written".into(), self.written);
        let mut parameters: Vec<Local> = original
            .parameters
            .iter()
            .map(|parameter| Local::fresh(next_local, parameter.name.clone(), parameter.monotype))
            .collect();
        let mut body = original.body.clone();
        for (parameter, renamed) in original.parameters.iter().zip(&parameters) {
            rename_local(&mut body, parameter.id, renamed.id);
        }
        let continuation = parameters[self.position].id;
        parameters.push(accumulated.clone());
        let accumulating_monotype =
            parameters.iter().rev().fold(original.result, |result, parameter| {
                monotypes.function(parameter.monotype, result)
            });
        let target = Expression::new(ExpressionKind::Function(accumulating), accumulating_monotype);
        let inner =
            Inner { written: self, continuation, accumulated: &accumulated, target: &target };
        inner.rewrite(&mut body);
        let outer = Outer { written: self, target: &target };
        outer.rewrite(&mut original.body);
        let name = format_smolstr!("{}Written", original.name);
        let spelling =
            FunctionSpelling::Lifted { parent: original.name.clone(), local: "Written".into() };
        monotypes.function_spellings.entry(name.clone()).or_insert(spelling);
        Function {
            name,
            origin: original.origin,
            parameters,
            result: original.result,
            body,
            position: original.position,
            on_first_use: false,
        }
    }

    fn combined(&self, left: Expression, right: Expression) -> Expression {
        let kind = ExpressionKind::Foreign { foreign: self.operator, arguments: vec![left, right] };
        Expression::new(kind, self.written)
    }

    fn wrapper<'e>(&self, expression: &'e Expression) -> Option<Prefixed<'e>> {
        wrapper(expression, self.continuation, self.given).and_then(|(slot, operator, prefix)| {
            (slot == self.slot && *operator == *self.operator).then_some(Prefixed { prefix })
        })
    }

    fn self_call<'e>(&self, expression: &'e mut Expression) -> Option<&'e mut Vec<Expression>> {
        let ExpressionKind::Apply { function, arguments } = &mut expression.kind else {
            return None;
        };
        let calls = matches!(function.kind, ExpressionKind::Function(id) if id == self.function);
        (calls && arguments.len() == self.arity).then_some(arguments)
    }
}

struct Inner<'w> {
    written: &'w Written,
    continuation: LocalId,
    accumulated: &'w Local,
    target: &'w Expression,
}

impl Inner<'_> {
    fn rewrite(&self, expression: &mut Expression) {
        let monotype = expression.monotype;
        if let Some(arguments) = self.written.self_call(expression) {
            let passed = &arguments[self.written.position];
            let prefix = match &passed.kind {
                ExpressionKind::Local(id) if *id == self.continuation => {
                    Some(self.accumulated.expression())
                }
                _ => wrapper(passed, self.continuation, self.written.given)
                    .filter(|(slot, operator, _)| {
                        *slot == self.written.slot && **operator == *self.written.operator
                    })
                    .map(|(_, _, prefix)| {
                        self.written.combined(self.accumulated.expression(), prefix.clone())
                    }),
            };
            if let Some(prefix) = prefix {
                let mut arguments = std::mem::take(arguments);
                arguments[self.written.position] = Expression::new(
                    ExpressionKind::Local(self.continuation),
                    arguments[self.written.position].monotype,
                );
                for argument in arguments.iter_mut() {
                    self.rewrite(argument);
                }
                arguments.push(prefix);
                let function = Box::new(self.target.clone());
                *expression =
                    Expression::new(ExpressionKind::Apply { function, arguments }, monotype);
                return;
            }
        }
        if let ExpressionKind::Apply { function, arguments } = &mut expression.kind
            && matches!(function.kind, ExpressionKind::Local(id) if id == self.continuation)
            && arguments.len() == self.written.given
        {
            for argument in arguments.iter_mut() {
                self.rewrite(argument);
            }
            let placeholder = Expression::new(ExpressionKind::Unit, self.written.written);
            let value = std::mem::replace(&mut arguments[self.written.slot], placeholder);
            arguments[self.written.slot] =
                self.written.combined(self.accumulated.expression(), value);
            return;
        }
        for_each_child_mut(expression, &mut |child| self.rewrite(child));
    }
}

struct Outer<'w> {
    written: &'w Written,
    target: &'w Expression,
}

impl Outer<'_> {
    fn rewrite(&self, expression: &mut Expression) {
        let monotype = expression.monotype;
        if let Some(arguments) = self.written.self_call(expression)
            && let Some(Prefixed { prefix }) =
                self.written.wrapper(&arguments[self.written.position])
        {
            let prefix = prefix.clone();
            let continuation = Expression::new(
                ExpressionKind::Local(self.written.continuation),
                arguments[self.written.position].monotype,
            );
            let mut arguments = std::mem::take(arguments);
            arguments[self.written.position] = continuation;
            arguments.push(prefix);
            let function = Box::new(self.target.clone());
            *expression = Expression::new(ExpressionKind::Apply { function, arguments }, monotype);
            return;
        }
        for_each_child_mut(expression, &mut |child| self.rewrite(child));
    }
}

struct Search {
    function: FunctionId,
    arity: usize,
    position: usize,
    continuation: LocalId,
    given: usize,
    found: Option<(usize, &'static Foreign)>,
    fits: bool,
}

impl Search {
    fn visit(&mut self, expression: &Expression) {
        if let ExpressionKind::Apply { function: callee, arguments } = &expression.kind
            && matches!(callee.kind, ExpressionKind::Function(id) if id == self.function)
            && arguments.len() == self.arity
        {
            let passed = &arguments[self.position];
            if let Some((slot, operator, _)) = wrapper(passed, self.continuation, self.given) {
                match self.found {
                    Some((known, known_operator))
                        if known != slot || *known_operator != *operator =>
                    {
                        self.fits = false
                    }
                    _ => self.found = Some((slot, operator)),
                }
            } else if !matches!(passed.kind, ExpressionKind::Local(id) if id == self.continuation) {
                self.visit(passed);
            }
            for (index, argument) in arguments.iter().enumerate() {
                if index != self.position {
                    self.visit(argument);
                }
            }
            return;
        }
        if let ExpressionKind::Apply { function: callee, arguments } = &expression.kind
            && matches!(callee.kind, ExpressionKind::Local(id) if id == self.continuation)
            && arguments.len() == self.given
        {
            arguments.iter().for_each(|argument| self.visit(argument));
            return;
        }
        if matches!(expression.kind, ExpressionKind::Local(id) if id == self.continuation) {
            self.fits = false;
            return;
        }
        for_each_child(expression, &mut |child| self.visit(child));
    }
}

fn wrapper(
    expression: &Expression,
    continuation: LocalId,
    given: usize,
) -> Option<(usize, &'static Foreign, &Expression)> {
    let ExpressionKind::Lambda { parameters, body } = &expression.kind else { return None };
    let ExpressionKind::Apply { function, arguments } = &body.kind else { return None };
    if !matches!(function.kind, ExpressionKind::Local(id) if id == continuation)
        || parameters.len() != given
        || arguments.len() != given
    {
        return None;
    }
    let mut combined = None;
    for (index, (argument, parameter)) in arguments.iter().zip(parameters).enumerate() {
        if matches!(argument.kind, ExpressionKind::Local(id) if id == parameter.id) {
            continue;
        }
        let ExpressionKind::Foreign { foreign, arguments: operands } = &argument.kind else {
            return None;
        };
        let [prefix, value] = operands.as_slice() else { return None };
        let associative = matches!(
            **foreign,
            Foreign::Operator(
                Operator::IntAdd
                    | Operator::IntMultiply
                    | Operator::StringAppend
                    | Operator::BooleanAnd
                    | Operator::BooleanOr
                    | Operator::IntAnd
                    | Operator::IntOr
                    | Operator::IntXor
            )
        ) || (**foreign).calls(ARRAY_APPEND);
        let closed = !parameters.iter().any(|parameter| mentions_local(prefix, parameter.id))
            && !mentions_local(prefix, continuation);
        if combined.is_some()
            || !associative
            || !closed
            || !matches!(value.kind, ExpressionKind::Local(id) if id == parameter.id)
        {
            return None;
        }
        combined = Some((index, *foreign, prefix));
    }
    combined
}
