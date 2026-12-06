//! An Int function that answers `e + f …` of a call of itself, as `length (Cons _ t) = 1 +
//! length t` does, runs as a loop that carries the sum so far.
//!
//! # Shape in
//!
//! A function whose result is an Int and some of whose answers, through lets, ifs and cases, are
//! `e ⊕ f a…`: a saturated call of itself as the right operand of one associative operator `⊕`
//! (`+`, `*`, `.&.`, `.|.`, `xor`), the same in every such answer.
//!
//! # Shape out
//!
//! A worker that takes the parameters and the value accumulated so far, `acc`, and answers
//! `acc ⊕ r` where the function answered `r`, calls itself with `acc ⊕ e` where it answered
//! `e ⊕ f a…`, and with `acc` unchanged where it called itself in tail position. The function calls
//! the worker with the identity of `⊕`. The worker's calls of itself are tail calls, which the
//! emitter makes a loop.
//!
//! `e` is bound before the call's arguments are, so it is evaluated where it was. Go's Int wraps
//! at 64 bits, under which every one of these operators is still associative, so the order the
//! values are combined in does not change the answer.
//!
//! # Why not earlier
//!
//! The functions it rewrites are the lifted local functions of `where` clauses, which exist once
//! simplification has lifted them.
//!
//! # Relies on
//!
//! Simplification, which leaves the operators as `Foreign` operators and calls of known functions
//! as `Apply` of `Function`.
//!
//! # Leaves for
//!
//! The emitter's tail loops.
//!
//! # Pays on
//!
//! <a list's length and sum of squares by right recursion over 1 000 000 cells, see the commit>.
//!
//! # Fires on
//!
//! go_style 1807500002.

use rustc_hash::FxHashMap;
use smol_str::SmolStr;

use crate::foreign::{Foreign, Operator};
use crate::monomorphic::traversal::{collect_binders, visit};
use crate::monomorphic::{
    Binding, Expression, ExpressionKind, Function, FunctionId, Guarded, Literal, Local, Program,
};
use crate::monotype::{Monotype, MonotypeId, Monotypes};

/// Gives every Int function that answers an associative operator applied to a call of itself a
/// worker that carries the operator's value so far.
pub(crate) fn accumulate_associative_recursions(program: &mut Program, monotypes: &mut Monotypes) {
    let mut next_local = first_unused_local(program);
    for index in 0..program.functions.len() {
        let id = FunctionId(index as u32);
        let Some(operator) = accumulated_operator(program, id, monotypes) else { continue };
        let worker = FunctionId(program.functions.len() as u32);
        let function = &mut program.functions[index];
        let int = function.result;
        let accumulator = Local::fresh(&mut next_local, SmolStr::new("accumulator"), int);
        let mut parameter_types: Vec<MonotypeId> =
            function.parameters.iter().map(|parameter| parameter.monotype).collect();
        parameter_types.push(int);
        let worker_type = curried(monotypes, &parameter_types, int);
        let mut accumulating = Accumulating {
            function: id,
            worker,
            worker_type,
            operator,
            accumulator: &accumulator,
            arity: function.parameters.len(),
            next_local: &mut next_local,
        };
        let mut body =
            std::mem::replace(&mut function.body, Expression::new(ExpressionKind::Unit, int));
        accumulating.answers(&mut body);
        let parameters: Vec<Local> = function
            .parameters
            .iter()
            .map(|parameter| {
                Local::fresh(accumulating.next_local, parameter.name.clone(), parameter.monotype)
            })
            .collect();
        let mut arguments: Vec<Expression> = parameters.iter().map(Local::expression).collect();
        arguments.push(literal(identity(operator), int));
        let started = Expression::new(
            ExpressionKind::Apply {
                function: Box::new(Expression::new(ExpressionKind::Function(worker), worker_type)),
                arguments,
            },
            int,
        );
        let mut worker_parameters = std::mem::replace(&mut function.parameters, parameters);
        worker_parameters.push(accumulator.clone());
        function.body = started.located(function.body.position);
        let worker_function = Function {
            name: SmolStr::new(format!("{}Accumulated", function.name)),
            origin: function.origin,
            parameters: worker_parameters,
            result: int,
            body,
            position: function.position,
            on_first_use: false,
        };
        program.functions.push(worker_function);
    }
}

/// The operator a function's answers apply to calls of itself, when they all apply one.
fn accumulated_operator(
    program: &Program,
    id: FunctionId,
    monotypes: &Monotypes,
) -> Option<Operator> {
    let function = program.function(id);
    if function.parameters.is_empty() || !matches!(monotypes.get(function.result), Monotype::Int) {
        return None;
    }
    let arity = function.parameters.len();
    let mut operator = None;
    let mut consistent = true;
    for_each_answer(&function.body, &mut |answer| match classify(answer, id, arity) {
        Answer::Step { operator: found, .. } => {
            consistent &= operator.is_none_or(|known| known == found);
            operator = Some(found);
        }
        Answer::Tail(_) | Answer::Finished => {}
        Answer::Elsewhere(callee) => {
            consistent &= !mentions_function(&program.function(callee).body, id);
        }
    });
    operator.filter(|_| consistent)
}

enum Answer<'e> {
    /// `e ⊕ f a…`.
    Step {
        operator: Operator,
        operand: &'e Expression,
        arguments: &'e [Expression],
    },
    /// `f a…` in tail position.
    Tail(&'e [Expression]),
    /// A call of another function in tail position.
    Elsewhere(FunctionId),
    Finished,
}

fn classify(answer: &Expression, function: FunctionId, arity: usize) -> Answer<'_> {
    fn calls_itself(
        expression: &Expression,
        function: FunctionId,
        arity: usize,
    ) -> Option<&[Expression]> {
        match &expression.kind {
            ExpressionKind::Apply { function: called, arguments }
                if matches!(called.kind, ExpressionKind::Function(callee) if callee == function)
                    && arguments.len() == arity =>
            {
                Some(arguments.as_slice())
            }
            _ => None,
        }
    }
    if let Some(arguments) = calls_itself(answer, function, arity) {
        return Answer::Tail(arguments);
    }
    match &answer.kind {
        ExpressionKind::Foreign { foreign: Foreign::Operator(operator), arguments }
            if is_associative(*operator) =>
        {
            match arguments.as_slice() {
                [operand, call] => match calls_itself(call, function, arity) {
                    Some(arguments) => Answer::Step { operator: *operator, operand, arguments },
                    None => Answer::Finished,
                },
                _ => Answer::Finished,
            }
        }
        ExpressionKind::Apply { function: called, .. } => match called.kind {
            ExpressionKind::Function(callee) => Answer::Elsewhere(callee),
            _ => Answer::Finished,
        },
        _ => Answer::Finished,
    }
}

fn is_associative(operator: Operator) -> bool {
    matches!(
        operator,
        Operator::IntAdd
            | Operator::IntMultiply
            | Operator::IntAnd
            | Operator::IntOr
            | Operator::IntXor
    )
}

fn identity(operator: Operator) -> i64 {
    match operator {
        Operator::IntMultiply => 1,
        Operator::IntAnd => -1,
        _ => 0,
    }
}

struct Accumulating<'a> {
    function: FunctionId,
    worker: FunctionId,
    worker_type: MonotypeId,
    operator: Operator,
    accumulator: &'a Local,
    arity: usize,
    next_local: &'a mut u32,
}

impl Accumulating<'_> {
    /// Rewrites every answer of the function's body into the worker's.
    fn answers(&mut self, body: &mut Expression) {
        for_each_answer_mut(body, &mut |answer| {
            let int = answer.monotype;
            let position = answer.position;
            let rewritten = match classify(answer, self.function, self.arity) {
                Answer::Step { operand, arguments, .. } => {
                    let (bindings, operand) = self.bound(operand.clone());
                    let combined = self.combined(self.accumulator.expression(), operand, int);
                    let mut arguments = arguments.to_vec();
                    arguments.push(combined);
                    let call = self.worker_call(arguments, int);
                    with_bindings(bindings, call)
                }
                Answer::Tail(arguments) => {
                    let mut arguments = arguments.to_vec();
                    arguments.push(self.accumulator.expression());
                    self.worker_call(arguments, int)
                }
                Answer::Elsewhere(_) | Answer::Finished => {
                    if matches!(answer.kind, ExpressionKind::Fail(_)) {
                        return;
                    }
                    if matches!(answer.kind, ExpressionKind::Literal(Literal::Int(value)) if value == identity(self.operator))
                    {
                        self.accumulator.expression()
                    } else {
                        self.combined(self.accumulator.expression(), answer.clone(), int)
                    }
                }
            };
            *answer = rewritten.located(position);
        });
    }

    /// The operand bound to a local of its own, so that it is evaluated before the arguments,
    /// unless it is a local or a literal already.
    fn bound(&mut self, operand: Expression) -> (Vec<Binding>, Expression) {
        if matches!(operand.kind, ExpressionKind::Local(_) | ExpressionKind::Literal(_)) {
            return (vec![], operand);
        }
        let local = Local::fresh(self.next_local, SmolStr::new("operand"), operand.monotype);
        let reference = local.expression();
        (vec![Binding { local, value: operand }], reference)
    }

    fn combined(&self, left: Expression, right: Expression, int: MonotypeId) -> Expression {
        let foreign = Foreign::Operator(self.operator).interned();
        Expression::new(ExpressionKind::Foreign { foreign, arguments: vec![left, right] }, int)
    }

    fn worker_call(&self, arguments: Vec<Expression>, int: MonotypeId) -> Expression {
        let function = Expression::new(ExpressionKind::Function(self.worker), self.worker_type);
        Expression::new(ExpressionKind::Apply { function: Box::new(function), arguments }, int)
    }
}

fn with_bindings(bindings: Vec<Binding>, body: Expression) -> Expression {
    if bindings.is_empty() {
        return body;
    }
    let monotype = body.monotype;
    Expression::new(ExpressionKind::Let { bindings, body: Box::new(body) }, monotype)
}

fn literal(value: i64, int: MonotypeId) -> Expression {
    Expression::new(ExpressionKind::Literal(Literal::Int(value)), int)
}

fn curried(monotypes: &mut Monotypes, parameters: &[MonotypeId], result: MonotypeId) -> MonotypeId {
    parameters.iter().rev().fold(result, |result, &parameter| monotypes.function(parameter, result))
}

/// Every expression a body answers with: what its lets, ifs and cases lead to.
fn for_each_answer<'e>(expression: &'e Expression, visit_answer: &mut impl FnMut(&'e Expression)) {
    match &expression.kind {
        ExpressionKind::Let { body, .. } => for_each_answer(body, visit_answer),
        ExpressionKind::If { then, otherwise, .. } => {
            for_each_answer(then, visit_answer);
            for_each_answer(otherwise, visit_answer);
        }
        ExpressionKind::Case { alternatives, .. } => {
            for alternative in alternatives {
                match &alternative.body {
                    Guarded::Unconditional(body) => for_each_answer(body, visit_answer),
                    Guarded::Guards(branches) => branches
                        .iter()
                        .for_each(|branch| for_each_answer(&branch.body, visit_answer)),
                }
            }
        }
        _ => visit_answer(expression),
    }
}

fn for_each_answer_mut(
    expression: &mut Expression,
    visit_answer: &mut impl FnMut(&mut Expression),
) {
    match &mut expression.kind {
        ExpressionKind::Let { body, .. } => for_each_answer_mut(body, visit_answer),
        ExpressionKind::If { then, otherwise, .. } => {
            for_each_answer_mut(then, visit_answer);
            for_each_answer_mut(otherwise, visit_answer);
        }
        ExpressionKind::Case { alternatives, .. } => {
            for alternative in alternatives {
                match &mut alternative.body {
                    Guarded::Unconditional(body) => for_each_answer_mut(body, visit_answer),
                    Guarded::Guards(branches) => branches
                        .iter_mut()
                        .for_each(|branch| for_each_answer_mut(&mut branch.body, visit_answer)),
                }
            }
        }
        _ => visit_answer(expression),
    }
}

fn mentions_function(expression: &Expression, function: FunctionId) -> bool {
    let mut found = false;
    visit(expression, &mut |node| {
        found |= matches!(node.kind, ExpressionKind::Function(id) if id == function);
    });
    found
}

fn first_unused_local(program: &Program) -> u32 {
    let mut next_local = 0;
    for function in &program.functions {
        for parameter in &function.parameters {
            next_local = next_local.max(parameter.id.0 + 1);
        }
        let mut binders = FxHashMap::default();
        collect_binders(&function.body, &mut binders);
        for id in binders.keys() {
            next_local = next_local.max(id.0 + 1);
        }
    }
    next_local
}
