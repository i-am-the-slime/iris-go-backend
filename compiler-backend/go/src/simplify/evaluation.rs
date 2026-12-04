//! Closed Int and Boolean expressions that call functions, worked out at compile time.
//!
//! An expression that reads no local of the code around it is the same value at every run:
//! `length methods`, of a top-level array of ten strings, is `10` each time it is evaluated, which
//! lets a later ``i `mod` length methods`` be Go's `%` by a constant and an index below it skip its
//! bounds test. Such an expression, of type Int or Boolean, is evaluated here by an interpreter
//! of the monomorphic tree and replaced by its value.
//!
//! The interpreter knows only pure code: literals, records, arrays, constructors, functions and
//! closures, `let`, `if`, `case` with guards, and the Int, Boolean, Char and String operators.
//! Anything else, an effect, a foreign function, a Number, a failed match, gives up and leaves
//! the expression as it is, so that a program that fails still fails, at run time. So does an
//! Int that leaves the 32 bits PureScript gives it, whatever width Go's `int` wraps at.
//!
//! The work is small and bounded: an expression gets at most [`STEPS_PER_EXPRESSION`] steps and
//! the whole program [`STEPS_PER_PROGRAM`], and nesting deeper than [`DEPTH`] gives up, so that
//! only small constants are worked out and a long or endless computation is left to run.

use std::rc::Rc;

use smol_str::SmolStr;

use crate::foreign::{Comparison, Foreign, INT_DIVIDE, INT_MODULO, Operator};
use crate::monomorphic::traversal::{for_each_child_mut, free_locals, visit};
use crate::monomorphic::{
    Alternative, Binding, Expression, ExpressionKind, Function, FunctionId, Guard, Guarded,
    Literal, Local, LocalId, Pattern, PatternKind, RecordUpdate,
};
use crate::monotype::{Monotype, MonotypeId, Monotypes};
use rustc_hash::FxHashSet;

/// The steps one expression may take before it is left to run.
const STEPS_PER_EXPRESSION: usize = 10_000;

/// The steps the whole program's expressions may take together.
const STEPS_PER_PROGRAM: usize = 100_000;

/// The longest array a range builds.
const LITERAL_ELEMENTS_EVALUATED: usize = 1_000;

/// How deeply evaluations may nest.
const DEPTH: usize = 256;

/// The stack of the thread that evaluates: a main thread's usual eight MiB, ample for [`DEPTH`].
const STACK: usize = 8 << 20;

/// Replaces each closed Int or Boolean expression that calls a function by its value.
pub(super) fn evaluate_closed_scalars(functions: &mut [Function], monotypes: &Monotypes) {
    let scalars = scalar_monotypes(functions, monotypes);
    let scalars = &scalars;
    std::thread::scope(|scope| {
        let evaluating = std::thread::Builder::new()
            .name("evaluate-closed-scalars".into())
            .stack_size(STACK)
            .spawn_scoped(scope, || evaluate_all(functions, scalars));
        // Without a thread of its own, deep enough for the evaluation, nothing is evaluated.
        if let Ok(evaluating) = evaluating {
            evaluating.join().expect("closed-scalar evaluation panicked");
        }
    });
}

/// The Int and Boolean types among the program's, which [`Monotypes`] cannot tell another thread.
fn scalar_monotypes(functions: &[Function], monotypes: &Monotypes) -> FxHashSet<MonotypeId> {
    let mut scalars = FxHashSet::default();
    for function in functions {
        visit(&function.body, &mut |node| {
            if matches!(monotypes.get(node.monotype), Monotype::Int | Monotype::Boolean) {
                scalars.insert(node.monotype);
            }
        });
    }
    scalars
}

fn evaluate_all(functions: &mut [Function], scalars: &FxHashSet<MonotypeId>) {
    let mut budget = STEPS_PER_PROGRAM;
    for index in 0..functions.len() {
        let mut body = functions[index].body.clone();
        let mut rewriter =
            Rewriter { functions, scalars, budget: &mut budget, lambdas: vec![], changed: false };
        rewriter.rewrite(&mut body);
        if rewriter.changed {
            functions[index].body = body;
        }
    }
}

struct Rewriter<'a> {
    functions: &'a [Function],
    scalars: &'a FxHashSet<MonotypeId>,
    budget: &'a mut usize,
    /// The lambdas the enclosing `let`s bind, which an expression may call and still be
    /// closed: local functions such as a `where` clause's `go`.
    lambdas: Vec<Binding>,
    changed: bool,
}

impl Rewriter<'_> {
    fn rewrite(&mut self, expression: &mut Expression) {
        if *self.budget == 0 {
            return;
        }
        if self.is_candidate(expression)
            && let Some(literal) = self.evaluated(expression)
        {
            expression.kind = ExpressionKind::Literal(literal);
            self.changed = true;
            return;
        }
        let enclosing = self.lambdas.len();
        if let ExpressionKind::Let { bindings, .. } = &expression.kind {
            let lambdas = bindings.iter().filter(|binding| lambda(&binding.value).is_some());
            self.lambdas.extend(lambdas.cloned());
        }
        for_each_child_mut(expression, &mut |child| self.rewrite(child));
        self.lambdas.truncate(enclosing);
    }

    /// Whether the expression is an Int or Boolean that calls a function and reads no local
    /// bound outside it but the enclosing lambdas.
    fn is_candidate(&self, expression: &Expression) -> bool {
        self.scalars.contains(&expression.monotype)
            && calls_a_function(expression)
            && free_locals(expression).iter().all(|&local| self.is_lambda(local))
    }

    fn is_lambda(&self, local: LocalId) -> bool {
        self.lambdas.iter().any(|binding| binding.local.id == local)
    }

    fn evaluated(&mut self, expression: &Expression) -> Option<Literal> {
        let steps = STEPS_PER_EXPRESSION.min(*self.budget);
        let mut interpreter = Interpreter { functions: self.functions, steps, depth: 0 };
        let lambdas = Environment::default().with_lambdas(&self.lambdas);
        let value = interpreter.evaluate(expression, &lambdas);
        *self.budget -= steps - interpreter.steps;
        match value? {
            Value::Int(value) => Some(Literal::Int(value)),
            Value::Boolean(value) => Some(Literal::Boolean(value)),
            _ => None,
        }
    }
}

fn calls_a_function(expression: &Expression) -> bool {
    let mut calls = false;
    visit(expression, &mut |node| {
        calls |= matches!(node.kind, ExpressionKind::Apply { .. } | ExpressionKind::Function(_));
    });
    calls
}

#[derive(Clone)]
enum Value<'p> {
    Int(i64),
    Boolean(bool),
    Char(char),
    String(Rc<str>),
    Unit,
    Array(Rc<Vec<Value<'p>>>),
    Record(Rc<Vec<(SmolStr, Value<'p>)>>),
    Data {
        constructor: usize,
        arguments: Rc<Vec<Value<'p>>>,
    },
    /// A function of the program and the arguments it has been given so far.
    Function {
        id: FunctionId,
        arguments: Rc<Vec<Value<'p>>>,
    },
    /// A lambda, the locals it sees, and the arguments it has been given so far.
    Closure {
        parameters: &'p [Local],
        body: &'p Expression,
        environment: Environment<'p>,
        arguments: Rc<Vec<Value<'p>>>,
    },
}

/// The locals in scope, innermost first.
#[derive(Clone, Default)]
struct Environment<'p>(Option<Rc<Frame<'p>>>);

struct Frame<'p> {
    scope: Scope<'p>,
    outer: Environment<'p>,
}

enum Scope<'p> {
    Value(LocalId, Value<'p>),
    /// Lambdas a `let` binds together, which see each other.
    Lambdas(&'p [Binding]),
}

impl<'p> Environment<'p> {
    fn with(&self, local: LocalId, value: Value<'p>) -> Environment<'p> {
        let frame = Frame { scope: Scope::Value(local, value), outer: self.clone() };
        Environment(Some(Rc::new(frame)))
    }

    fn with_lambdas(&self, bindings: &'p [Binding]) -> Environment<'p> {
        let frame = Frame { scope: Scope::Lambdas(bindings), outer: self.clone() };
        Environment(Some(Rc::new(frame)))
    }

    fn lookup(&self, local: LocalId) -> Option<Value<'p>> {
        let mut current = self.0.as_ref();
        while let Some(frame) = current {
            match &frame.scope {
                Scope::Value(id, value) if *id == local => return Some(value.clone()),
                Scope::Lambdas(bindings) => {
                    if let Some(binding) = bindings.iter().find(|binding| binding.local.id == local)
                    {
                        let (parameters, body) = lambda(&binding.value)?;
                        let environment = Environment(Some(frame.clone()));
                        let arguments = Rc::default();
                        return Some(Value::Closure { parameters, body, environment, arguments });
                    }
                }
                Scope::Value(..) => {}
            }
            current = frame.outer.0.as_ref();
        }
        None
    }
}

/// The parameters and body of a lambda, under any coercions.
fn lambda(expression: &Expression) -> Option<(&[Local], &Expression)> {
    match &expression.kind {
        ExpressionKind::Lambda { parameters, body } => Some((parameters, body)),
        ExpressionKind::Coerce(inner) => lambda(inner),
        _ => None,
    }
}

struct Interpreter<'p> {
    functions: &'p [Function],
    steps: usize,
    depth: usize,
}

impl<'p> Interpreter<'p> {
    fn evaluate(
        &mut self,
        expression: &'p Expression,
        environment: &Environment<'p>,
    ) -> Option<Value<'p>> {
        if self.steps == 0 || self.depth >= DEPTH {
            return None;
        }
        self.steps -= 1;
        self.depth += 1;
        let value = self.step(expression, environment);
        self.depth -= 1;
        value
    }

    fn step(
        &mut self,
        expression: &'p Expression,
        environment: &Environment<'p>,
    ) -> Option<Value<'p>> {
        match &expression.kind {
            ExpressionKind::Literal(literal) => literal_value(literal),
            ExpressionKind::Unit => Some(Value::Unit),
            ExpressionKind::Array(elements) => {
                let elements = self.evaluate_all(elements, environment)?;
                Some(Value::Array(Rc::new(elements)))
            }
            ExpressionKind::Record(fields) => {
                let mut values = Vec::with_capacity(fields.len());
                for (label, value) in fields {
                    values.push((label.clone(), self.evaluate(value, environment)?));
                }
                Some(Value::Record(Rc::new(values)))
            }
            ExpressionKind::Access { record, label } => {
                let Value::Record(fields) = self.evaluate(record, environment)? else {
                    return None;
                };
                field(&fields, label)
            }
            ExpressionKind::Update { record, updates } => {
                let record = self.evaluate(record, environment)?;
                self.updated(record, updates, environment)
            }
            ExpressionKind::Local(local) => environment.lookup(*local),
            ExpressionKind::Function(id) => {
                let function = self.functions.get(id.0 as usize)?;
                if function.parameters.is_empty() {
                    self.evaluate(&function.body, &Environment::default())
                } else {
                    Some(Value::Function { id: *id, arguments: Rc::default() })
                }
            }
            ExpressionKind::Construct { constructor, arguments, .. } => {
                let arguments = self.evaluate_all(arguments, environment)?;
                Some(Value::Data { constructor: *constructor, arguments: Rc::new(arguments) })
            }
            ExpressionKind::Foreign { foreign: Foreign::Unit, arguments }
                if arguments.is_empty() =>
            {
                Some(Value::Unit)
            }
            ExpressionKind::Foreign { foreign: Foreign::Range, arguments } => {
                let bounds = self.evaluate_all(arguments, environment)?;
                let [start, end] = bounds.as_slice() else { return None };
                range(start.clone(), end.clone())
            }
            ExpressionKind::Foreign { foreign, arguments } if is_euclidean(foreign) => {
                let arguments = self.evaluate_all(arguments, environment)?;
                euclidean(foreign, &arguments)
            }
            ExpressionKind::Foreign { foreign: Foreign::Operator(operator), arguments } => {
                let arguments = self.evaluate_all(arguments, environment)?;
                operate(*operator, &arguments)
            }
            ExpressionKind::Apply { function, arguments } => {
                let function = self.evaluate(function, environment)?;
                let arguments = self.evaluate_all(arguments, environment)?;
                self.apply(function, arguments)
            }
            ExpressionKind::Lambda { parameters, body } => Some(Value::Closure {
                parameters,
                body,
                environment: environment.clone(),
                arguments: Rc::default(),
            }),
            ExpressionKind::Coerce(inner) => self.evaluate(inner, environment),
            ExpressionKind::Let { bindings, body } => {
                let environment = self.bound(bindings, environment)?;
                self.evaluate(body, &environment)
            }
            ExpressionKind::If { condition, then, otherwise } => {
                match self.evaluate(condition, environment)? {
                    Value::Boolean(true) => self.evaluate(then, environment),
                    Value::Boolean(false) => self.evaluate(otherwise, environment),
                    _ => None,
                }
            }
            ExpressionKind::Case { scrutinees, alternatives } => {
                let scrutinees = self.evaluate_all(scrutinees, environment)?;
                self.chosen(&scrutinees, alternatives, environment)
            }
            ExpressionKind::Foreign { .. }
            | ExpressionKind::Reuse { .. }
            | ExpressionKind::UniqueEdge { .. }
            | ExpressionKind::UniqueEdges { .. }
            | ExpressionKind::EffectPure(_)
            | ExpressionKind::EffectBind { .. }
            | ExpressionKind::EffectEach { .. }
            | ExpressionKind::Fail(_) => None,
        }
    }

    fn evaluate_all(
        &mut self,
        expressions: &'p [Expression],
        environment: &Environment<'p>,
    ) -> Option<Vec<Value<'p>>> {
        expressions.iter().map(|expression| self.evaluate(expression, environment)).collect()
    }

    /// The value of applying `function` to `arguments`, which may be more or fewer than it takes.
    fn apply(
        &mut self,
        mut function: Value<'p>,
        mut arguments: Vec<Value<'p>>,
    ) -> Option<Value<'p>> {
        loop {
            let (parameters, body, environment, given, id) = match function {
                Value::Function { id, arguments: given } => {
                    let called = self.functions.get(id.0 as usize)?;
                    let parameters = called.parameters.as_slice();
                    (parameters, &called.body, Environment::default(), given, Some(id))
                }
                Value::Closure { parameters, body, environment, arguments: given } => {
                    (parameters, body, environment, given, None)
                }
                _ => return None,
            };
            let mut all: Vec<Value<'p>> = given.iter().cloned().collect();
            all.append(&mut arguments);
            if all.len() < parameters.len() {
                let arguments = Rc::new(all);
                return Some(match id {
                    Some(id) => Value::Function { id, arguments },
                    None => Value::Closure { parameters, body, environment, arguments },
                });
            }
            let rest = all.split_off(parameters.len());
            let mut environment = environment;
            for (parameter, argument) in parameters.iter().zip(all) {
                environment = environment.with(parameter.id, argument);
            }
            let result = self.evaluate(body, &environment)?;
            if rest.is_empty() {
                return Some(result);
            }
            function = result;
            arguments = rest;
        }
    }

    /// The environment with a `let`'s bindings: values evaluated in order, and runs of lambdas
    /// bound together so that they see each other.
    fn bound(
        &mut self,
        bindings: &'p [Binding],
        environment: &Environment<'p>,
    ) -> Option<Environment<'p>> {
        let mut environment = environment.clone();
        let mut start = 0;
        while start < bindings.len() {
            let lambdas =
                bindings[start..].iter().take_while(|binding| lambda(&binding.value).is_some());
            let count = lambdas.count();
            if count > 0 {
                environment = environment.with_lambdas(&bindings[start..start + count]);
                start += count;
                continue;
            }
            let binding = &bindings[start];
            let value = self.evaluate(&binding.value, &environment)?;
            environment = environment.with(binding.local.id, value);
            start += 1;
        }
        Some(environment)
    }

    fn updated(
        &mut self,
        record: Value<'p>,
        updates: &'p [RecordUpdate],
        environment: &Environment<'p>,
    ) -> Option<Value<'p>> {
        let Value::Record(fields) = record else { return None };
        let mut fields: Vec<(SmolStr, Value<'p>)> = fields.as_ref().clone();
        for update in updates {
            let (label, value) = match update {
                RecordUpdate::Leaf { label, value } => (label, self.evaluate(value, environment)?),
                RecordUpdate::Branch { label, updates } => {
                    let inner = field(&fields, label)?;
                    (label, self.updated(inner, updates, environment)?)
                }
            };
            let slot = fields.iter_mut().find(|(name, _)| name == label)?;
            slot.1 = value;
        }
        Some(Value::Record(Rc::new(fields)))
    }

    /// The value of the first alternative whose patterns and guards hold.
    fn chosen(
        &mut self,
        scrutinees: &[Value<'p>],
        alternatives: &'p [Alternative],
        environment: &Environment<'p>,
    ) -> Option<Value<'p>> {
        for alternative in alternatives {
            if alternative.patterns.len() != scrutinees.len() {
                return None;
            }
            let mut matched = environment.clone();
            let mut matches = true;
            for (pattern, scrutinee) in alternative.patterns.iter().zip(scrutinees) {
                if !bind(pattern, scrutinee, &mut matched)? {
                    matches = false;
                    break;
                }
            }
            if !matches {
                continue;
            }
            match &alternative.body {
                Guarded::Unconditional(body) => return self.evaluate(body, &matched),
                Guarded::Guards(branches) => {
                    for branch in branches {
                        if let Some(guarded) = self.guarded(&branch.guards, &matched)? {
                            return self.evaluate(&branch.body, &guarded);
                        }
                    }
                }
            }
        }
        None
    }

    /// The environment the guards bind, if they all hold.
    fn guarded(
        &mut self,
        guards: &'p [Guard],
        environment: &Environment<'p>,
    ) -> Option<Option<Environment<'p>>> {
        let mut environment = environment.clone();
        for guard in guards {
            match guard {
                Guard::Boolean(condition) => match self.evaluate(condition, &environment)? {
                    Value::Boolean(true) => {}
                    Value::Boolean(false) => return Some(None),
                    _ => return None,
                },
                Guard::Pattern { pattern, value } => {
                    let value = self.evaluate(value, &environment)?;
                    if !bind(pattern, &value, &mut environment)? {
                        return Some(None);
                    }
                }
            }
        }
        Some(Some(environment))
    }
}

/// Whether the value matches the pattern, binding the pattern's locals in `environment`; `None`
/// where the interpreter cannot tell.
fn bind<'p>(
    pattern: &'p Pattern,
    value: &Value<'p>,
    environment: &mut Environment<'p>,
) -> Option<bool> {
    match (&pattern.kind, value) {
        (PatternKind::Wildcard, _) => Some(true),
        (PatternKind::Variable(local), value) => {
            *environment = environment.with(local.id, value.clone());
            Some(true)
        }
        (PatternKind::Named { local, pattern }, value) => {
            *environment = environment.with(local.id, value.clone());
            bind(pattern, value, environment)
        }
        (PatternKind::Literal(literal), value) => Some(equal(&literal_value(literal)?, value)?),
        (PatternKind::Array(patterns), Value::Array(elements)) => {
            if patterns.len() != elements.len() {
                return Some(false);
            }
            all_bind(patterns.iter().zip(elements.iter()), environment)
        }
        (PatternKind::Record(fields), Value::Record(values)) => {
            let mut pairs = vec![];
            for (label, pattern) in fields {
                pairs.push((pattern, field(values, label)?));
            }
            for (pattern, value) in &pairs {
                if !bind(pattern, value, environment)? {
                    return Some(false);
                }
            }
            Some(true)
        }
        (
            PatternKind::Constructor { constructor, arguments: patterns, .. },
            Value::Data { constructor: built, arguments },
        ) => {
            if constructor != built {
                return Some(false);
            }
            if patterns.len() != arguments.len() {
                return None;
            }
            all_bind(patterns.iter().zip(arguments.iter()), environment)
        }
        _ => None,
    }
}

fn all_bind<'p, 'v>(
    pairs: impl Iterator<Item = (&'p Pattern, &'v Value<'p>)>,
    environment: &mut Environment<'p>,
) -> Option<bool>
where
    'p: 'v,
{
    for (pattern, value) in pairs {
        if !bind(pattern, value, environment)? {
            return Some(false);
        }
    }
    Some(true)
}

fn field<'p>(fields: &[(SmolStr, Value<'p>)], label: &str) -> Option<Value<'p>> {
    fields.iter().find(|(name, _)| name == label).map(|(_, value)| value.clone())
}

fn literal_value<'p>(literal: &Literal) -> Option<Value<'p>> {
    match literal {
        Literal::Int(value) => int(*value),
        Literal::Boolean(value) => Some(Value::Boolean(*value)),
        Literal::Char(value) => Some(Value::Char(*value)),
        Literal::String(value) => Some(Value::String(Rc::from(value.as_str()))),
        Literal::Number(_) | Literal::Utf16(_) => None,
    }
}

/// An Int within PureScript's 32 bits, where every width of Go's `int` agrees.
fn int<'p>(value: i64) -> Option<Value<'p>> {
    i32::try_from(value).is_ok().then_some(Value::Int(value))
}

fn equal(left: &Value<'_>, right: &Value<'_>) -> Option<bool> {
    match (left, right) {
        (Value::Int(left), Value::Int(right)) => Some(left == right),
        (Value::Boolean(left), Value::Boolean(right)) => Some(left == right),
        (Value::Char(left), Value::Char(right)) => Some(left == right),
        (Value::String(left), Value::String(right)) => Some(left == right),
        _ => None,
    }
}

fn operate<'p>(operator: Operator, arguments: &[Value<'p>]) -> Option<Value<'p>> {
    use Value::{Boolean, Int};
    match (operator, arguments) {
        (Operator::IntAdd, [Int(left), Int(right)]) => int(left + right),
        (Operator::IntSubtract, [Int(left), Int(right)]) => int(left - right),
        (Operator::IntMultiply, [Int(left), Int(right)]) => int(left.checked_mul(*right)?),
        (Operator::IntNegate, [Int(value)]) => int(-value),
        (Operator::IntAnd, [Int(left), Int(right)]) => int(left & right),
        (Operator::IntOr, [Int(left), Int(right)]) => int(left | right),
        (Operator::IntXor, [Int(left), Int(right)]) => int(left ^ right),
        (Operator::IntComplement, [Int(value)]) => int(!value),
        (Operator::BooleanAnd, [Boolean(left), Boolean(right)]) => Some(Boolean(*left && *right)),
        (Operator::BooleanOr, [Boolean(left), Boolean(right)]) => Some(Boolean(*left || *right)),
        (Operator::BooleanNot, [Boolean(value)]) => Some(Boolean(!value)),
        (Operator::StringAppend, [Value::String(left), Value::String(right)]) => {
            Some(Value::String(Rc::from(format!("{left}{right}"))))
        }
        (Operator::ArrayLength, [Value::Array(elements)]) => int(elements.len() as i64),
        (Operator::ArrayIndex, [Value::Array(elements), Int(index)]) => {
            elements.get(usize::try_from(*index).ok()?).cloned()
        }
        (Operator::Compare(comparison), [left, right]) => compare(comparison, left, right),
        _ => None,
    }
}

/// `Array.range start end`: the Ints from `start` to `end`, up or down, both included.
fn range<'p>(start: Value<'p>, end: Value<'p>) -> Option<Value<'p>> {
    let (Value::Int(start), Value::Int(end)) = (start, end) else { return None };
    if start.abs_diff(end) >= LITERAL_ELEMENTS_EVALUATED as u64 {
        return None;
    }
    let elements: Vec<Value<'p>> = match start <= end {
        true => (start..=end).map(Value::Int).collect(),
        false => (end..=start).rev().map(Value::Int).collect(),
    };
    Some(Value::Array(Rc::new(elements)))
}

/// Whether the foreign is PureScript's `div` or `mod` of Ints.
fn is_euclidean(foreign: &Foreign) -> bool {
    foreign.calls(INT_DIVIDE) || foreign.calls(INT_MODULO)
}

/// PureScript's Euclidean `div` or `mod`, which give zero for a zero divisor.
fn euclidean<'p>(foreign: &Foreign, arguments: &[Value<'p>]) -> Option<Value<'p>> {
    let [Value::Int(dividend), Value::Int(divisor)] = arguments else { return None };
    if *divisor == 0 {
        return int(0);
    }
    match foreign.calls(INT_DIVIDE) {
        true => int(dividend.checked_div_euclid(*divisor)?),
        false => int(dividend.checked_rem_euclid(*divisor)?),
    }
}

fn compare<'p>(comparison: Comparison, left: &Value<'p>, right: &Value<'p>) -> Option<Value<'p>> {
    let ordering = match (left, right) {
        (Value::Int(left), Value::Int(right)) => left.cmp(right),
        (Value::Boolean(left), Value::Boolean(right)) => left.cmp(right),
        (Value::Char(left), Value::Char(right)) => left.cmp(right),
        _ => return None,
    };
    let holds = match comparison {
        Comparison::Equal => ordering.is_eq(),
        Comparison::NotEqual => ordering.is_ne(),
        Comparison::LessThan => ordering.is_lt(),
        Comparison::LessThanOrEqual => ordering.is_le(),
        Comparison::GreaterThan => ordering.is_gt(),
        Comparison::GreaterThanOrEqual => ordering.is_ge(),
        Comparison::GreaterThanOrUnordered | Comparison::GreaterThanOrEqualOrUnordered => {
            return None;
        }
    };
    Some(Value::Boolean(holds))
}
