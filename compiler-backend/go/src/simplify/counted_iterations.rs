use rustc_hash::{FxHashMap, FxHashSet};
use smol_str::SmolStr;

use crate::foreign::{Comparison, Foreign, Operator};
use crate::monomorphic::traversal::{collect_binders, for_each_child_mut, mentions_local};
use crate::monomorphic::{
    Expression, ExpressionKind, Function, FunctionId, Guarded, Literal, LocalId, PatternKind,
};
use crate::monotype::{Monotype, MonotypeId, Monotypes};
use crate::purity::runs_any_effect;

pub(super) fn add_counted_iterations(functions: &mut [Function], monotypes: &mut Monotypes) {
    let int = monotypes.intern(Monotype::Int);
    let boolean = monotypes.intern(Monotype::Boolean);
    let numerals = Numerals::of(functions, int);
    if numerals.producers.is_empty() {
        return;
    }
    for function in functions {
        let mut counting = Counting {
            numerals: &numerals,
            int,
            boolean,
            known: FxHashMap::default(),
            changed: false,
        };
        counting.rewrite(&mut function.body);
    }
}

struct Numerals {
    producers: FxHashSet<FunctionId>,
    constants: FxHashMap<FunctionId, i64>,
}

impl Numerals {
    fn of(functions: &[Function], int: MonotypeId) -> Numerals {
        let mut constants = FxHashMap::default();
        for (index, function) in functions.iter().enumerate() {
            let [_, seed] = function.parameters.as_slice() else { continue };
            if function.result != int || seed.monotype != int {
                continue;
            }
            let lambda = Lambda { function: function.parameters[0].id, seed: seed.id };
            if let Some(count) = lambda.applications(&function.body) {
                constants.insert(FunctionId(index as u32), count);
            }
        }
        let mut numerals = Numerals { producers: FxHashSet::default(), constants };
        for (index, function) in functions.iter().enumerate() {
            let id = FunctionId(index as u32);
            if numerals.is_producer(id, function, int) {
                numerals.producers.insert(id);
            }
        }
        numerals
    }

    fn is_producer(&self, id: FunctionId, function: &Function, int: MonotypeId) -> bool {
        let [count] = function.parameters.as_slice() else { return false };
        if count.monotype != int {
            return false;
        }
        let ExpressionKind::Case { scrutinees, alternatives } = &function.body.kind else {
            return false;
        };
        let [scrutinee] = scrutinees.as_slice() else { return false };
        if scrutinee.kind != ExpressionKind::Local(count.id) {
            return false;
        }
        let [zero, other] = alternatives.as_slice() else { return false };
        let ([zero_pattern], [other_pattern]) =
            (zero.patterns.as_slice(), other.patterns.as_slice())
        else {
            return false;
        };
        let (Guarded::Unconditional(zero_body), Guarded::Unconditional(other_body)) =
            (&zero.body, &other.body)
        else {
            return false;
        };
        if zero_pattern.kind != PatternKind::Literal(Literal::Int(0)) {
            return false;
        }
        let predecessor_of = match &other_pattern.kind {
            PatternKind::Variable(local) => local.id,
            PatternKind::Wildcard => count.id,
            _ => return false,
        };
        let zero_is_zero = match zero_body.kind {
            ExpressionKind::Function(constant) => self.constants.get(&constant) == Some(&0),
            _ => false,
        };
        zero_is_zero && self.is_successor(id, other_body, predecessor_of)
    }

    fn is_successor(&self, id: FunctionId, body: &Expression, counted: LocalId) -> bool {
        let ExpressionKind::Let { bindings, body } = &body.kind else { return false };
        let [binding] = bindings.as_slice() else { return false };
        let ExpressionKind::Apply { function, arguments } = &binding.value.kind else {
            return false;
        };
        let [argument] = arguments.as_slice() else { return false };
        let is_predecessor = matches!(&argument.kind,
            ExpressionKind::Foreign { foreign: Foreign::Operator(Operator::IntSubtract), arguments }
                if matches!(arguments.as_slice(), [left, right]
                    if left.kind == ExpressionKind::Local(counted)
                        && right.kind == ExpressionKind::Literal(Literal::Int(1))));
        if function.kind != ExpressionKind::Function(id) || !is_predecessor {
            return false;
        }
        let ExpressionKind::Lambda { parameters, body } = &body.kind else { return false };
        let [function, seed] = parameters.as_slice() else { return false };
        let lambda = Lambda { function: function.id, seed: seed.id };
        lambda.applications_after(body, binding.local.id) == Some(1)
    }
}

struct Lambda {
    function: LocalId,
    seed: LocalId,
}

impl Lambda {
    fn applications(&self, body: &Expression) -> Option<i64> {
        match &body.kind {
            ExpressionKind::Local(id) if *id == self.seed => Some(0),
            ExpressionKind::Apply { function, arguments } => {
                let [argument] = arguments.as_slice() else { return None };
                (function.kind == ExpressionKind::Local(self.function))
                    .then(|| self.applications(argument).map(|count| count + 1))?
            }
            _ => None,
        }
    }

    fn applications_after(&self, body: &Expression, predecessor: LocalId) -> Option<i64> {
        let ExpressionKind::Apply { function, arguments } = &body.kind else { return None };
        match arguments.as_slice() {
            [argument] if function.kind == ExpressionKind::Local(self.function) => {
                let inner = &argument.kind;
                let ExpressionKind::Apply { function, arguments } = inner else { return None };
                let iterates = function.kind == ExpressionKind::Local(predecessor)
                    && matches!(arguments.as_slice(), [f, x]
                        if f.kind == ExpressionKind::Local(self.function)
                            && x.kind == ExpressionKind::Local(self.seed));
                iterates.then_some(1)
            }
            [f, argument] if function.kind == ExpressionKind::Local(predecessor) => {
                let applied_first = f.kind == ExpressionKind::Local(self.function)
                    && matches!(&argument.kind, ExpressionKind::Apply { function, arguments }
                        if function.kind == ExpressionKind::Local(self.function)
                            && matches!(arguments.as_slice(), [x]
                                if x.kind == ExpressionKind::Local(self.seed)));
                applied_first.then_some(1)
            }
            _ => None,
        }
    }
}

#[derive(Clone)]
struct Measured {
    amount: Expression,
    counts: Vec<Expression>,
}

#[derive(Clone)]
enum Known {
    Iterator(Measured),
    Shift(Measured),
}

struct Counting<'a> {
    numerals: &'a Numerals,
    int: MonotypeId,
    boolean: MonotypeId,
    known: FxHashMap<LocalId, Known>,
    changed: bool,
}

impl Counting<'_> {
    fn rewrite(&mut self, expression: &mut Expression) {
        if expression.monotype == self.int
            && let Some(sum) = self.shifted_seed(expression)
        {
            *expression = self.guarded(sum, expression.position);
            self.changed = true;
            return;
        }
        if let ExpressionKind::Let { bindings, .. } = &expression.kind {
            for binding in bindings {
                let known = match self.iterator(&binding.value) {
                    Some(iterator) => Some(Known::Iterator(iterator)),
                    None => self.shift(&binding.value).map(Known::Shift),
                };
                if let Some(known) = known {
                    self.known.insert(binding.local.id, known);
                }
            }
        }
        let changed_before = self.changed;
        self.changed = false;
        for_each_child_mut(expression, &mut |child| self.rewrite(child));
        if self.changed {
            self.drop_counted_left_unused(expression);
        }
        self.changed |= changed_before;
    }

    fn drop_counted_left_unused(&self, expression: &mut Expression) {
        let ExpressionKind::Let { bindings, body } = &mut expression.kind else { return };
        let used = |local: LocalId, bindings: &[crate::monomorphic::Binding], body: &Expression| {
            mentions_local(body, local)
                || bindings.iter().any(|binding| mentions_local(&binding.value, local))
        };
        let mut index = 0;
        while index < bindings.len() {
            let local = bindings[index].local.id;
            let counted = self.known.contains_key(&local);
            if counted && !used(local, bindings, body) {
                bindings.remove(index);
            } else {
                index += 1;
            }
        }
        if bindings.is_empty() {
            let body = std::mem::replace(
                &mut **body,
                Expression::new(ExpressionKind::Unit, expression.monotype),
            );
            *expression = body;
        }
    }

    fn guarded(
        &self,
        sum: Measured,
        position: Option<crate::monomorphic::SourcePosition>,
    ) -> Expression {
        let Measured { amount, counts } = sum;
        let mut distinct: Vec<Expression> = vec![];
        for count in counts {
            let known_natural =
                matches!(count.kind, ExpressionKind::Literal(Literal::Int(value)) if value >= 0);
            if !known_natural && !distinct.contains(&count) {
                distinct.push(count);
            }
        }
        let negative = distinct.into_iter().map(|count| {
            let zero = Expression::new(ExpressionKind::Literal(Literal::Int(0)), self.int);
            operation(Operator::Compare(Comparison::LessThan), vec![count, zero], self.boolean)
        });
        let any_negative = negative
            .reduce(|left, right| operation(Operator::BooleanOr, vec![left, right], self.boolean));
        let Some(any_negative) = any_negative else { return amount.located(position) };
        let failure = SmolStr::new_static("a numeral of a negative count never ends");
        let kind = ExpressionKind::If {
            condition: Box::new(any_negative),
            then: Box::new(Expression::new(ExpressionKind::Fail(failure), self.int)),
            otherwise: Box::new(amount),
        };
        Expression::new(kind, self.int).located(position)
    }

    fn spine<'e>(&self, expression: &'e Expression) -> (&'e Expression, Vec<&'e Expression>) {
        let mut head = expression;
        let mut arguments = vec![];
        while let ExpressionKind::Apply { function, arguments: applied } = &head.kind {
            arguments.splice(0..0, applied.iter());
            head = function;
        }
        (head, arguments)
    }

    fn applied<'e>(&self, expression: &'e Expression) -> Option<(Measured, Vec<&'e Expression>)> {
        let (head, arguments) = self.spine(expression);
        match &head.kind {
            ExpressionKind::Local(id) => match self.known.get(id) {
                Some(Known::Iterator(iterator)) => Some((iterator.clone(), arguments)),
                _ => None,
            },
            ExpressionKind::Function(id) if self.numerals.producers.contains(id) => {
                let (count, rest) = arguments.split_first()?;
                let count = self.invariant(count)?;
                let measured = Measured { amount: count.clone(), counts: vec![count] };
                Some((measured, rest.to_vec()))
            }
            ExpressionKind::Function(id) => {
                let constant = *self.numerals.constants.get(id)?;
                let amount =
                    Expression::new(ExpressionKind::Literal(Literal::Int(constant)), self.int);
                Some((Measured { amount, counts: vec![] }, arguments))
            }
            _ => None,
        }
    }

    fn iterator(&self, expression: &Expression) -> Option<Measured> {
        let (iterator, rest) = self.applied(expression)?;
        rest.is_empty().then_some(iterator)
    }

    fn shift(&self, expression: &Expression) -> Option<Measured> {
        match &expression.kind {
            ExpressionKind::Local(id) => match self.known.get(id) {
                Some(Known::Shift(shift)) => Some(shift.clone()),
                _ => None,
            },
            ExpressionKind::Lambda { parameters, body } => {
                let [parameter] = parameters.as_slice() else { return None };
                if parameter.monotype != self.int || body.monotype != self.int {
                    return None;
                }
                self.shift_of(body, parameter.id)
            }
            _ => {
                let (iterator, rest) = self.applied(expression)?;
                let [step] = rest.as_slice() else { return None };
                let step = self.shift(step)?;
                Some(self.repeated(iterator, step))
            }
        }
    }

    fn shift_of(&self, body: &Expression, parameter: LocalId) -> Option<Measured> {
        let is_parameter =
            |expression: &Expression| expression.kind == ExpressionKind::Local(parameter);
        match &body.kind {
            ExpressionKind::Foreign { foreign: Foreign::Operator(operator), arguments } => {
                match (operator, arguments.as_slice()) {
                    (Operator::IntAdd, [left, right]) if is_parameter(left) => {
                        self.constant_shift(right, parameter)
                    }
                    (Operator::IntAdd, [left, right]) if is_parameter(right) => {
                        self.constant_shift(left, parameter)
                    }
                    (Operator::IntSubtract, [left, right]) if is_parameter(left) => {
                        let shift = self.constant_shift(right, parameter)?;
                        let amount = operation(Operator::IntNegate, vec![shift.amount], self.int);
                        Some(Measured { amount, counts: shift.counts })
                    }
                    _ => None,
                }
            }
            ExpressionKind::Apply { .. } => {
                let (head, arguments) = self.spine(body);
                if let [argument] = arguments.as_slice()
                    && is_parameter(argument)
                    && let Some(shift) = self.shift(head)
                {
                    return Some(shift);
                }
                let (iterator, rest) = self.applied(body)?;
                let [step, seed] = rest.as_slice() else { return None };
                if !is_parameter(seed) {
                    return None;
                }
                let step = self.shift(step)?;
                Some(self.repeated(iterator, step))
            }
            _ => None,
        }
    }

    fn constant_shift(&self, amount: &Expression, parameter: LocalId) -> Option<Measured> {
        if mentions_local(amount, parameter) {
            return None;
        }
        let amount = self.invariant(amount)?;
        Some(Measured { amount, counts: vec![] })
    }

    fn invariant(&self, expression: &Expression) -> Option<Expression> {
        let mut binders = FxHashMap::default();
        collect_binders(expression, &mut binders);
        let pure = binders.is_empty() && !runs_any_effect(expression);
        (pure && expression.monotype == self.int).then(|| expression.clone())
    }

    fn repeated(&self, iterator: Measured, step: Measured) -> Measured {
        let amount = operation(Operator::IntMultiply, vec![iterator.amount, step.amount], self.int);
        let counts = iterator.counts.into_iter().chain(step.counts).collect();
        Measured { amount, counts }
    }

    fn shifted_seed(&self, expression: &Expression) -> Option<Measured> {
        if !matches!(expression.kind, ExpressionKind::Apply { .. }) {
            return None;
        }
        let (iterator, rest) = self.applied(expression)?;
        let [step, seed] = rest.as_slice() else { return None };
        let step = self.shift(step)?;
        let seed = (*seed).clone();
        let repeated = self.repeated(iterator, step);
        let amount = operation(Operator::IntAdd, vec![seed, repeated.amount], self.int);
        Some(Measured { amount, counts: repeated.counts })
    }
}

fn operation(operator: Operator, arguments: Vec<Expression>, monotype: MonotypeId) -> Expression {
    let foreign = Foreign::Operator(operator).interned();
    Expression::new(ExpressionKind::Foreign { foreign, arguments }, monotype)
}
