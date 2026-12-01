use rustc_hash::FxHashMap;
use smol_str::SmolStr;

use crate::foreign::{Foreign, Operator};
use crate::monomorphic::traversal::for_each_child_mut;
use crate::monomorphic::{
    Alternative, Binding, Expression, ExpressionKind, Function, FunctionId, Guard, Guarded,
    GuardedBranch, Literal, Local, LocalId, Pattern, PatternKind,
};
use crate::monotype::{Monotype, MonotypeId, Monotypes};

pub(super) fn fold_trees_unbuilt(
    functions: &mut Vec<Function>,
    monotypes: &mut Monotypes,
    next_local: &mut u32,
) {
    let folds = TreeFold::all(functions, monotypes);
    if folds.is_empty() {
        return;
    }
    let mut workers: FxHashMap<(FunctionId, FunctionId), Option<FunctionId>> = FxHashMap::default();
    for index in 0..functions.len() {
        let mut body = functions[index].body.clone();
        let mut fusing =
            Fusing { functions, monotypes, next_local, folds: &folds, workers: &mut workers };
        if fusing.rewrite(&mut body) {
            functions[index].body = body;
        }
    }
}

struct TreeFold {
    function: FunctionId,
    tree: MonotypeId,
    int: MonotypeId,
    cases: FxHashMap<usize, Algebra>,
}

#[derive(Clone)]
enum Algebra {
    Field(usize),
    Constant(i64),
    Unary(Operator, Box<Algebra>),
    Binary(Operator, Box<Algebra>, Box<Algebra>),
}

impl TreeFold {
    fn all(functions: &[Function], monotypes: &Monotypes) -> Vec<TreeFold> {
        let folds = functions.iter().enumerate();
        let folds = folds.filter_map(|(index, function)| {
            TreeFold::of(FunctionId(index as u32), function, monotypes)
        });
        folds.collect()
    }

    fn of(id: FunctionId, function: &Function, monotypes: &Monotypes) -> Option<TreeFold> {
        let [input] = function.parameters.as_slice() else { return None };
        if !matches!(monotypes.get(function.result), Monotype::Int) {
            return None;
        }
        if !matches!(monotypes.get(input.monotype), Monotype::Data(_) | Monotype::Recursive(_)) {
            return None;
        }
        let ExpressionKind::Case { scrutinees, alternatives } = &function.body.kind else {
            return None;
        };
        let [scrutinee] = scrutinees.as_slice() else { return None };
        if scrutinee.kind != ExpressionKind::Local(input.id) {
            return None;
        }
        let mut cases = FxHashMap::default();
        for alternative in alternatives {
            let [pattern] = alternative.patterns.as_slice() else { return None };
            let PatternKind::Constructor { constructor, arguments, .. } = &pattern.kind else {
                return None;
            };
            let Guarded::Unconditional(body) = &alternative.body else { return None };
            let fields = arguments.iter().map(|argument| match &argument.kind {
                PatternKind::Variable(local) => Some(Some(local.clone())),
                PatternKind::Wildcard => Some(None),
                _ => None,
            });
            let fields: Option<Vec<Option<Local>>> = fields.collect();
            let fields = fields?;
            let reading = Reading { fold: id, tree: input.monotype, fields: &fields, monotypes };
            let algebra = reading.algebra(body)?;
            let mut used = vec![];
            algebra.fields(&mut used);
            let uses = |index: usize| used.iter().filter(|&&field| field == index).count();
            let field_types = arguments.iter().map(|argument| argument.monotype);
            let mut field_types = field_types.enumerate();
            let read_as_built =
                field_types.all(|(index, monotype)| match monotype == input.monotype {
                    true => uses(index) == 1,
                    false => uses(index) <= 1,
                });
            if !read_as_built {
                return None;
            }
            if cases.insert(*constructor, algebra).is_some() {
                return None;
            }
        }
        Some(TreeFold { function: id, tree: input.monotype, int: function.result, cases })
    }
}

impl Algebra {
    fn fields(&self, order: &mut Vec<usize>) {
        match self {
            Algebra::Field(index) => order.push(*index),
            Algebra::Constant(_) => {}
            Algebra::Unary(_, operand) => operand.fields(order),
            Algebra::Binary(_, left, right) => {
                left.fields(order);
                right.fields(order);
            }
        }
    }

    fn instantiate(&self, fields: &[Expression], int: MonotypeId) -> Expression {
        match self {
            Algebra::Field(index) => fields[*index].clone(),
            Algebra::Constant(value) => {
                Expression::new(ExpressionKind::Literal(Literal::Int(*value)), int)
            }
            Algebra::Unary(operator, operand) => {
                let arguments = vec![operand.instantiate(fields, int)];
                operation(*operator, arguments, int)
            }
            Algebra::Binary(operator, left, right) => {
                let arguments = vec![left.instantiate(fields, int), right.instantiate(fields, int)];
                operation(*operator, arguments, int)
            }
        }
    }
}

fn operation(operator: Operator, arguments: Vec<Expression>, monotype: MonotypeId) -> Expression {
    let foreign = Foreign::Operator(operator).interned();
    Expression::new(ExpressionKind::Foreign { foreign, arguments }, monotype)
}

fn total_int_operator(operator: Operator) -> bool {
    matches!(
        operator,
        Operator::IntAdd
            | Operator::IntSubtract
            | Operator::IntMultiply
            | Operator::IntNegate
            | Operator::IntAnd
            | Operator::IntOr
            | Operator::IntXor
            | Operator::IntShiftLeft
            | Operator::IntShiftRight
            | Operator::IntZeroFillShiftRight
            | Operator::IntComplement
    )
}

struct Reading<'a> {
    fold: FunctionId,
    tree: MonotypeId,
    fields: &'a [Option<Local>],
    monotypes: &'a Monotypes,
}

impl Reading<'_> {
    fn algebra(&self, expression: &Expression) -> Option<Algebra> {
        match &expression.kind {
            ExpressionKind::Literal(Literal::Int(value)) => Some(Algebra::Constant(*value)),
            ExpressionKind::Local(id) => {
                let index = self.field(*id)?;
                let int = matches!(self.monotypes.get(expression.monotype), Monotype::Int);
                int.then_some(Algebra::Field(index))
            }
            ExpressionKind::Apply { function, arguments } => {
                if function.kind != ExpressionKind::Function(self.fold) {
                    return None;
                }
                let [argument] = arguments.as_slice() else { return None };
                let ExpressionKind::Local(id) = argument.kind else { return None };
                let index = self.field(id)?;
                (argument.monotype == self.tree).then_some(Algebra::Field(index))
            }
            ExpressionKind::Foreign { foreign: Foreign::Operator(operator), arguments }
                if total_int_operator(*operator) =>
            {
                match arguments.as_slice() {
                    [operand] => Some(Algebra::Unary(*operator, Box::new(self.algebra(operand)?))),
                    [left, right] => Some(Algebra::Binary(
                        *operator,
                        Box::new(self.algebra(left)?),
                        Box::new(self.algebra(right)?),
                    )),
                    _ => None,
                }
            }
            _ => None,
        }
    }

    fn field(&self, id: LocalId) -> Option<usize> {
        self.fields.iter().position(|field| field.as_ref().is_some_and(|local| local.id == id))
    }
}

struct Fusing<'a> {
    functions: &'a mut Vec<Function>,
    monotypes: &'a mut Monotypes,
    next_local: &'a mut u32,
    folds: &'a [TreeFold],
    workers: &'a mut FxHashMap<(FunctionId, FunctionId), Option<FunctionId>>,
}

impl Fusing<'_> {
    fn rewrite(&mut self, expression: &mut Expression) -> bool {
        if let Some(fused) = self.fused(expression) {
            *expression = fused;
            return true;
        }
        let mut changed = false;
        for_each_child_mut(expression, &mut |child| changed |= self.rewrite(child));
        changed
    }

    fn fused(&mut self, expression: &Expression) -> Option<Expression> {
        let ExpressionKind::Apply { function, arguments } = &expression.kind else { return None };
        let ExpressionKind::Function(consumer) = function.kind else { return None };
        let [built] = arguments.as_slice() else { return None };
        let ExpressionKind::Apply { function: producer, arguments } = &built.kind else {
            return None;
        };
        let ExpressionKind::Function(producer) = producer.kind else { return None };
        let fold_index = self.folds.iter().position(|fold| fold.function == consumer)?;
        let worker = match self.workers.get(&(consumer, producer)) {
            Some(worker) => (*worker)?,
            None => {
                let worker = self.worker(fold_index, producer);
                self.workers.insert((consumer, producer), worker);
                worker?
            }
        };
        let worker_type = self.worker_type(worker);
        let call = ExpressionKind::Apply {
            function: Box::new(Expression::new(ExpressionKind::Function(worker), worker_type)),
            arguments: arguments.clone(),
        };
        Some(Expression::new(call, expression.monotype).located(expression.position))
    }

    fn worker_type(&mut self, worker: FunctionId) -> MonotypeId {
        let function = &self.functions[worker.0 as usize];
        let parameters: Vec<MonotypeId> = function.parameters.iter().map(|p| p.monotype).collect();
        let result = function.result;
        parameters
            .into_iter()
            .rev()
            .fold(result, |result, parameter| self.monotypes.function(parameter, result))
    }

    fn worker(&mut self, fold_index: usize, producer: FunctionId) -> Option<FunctionId> {
        let fold = &self.folds[fold_index];
        let source = self.functions[producer.0 as usize].clone();
        if source.result != fold.tree || source.parameters.is_empty() {
            return None;
        }
        let all_int = source.parameters.iter().all(|p| self.is_int(p.monotype));
        if !all_int {
            return None;
        }
        let worker = FunctionId(self.functions.len() as u32);
        let mut building = Building {
            fold,
            producer,
            worker,
            arity: source.parameters.len(),
            monotypes: self.monotypes,
            next_local: self.next_local,
            renaming: FxHashMap::default(),
            scope: Scope::default(),
            worker_type: None,
        };
        let parameters: Vec<Local> =
            source.parameters.iter().map(|parameter| building.fresh(parameter)).collect();
        let body = building.scoped(|building| building.produce(&source.body))?;
        let consumer_name = &self.functions[fold.function.0 as usize].name;
        let name = format!("{consumer_name}{}", capitalised(&source.name));
        let function = Function {
            name: SmolStr::new(name),
            origin: source.origin,
            parameters,
            result: fold.int,
            body,
            position: source.position,
        };
        self.functions.push(function);
        Some(worker)
    }

    fn is_int(&self, monotype: MonotypeId) -> bool {
        matches!(self.monotypes.get(monotype), Monotype::Int)
    }
}

fn capitalised(name: &str) -> String {
    let mut characters = name.chars();
    match characters.next() {
        Some(first) => first.to_uppercase().chain(characters).collect(),
        None => String::new(),
    }
}

#[derive(Default)]
struct Scope {
    bindings: Vec<Binding>,
    calls: Vec<(Vec<Expression>, Expression)>,
}

struct Building<'a> {
    fold: &'a TreeFold,
    producer: FunctionId,
    worker: FunctionId,
    arity: usize,
    monotypes: &'a mut Monotypes,
    next_local: &'a mut u32,
    renaming: FxHashMap<LocalId, Local>,
    scope: Scope,
    worker_type: Option<MonotypeId>,
}

impl Building<'_> {
    fn fresh(&mut self, local: &Local) -> Local {
        let fresh = Local::fresh(self.next_local, local.name.clone(), local.monotype);
        self.renaming.insert(local.id, fresh.clone());
        fresh
    }

    fn scoped(
        &mut self,
        build: impl FnOnce(&mut Building) -> Option<Expression>,
    ) -> Option<Expression> {
        let outer_bindings = std::mem::take(&mut self.scope.bindings);
        let outer_calls = self.scope.calls.len();
        let built = build(self);
        let bindings = std::mem::replace(&mut self.scope.bindings, outer_bindings);
        self.scope.calls.truncate(outer_calls);
        let built = built?;
        let wrapped = bindings.into_iter().rev().fold(built, |body, binding| {
            let monotype = body.monotype;
            let kind = ExpressionKind::Let { bindings: vec![binding], body: Box::new(body) };
            Expression::new(kind, monotype)
        });
        Some(wrapped)
    }

    fn produce(&mut self, expression: &Expression) -> Option<Expression> {
        if expression.monotype != self.fold.tree {
            return None;
        }
        match &expression.kind {
            ExpressionKind::Case { scrutinees, alternatives } => {
                let scrutinees: Option<Vec<Expression>> =
                    scrutinees.iter().map(|scrutinee| self.scalar(scrutinee)).collect();
                let scrutinees = scrutinees?;
                let alternatives: Option<Vec<Alternative>> =
                    alternatives.iter().map(|alternative| self.alternative(alternative)).collect();
                let kind = ExpressionKind::Case { scrutinees, alternatives: alternatives? };
                Some(Expression::new(kind, self.fold.int).located(expression.position))
            }
            ExpressionKind::If { condition, then, otherwise } => {
                let condition = self.scalar(condition)?;
                let then = self.scoped(|building| building.produce(then))?;
                let otherwise = self.scoped(|building| building.produce(otherwise))?;
                let kind = ExpressionKind::If {
                    condition: Box::new(condition),
                    then: Box::new(then),
                    otherwise: Box::new(otherwise),
                };
                Some(Expression::new(kind, self.fold.int).located(expression.position))
            }
            ExpressionKind::Let { bindings, body } => {
                let mut translated = vec![];
                for binding in bindings {
                    let value = self.scalar(&binding.value)?;
                    let local = self.fresh(&binding.local);
                    translated.push(Binding { local, value });
                }
                let body = self.scoped(|building| building.produce(body))?;
                let wrapped = translated.into_iter().rev().fold(body, |body, binding| {
                    let monotype = body.monotype;
                    let kind =
                        ExpressionKind::Let { bindings: vec![binding], body: Box::new(body) };
                    Expression::new(kind, monotype)
                });
                Some(wrapped)
            }
            ExpressionKind::Construct { constructor, arguments, .. } => {
                let algebra = self.fold.cases.get(constructor)?.clone();
                let mut fields = vec![];
                for argument in arguments {
                    let field = match argument.monotype == self.fold.tree {
                        true => self.produce(argument)?,
                        false if self.is_int(argument.monotype) => self.scalar(argument)?,
                        false => return None,
                    };
                    fields.push(field);
                }
                Some(algebra.instantiate(&fields, self.fold.int))
            }
            ExpressionKind::Apply { function, arguments } => {
                if function.kind != ExpressionKind::Function(self.producer)
                    || arguments.len() != self.arity
                {
                    return None;
                }
                let arguments: Option<Vec<Expression>> =
                    arguments.iter().map(|argument| self.scalar(argument)).collect();
                let arguments = arguments?;
                if let Some((_, known)) =
                    self.scope.calls.iter().find(|(seen, _)| *seen == arguments)
                {
                    return Some(known.clone());
                }
                let worker_type = self.worker_type(&arguments);
                let call = ExpressionKind::Apply {
                    function: Box::new(Expression::new(
                        ExpressionKind::Function(self.worker),
                        worker_type,
                    )),
                    arguments: arguments.clone(),
                };
                let call = Expression::new(call, self.fold.int).located(expression.position);
                let name = SmolStr::new_static("folded");
                let local = Local::fresh(self.next_local, name, self.fold.int);
                let reference = local.expression();
                self.scope.bindings.push(Binding { local, value: call });
                self.scope.calls.push((arguments, reference.clone()));
                Some(reference)
            }
            _ => None,
        }
    }

    fn worker_type(&mut self, arguments: &[Expression]) -> MonotypeId {
        if let Some(known) = self.worker_type {
            return known;
        }
        let int = self.fold.int;
        let parameters: Vec<MonotypeId> =
            arguments.iter().map(|argument| argument.monotype).collect();
        let worker_type = parameters
            .into_iter()
            .rev()
            .fold(int, |result, parameter| self.monotypes.function(parameter, result));
        self.worker_type = Some(worker_type);
        worker_type
    }

    fn alternative(&mut self, alternative: &Alternative) -> Option<Alternative> {
        let patterns: Option<Vec<Pattern>> =
            alternative.patterns.iter().map(|pattern| self.pattern(pattern)).collect();
        let patterns = patterns?;
        let body = match &alternative.body {
            Guarded::Unconditional(body) => {
                Guarded::Unconditional(self.scoped(|building| building.produce(body))?)
            }
            Guarded::Guards(branches) => {
                let mut translated = vec![];
                for branch in branches {
                    let guards: Option<Vec<Guard>> = branch
                        .guards
                        .iter()
                        .map(|guard| match guard {
                            Guard::Boolean(condition) => {
                                Some(Guard::Boolean(self.scalar(condition)?))
                            }
                            Guard::Pattern { .. } => None,
                        })
                        .collect();
                    let body = self.scoped(|building| building.produce(&branch.body))?;
                    translated.push(GuardedBranch { guards: guards?, body });
                }
                Guarded::Guards(translated)
            }
        };
        Some(Alternative { patterns, body, position: alternative.position })
    }

    fn pattern(&mut self, pattern: &Pattern) -> Option<Pattern> {
        let kind = match &pattern.kind {
            PatternKind::Wildcard => PatternKind::Wildcard,
            PatternKind::Literal(literal) => PatternKind::Literal(literal.clone()),
            PatternKind::Variable(local) if self.is_scalar(local.monotype) => {
                PatternKind::Variable(self.fresh(local))
            }
            _ => return None,
        };
        Some(Pattern { kind, monotype: pattern.monotype })
    }

    fn scalar(&mut self, expression: &Expression) -> Option<Expression> {
        if !self.is_scalar(expression.monotype) {
            return None;
        }
        let kind = match &expression.kind {
            ExpressionKind::Literal(literal @ (Literal::Int(_) | Literal::Boolean(_))) => {
                ExpressionKind::Literal(literal.clone())
            }
            ExpressionKind::Local(id) => ExpressionKind::Local(self.renaming.get(id)?.id),
            ExpressionKind::Foreign {
                foreign: foreign @ Foreign::Operator(operator),
                arguments,
            } if total_int_operator(*operator)
                || matches!(
                    operator,
                    Operator::Compare(_)
                        | Operator::BooleanAnd
                        | Operator::BooleanOr
                        | Operator::BooleanNot
                ) =>
            {
                let arguments: Option<Vec<Expression>> =
                    arguments.iter().map(|argument| self.scalar(argument)).collect();
                ExpressionKind::Foreign { foreign, arguments: arguments? }
            }
            _ => return None,
        };
        Some(Expression::new(kind, expression.monotype).located(expression.position))
    }

    fn is_int(&self, monotype: MonotypeId) -> bool {
        matches!(self.monotypes.get(monotype), Monotype::Int)
    }

    fn is_scalar(&self, monotype: MonotypeId) -> bool {
        matches!(self.monotypes.get(monotype), Monotype::Int | Monotype::Boolean)
    }
}
