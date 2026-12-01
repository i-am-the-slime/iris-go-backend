use std::rc::Rc;

use rustc_hash::FxHashMap;
use smol_str::SmolStr;

use crate::foreign::{
    ARRAY_FILTER, ARRAY_FOLD, ARRAY_MAP, ARRAY_REVERSE, ARRAY_SIEVE, ARRAY_SIEVE_INDIVISIBLE,
    ARRAY_SIEVE_INDIVISIBLE_RANGE, Comparison, Foreign, INT_MODULO, Operator,
};
use crate::monomorphic::traversal::{
    collect_binders, for_each_child_mut, free_locals, mentions_local, rename_local,
};
use crate::monomorphic::{
    Alternative, Binding, Expression, ExpressionKind, Function, FunctionId, Guarded, Literal,
    Local, LocalId, PatternKind,
};
use crate::monotype::{Monotype, MonotypeId, Monotypes};
use crate::purity::runs_any_effect;

pub(super) fn fold_list_pipelines_over_arrays(
    functions: &mut [Function],
    monotypes: &mut Monotypes,
    next_local: &mut u32,
) {
    for index in 0..functions.len() {
        let mut body = functions[index].body.clone();
        let mut fusing = Fusing {
            functions,
            monotypes: &mut *monotypes,
            next_local: &mut *next_local,
            lambdas: FxHashMap::default(),
            changed: false,
        };
        fusing.rewrite(&mut body);
        if fusing.changed {
            functions[index].body = body;
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Own {
    Function(FunctionId),
    Local(LocalId),
}

enum Held<'b> {
    Borrowed(&'b [Local], &'b Expression),
    Shared(Rc<(Vec<Local>, Expression)>),
}

struct Loop<'b> {
    held: Held<'b>,
    own: Own,
}

impl Loop<'_> {
    fn parameters(&self) -> &[Local] {
        match &self.held {
            Held::Borrowed(parameters, _) => parameters,
            Held::Shared(lambda) => &lambda.0,
        }
    }

    fn body(&self) -> &Expression {
        match &self.held {
            Held::Borrowed(_, body) => body,
            Held::Shared(lambda) => &lambda.1,
        }
    }
}

fn loop_call<'b>(
    functions: &'b [Function],
    lambdas: &FxHashMap<LocalId, Rc<(Vec<Local>, Expression)>>,
    expression: &'b Expression,
) -> Option<(Loop<'b>, &'b [Expression])> {
    match &expression.kind {
        ExpressionKind::Apply { function, arguments } => {
            let view = match function.kind {
                ExpressionKind::Function(id) => {
                    let function = functions.get(id.0 as usize)?;
                    let held = Held::Borrowed(&function.parameters, &function.body);
                    Loop { held, own: Own::Function(id) }
                }
                ExpressionKind::Local(id) => {
                    let held = Held::Shared(lambdas.get(&id)?.clone());
                    Loop { held, own: Own::Local(id) }
                }
                _ => return None,
            };
            (view.parameters().len() == arguments.len()).then_some((view, arguments.as_slice()))
        }
        ExpressionKind::Let { bindings, body } => {
            let [binding] = bindings.as_slice() else { return None };
            let ExpressionKind::Lambda { parameters, body: lambda } = &binding.value.kind else {
                return None;
            };
            let ExpressionKind::Apply { function, arguments } = &body.kind else { return None };
            if function.kind != ExpressionKind::Local(binding.local.id)
                || parameters.len() != arguments.len()
                || arguments.iter().any(|argument| mentions_local(argument, binding.local.id))
            {
                return None;
            }
            let held = Held::Borrowed(parameters, lambda);
            Some((Loop { held, own: Own::Local(binding.local.id) }, arguments.as_slice()))
        }
        _ => None,
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
struct ListShape {
    list: MonotypeId,
    nil: usize,
    cons: usize,
}

struct Pipeline {
    from: Expression,
    to: Expression,
    ascending: bool,
    shape: ListShape,
    stages: Vec<Stage>,
    bindings: Vec<Binding>,
}

enum Stage {
    Filter { element: Local, predicate: Expression },
    Map { element: Local, value: Expression },
    Sieve { kept: Local, element: Local, predicate: Expression },
    SieveIndivisible,
    Reverse,
}

impl Stage {
    fn commutes_with_reversal(&self) -> bool {
        matches!(self, Stage::Filter { .. } | Stage::Map { .. })
    }
}

impl Pipeline {
    fn reverse(&mut self) {
        if self.stages.iter().all(Stage::commutes_with_reversal) {
            std::mem::swap(&mut self.from, &mut self.to);
            self.ascending = !self.ascending;
        } else {
            self.stages.push(Stage::Reverse);
        }
    }
}

struct Transforming {
    element: Local,
    keep: Option<Expression>,
    value: Expression,
    reverses: bool,
    shape: ListShape,
    output: ListShape,
}

struct Fusing<'a> {
    functions: &'a [Function],
    monotypes: &'a mut Monotypes,
    next_local: &'a mut u32,
    lambdas: FxHashMap<LocalId, Rc<(Vec<Local>, Expression)>>,
    changed: bool,
}

impl Fusing<'_> {
    fn rewrite(&mut self, expression: &mut Expression) {
        if let Some(fused) = self.fused_fold(expression) {
            *expression = fused;
            self.changed = true;
            return;
        }
        if let ExpressionKind::Let { bindings, .. } = &expression.kind {
            self.remember_lambdas(bindings);
        }
        for_each_child_mut(expression, &mut |child| self.rewrite(child));
    }

    fn remember_lambdas(&mut self, bindings: &[Binding]) {
        for binding in bindings {
            if let ExpressionKind::Lambda { parameters, body } = &binding.value.kind {
                let lambda = Rc::new((parameters.clone(), (**body).clone()));
                self.lambdas.insert(binding.local.id, lambda);
            }
        }
    }

    fn fused_fold(&mut self, expression: &Expression) -> Option<Expression> {
        let (view, arguments) = loop_call(self.functions, &self.lambdas, expression)?;
        let fold = self.left_fold(&view)?;
        let parameters = view.parameters().to_vec();
        let arguments = arguments.to_vec();
        let mut pipeline = self.pipeline(&arguments[fold.list])?;
        if fold.shape != pipeline.shape {
            return None;
        }
        let mut step = fold.step.clone();
        let accumulator = self.fresh("accumulator", parameters[fold.accumulator].monotype);
        let element = self.fresh("element", fold.element.monotype);
        rename_local(&mut step, parameters[fold.accumulator].id, accumulator.id);
        rename_local(&mut step, fold.element.id, element.id);
        let seed = self.bound(&mut pipeline.bindings, "seed", arguments[fold.accumulator].clone());
        for (index, parameter) in parameters.iter().enumerate() {
            if index == fold.list || index == fold.accumulator {
                continue;
            }
            let invariant =
                self.bound(&mut pipeline.bindings, "invariant", arguments[index].clone());
            let ExpressionKind::Local(id) = invariant.kind else { continue };
            rename_local(&mut step, parameter.id, id);
        }
        let array = self.materialised(&mut pipeline)?;
        let lambda = self.lambda(vec![accumulator, element], step);
        let result = expression.monotype;
        let folded = foreign(ARRAY_FOLD, vec![lambda, seed.clone(), array], result);
        let nonempty = self.nonempty(&pipeline);
        let chosen = ExpressionKind::If {
            condition: Box::new(nonempty),
            then: Box::new(folded),
            otherwise: Box::new(seed),
        };
        let chosen = Expression::new(chosen, result).located(expression.position);
        let wrapped = pipeline.bindings.into_iter().rev().fold(chosen, |body, binding| {
            let kind = ExpressionKind::Let { bindings: vec![binding], body: Box::new(body) };
            Expression::new(kind, result)
        });
        Some(wrapped)
    }

    fn pipeline(&mut self, expression: &Expression) -> Option<Pipeline> {
        if let ExpressionKind::Let { bindings, body } = &expression.kind
            && loop_call(self.functions, &self.lambdas, expression).is_none()
        {
            return self.pipeline_under(bindings, body);
        }
        let (view, arguments) = loop_call(self.functions, &self.lambdas, expression)?;
        if let Some(pipeline) = self.range(&view, arguments) {
            return Some(pipeline);
        }
        match arguments {
            [input, empty] => {
                let transforming = self.transforming(&view)?;
                let mut pipeline = self.pipeline(input)?;
                if transforming.shape != pipeline.shape
                    || !is_empty_list(empty, transforming.output)
                {
                    return None;
                }
                self.push_transforming(&mut pipeline, transforming);
                Some(pipeline)
            }
            [input] => {
                let (shape, stage) = self.sieve(&view)?;
                let mut pipeline = self.pipeline(input)?;
                if shape != pipeline.shape {
                    return None;
                }
                pipeline.stages.push(stage);
                Some(pipeline)
            }
            _ => None,
        }
    }

    fn pipeline_under(&mut self, bindings: &[Binding], body: &Expression) -> Option<Pipeline> {
        self.remember_lambdas(bindings);
        let mut kept = bindings.to_vec();
        let mut pipeline = self.pipeline(body)?;
        kept.append(&mut pipeline.bindings);
        pipeline.bindings = kept;
        Some(pipeline)
    }

    fn push_transforming(&mut self, pipeline: &mut Pipeline, transforming: Transforming) {
        let Transforming { element, keep, value, reverses, output, .. } = transforming;
        let fresh = self.fresh("element", element.monotype);
        if let Some(mut predicate) = keep {
            rename_local(&mut predicate, element.id, fresh.id);
            pipeline.stages.push(Stage::Filter { element: fresh.clone(), predicate });
        }
        if value.kind != ExpressionKind::Local(element.id) {
            let mut value = value;
            let mapped = self.fresh("element", element.monotype);
            rename_local(&mut value, element.id, mapped.id);
            pipeline.stages.push(Stage::Map { element: mapped, value });
        }
        pipeline.shape = output;
        if reverses {
            pipeline.reverse();
        }
    }

    fn range(&mut self, view: &Loop, arguments: &[Expression]) -> Option<Pipeline> {
        let [counter, accumulator] = view.parameters() else { return None };
        let [start, empty] = arguments else { return None };
        if !self.is_int(counter.monotype) {
            return None;
        }
        let ExpressionKind::If { condition, then, otherwise } = &view.body().kind else {
            return None;
        };
        if then.kind != ExpressionKind::Local(accumulator.id) {
            return None;
        }
        let call = self_call(otherwise, view.own, 2)?;
        let ExpressionKind::Construct { constructor: cons, arguments: cell, .. } = &call[1].kind
        else {
            return None;
        };
        let [head, tail] = cell.as_slice() else { return None };
        if head.kind != ExpressionKind::Local(counter.id)
            || tail.kind != ExpressionKind::Local(accumulator.id)
            || call[1].monotype != accumulator.monotype
        {
            return None;
        }
        let ExpressionKind::Construct { constructor: nil, arguments: nothing, .. } = &empty.kind
        else {
            return None;
        };
        if !nothing.is_empty() || empty.monotype != accumulator.monotype {
            return None;
        }
        let shape = ListShape { list: accumulator.monotype, nil: *nil, cons: *cons };
        let counting_down = counter_step(&call[0], counter.id)?;
        let (stop, bound) = comparison_with(condition, counter.id)?;
        if mentions_local(&bound, counter.id) || mentions_local(&bound, accumulator.id) {
            return None;
        }
        let int = counter.monotype;
        let mut bindings = vec![];
        let bound = self.bound(&mut bindings, "bound", bound);
        let start = self.bound(&mut bindings, "start", start.clone());
        let one = Expression::new(ExpressionKind::Literal(Literal::Int(1)), int);
        let from = match (counting_down, stop) {
            (true, Comparison::LessThan) | (false, Comparison::GreaterThan) => bound,
            (true, Comparison::LessThanOrEqual) => {
                operation(Operator::IntAdd, vec![bound, one], int)
            }
            (false, Comparison::GreaterThanOrEqual) => {
                operation(Operator::IntSubtract, vec![bound, one], int)
            }
            _ => return None,
        };
        let from = self.bound(&mut bindings, "first", from);
        Some(Pipeline {
            from,
            to: start,
            ascending: counting_down,
            shape,
            stages: vec![],
            bindings,
        })
    }

    fn transforming(&self, view: &Loop) -> Option<Transforming> {
        let [list, accumulator] = view.parameters() else { return None };
        let (shape, nil_body, element, rest, cons_body) = list_case(view.body(), list)?;
        let reverses = match &nil_body.kind {
            ExpressionKind::Local(id) if *id == accumulator.id => true,
            _ => {
                self.reversal_of(nil_body, accumulator.id)?;
                false
            }
        };
        let skipping = |expression: &Expression| {
            let call = self_call(expression, view.own, 2)?;
            (call[0].kind == ExpressionKind::Local(rest.id)
                && call[1].kind == ExpressionKind::Local(accumulator.id))
            .then_some(())
        };
        let keeping = |expression: &Expression| {
            let call = self_call(expression, view.own, 2)?;
            if call[0].kind != ExpressionKind::Local(rest.id) {
                return None;
            }
            let ExpressionKind::Construct { constructor, arguments: cell, .. } = &call[1].kind
            else {
                return None;
            };
            let [value, tail] = cell.as_slice() else { return None };
            (tail.kind == ExpressionKind::Local(accumulator.id)).then_some((
                *constructor,
                value.clone(),
                call[1].monotype,
            ))
        };
        let (keep, (cons, value, output)) = match &cons_body.kind {
            ExpressionKind::If { condition, then, otherwise } => {
                if skipping(otherwise).is_some() {
                    (Some((**condition).clone()), keeping(then)?)
                } else {
                    skipping(then)?;
                    let negated = operation(
                        Operator::BooleanNot,
                        vec![(**condition).clone()],
                        condition.monotype,
                    );
                    (Some(negated), keeping(otherwise)?)
                }
            }
            _ => (None, keeping(cons_body)?),
        };
        if output != accumulator.monotype || output != shape.list {
            return None;
        }
        let output = ListShape { list: output, nil: shape.nil, cons };
        if !reverses && output != shape {
            return None;
        }
        let forbidden = [list.id, accumulator.id, rest.id];
        let pieces = keep.iter().chain([&value]);
        for piece in pieces {
            if !is_element_wise(piece, &forbidden) {
                return None;
            }
        }
        Some(Transforming { element, keep, value, reverses, shape, output })
    }

    fn reversal_of(&self, expression: &Expression, accumulator: LocalId) -> Option<()> {
        let (view, arguments) = loop_call(self.functions, &self.lambdas, expression)?;
        let [list, reversed] = view.parameters() else { return None };
        let [input, empty] = arguments else { return None };
        if input.kind != ExpressionKind::Local(accumulator) {
            return None;
        }
        let (shape, nil_body, element, rest, cons_body) = list_case(view.body(), list)?;
        if !is_empty_list(empty, shape) || nil_body.kind != ExpressionKind::Local(reversed.id) {
            return None;
        }
        let call = self_call(cons_body, view.own, 2)?;
        let ExpressionKind::Construct { constructor, arguments: cell, .. } = &call[1].kind else {
            return None;
        };
        let reconsed = matches!(cell.as_slice(), [head, tail]
            if head.kind == ExpressionKind::Local(element.id)
                && tail.kind == ExpressionKind::Local(reversed.id));
        (call[0].kind == ExpressionKind::Local(rest.id) && *constructor == shape.cons && reconsed)
            .then_some(())
    }

    fn sieve(&mut self, view: &Loop) -> Option<(ListShape, Stage)> {
        let [list] = view.parameters() else { return None };
        let (shape, nil_body, kept, rest, cons_body) = list_case(view.body(), list)?;
        if !is_empty_list(nil_body, shape) {
            return None;
        }
        let ExpressionKind::Construct { constructor, arguments: cell, .. } = &cons_body.kind else {
            return None;
        };
        let [head, tail] = cell.as_slice() else { return None };
        if *constructor != shape.cons || head.kind != ExpressionKind::Local(kept.id) {
            return None;
        }
        let call = self_call(tail, view.own, 1)?;
        let (filter_view, arguments) = loop_call(self.functions, &self.lambdas, &call[0])?;
        let [input, empty] = arguments else { return None };
        if input.kind != ExpressionKind::Local(rest.id) || !is_empty_list(empty, shape) {
            return None;
        }
        let transforming = self.transforming(&filter_view)?;
        let element = transforming.element.clone();
        if transforming.reverses
            || transforming.shape != shape
            || transforming.value.kind != ExpressionKind::Local(element.id)
        {
            return None;
        }
        let predicate = transforming.keep?;
        let scoped = free_locals(&predicate)
            .into_iter()
            .all(|local| local == kept.id || local == element.id);
        if !scoped {
            return None;
        }
        if is_indivisible(&predicate, element.id, kept.id) && self.is_int(element.monotype) {
            return Some((shape, Stage::SieveIndivisible));
        }
        let mut predicate = predicate;
        let fresh_kept = self.fresh("kept", kept.monotype);
        let fresh_element = self.fresh("element", element.monotype);
        rename_local(&mut predicate, kept.id, fresh_kept.id);
        rename_local(&mut predicate, element.id, fresh_element.id);
        Some((shape, Stage::Sieve { kept: fresh_kept, element: fresh_element, predicate }))
    }

    fn left_fold(&self, view: &Loop) -> Option<LeftFold> {
        let ExpressionKind::Case { scrutinees, .. } = &view.body().kind else { return None };
        let [scrutinee] = scrutinees.as_slice() else { return None };
        let ExpressionKind::Local(scrutinee) = scrutinee.kind else { return None };
        let list = view.parameters().iter().position(|parameter| parameter.id == scrutinee)?;
        let (shape, nil_body, element, rest, cons_body) =
            list_case(view.body(), &view.parameters()[list])?;
        let ExpressionKind::Local(accumulated) = nil_body.kind else { return None };
        let accumulator =
            view.parameters().iter().position(|parameter| parameter.id == accumulated)?;
        if accumulator == list {
            return None;
        }
        let call = self_call(cons_body, view.own, view.parameters().len())?;
        for (index, (argument, parameter)) in call.iter().zip(view.parameters()).enumerate() {
            let expected = match index {
                _ if index == list => rest.id,
                _ if index == accumulator => continue,
                _ => parameter.id,
            };
            if argument.kind != ExpressionKind::Local(expected) {
                return None;
            }
        }
        let step = call[accumulator].clone();
        let forbidden = [view.parameters()[list].id, rest.id];
        if !is_element_wise(&step, &forbidden) {
            return None;
        }
        Some(LeftFold { list, accumulator, element, step, shape })
    }

    fn materialised(&mut self, pipeline: &mut Pipeline) -> Option<Expression> {
        let int = self.monotypes.intern(Monotype::Int);
        let ints = self.monotypes.intern(Monotype::Array(int));
        let stages = std::mem::take(&mut pipeline.stages);
        let mut stages = stages.into_iter().peekable();
        let mut element = int;
        let mut array = match stages.peek() {
            Some(Stage::SieveIndivisible) if pipeline.ascending => {
                stages.next();
                let bounds = vec![pipeline.from.clone(), pipeline.to.clone()];
                foreign(ARRAY_SIEVE_INDIVISIBLE_RANGE, bounds, ints)
            }
            _ => {
                let bounds = vec![pipeline.from.clone(), pipeline.to.clone()];
                foreign(Foreign::Range, bounds, ints)
            }
        };
        let boolean = self.monotypes.intern(Monotype::Boolean);
        for stage in stages {
            let current = self.monotypes.intern(Monotype::Array(element));
            array = match stage {
                Stage::Filter { element: parameter, predicate } => {
                    let lambda = self.lambda(vec![parameter], predicate);
                    foreign(ARRAY_FILTER, vec![lambda, array], current)
                }
                Stage::Map { element: parameter, value } => {
                    element = value.monotype;
                    let mapped = self.monotypes.intern(Monotype::Array(element));
                    let lambda = self.lambda(vec![parameter], value);
                    foreign(ARRAY_MAP, vec![lambda, array], mapped)
                }
                Stage::Sieve { kept, element: parameter, predicate } => {
                    if predicate.monotype != boolean {
                        return None;
                    }
                    let lambda = self.lambda(vec![kept, parameter], predicate);
                    foreign(ARRAY_SIEVE, vec![lambda, array], current)
                }
                Stage::SieveIndivisible => foreign(ARRAY_SIEVE_INDIVISIBLE, vec![array], current),
                Stage::Reverse => foreign(ARRAY_REVERSE, vec![array], current),
            };
        }
        Some(array)
    }

    fn nonempty(&mut self, pipeline: &Pipeline) -> Expression {
        let boolean = self.monotypes.intern(Monotype::Boolean);
        let comparison = match pipeline.ascending {
            true => Comparison::GreaterThanOrEqual,
            false => Comparison::LessThanOrEqual,
        };
        let arguments = vec![pipeline.to.clone(), pipeline.from.clone()];
        operation(Operator::Compare(comparison), arguments, boolean)
    }

    fn lambda(&mut self, parameters: Vec<Local>, body: Expression) -> Expression {
        let monotype = parameters.iter().rev().fold(body.monotype, |result, parameter| {
            self.monotypes.function(parameter.monotype, result)
        });
        let kind = ExpressionKind::Lambda { parameters, body: Box::new(body) };
        Expression::new(kind, monotype)
    }

    fn bound(
        &mut self,
        bindings: &mut Vec<Binding>,
        name: &'static str,
        value: Expression,
    ) -> Expression {
        if matches!(value.kind, ExpressionKind::Literal(_) | ExpressionKind::Local(_)) {
            return value;
        }
        let local = self.fresh(name, value.monotype);
        let reference = local.expression();
        bindings.push(Binding { local, value });
        reference
    }

    fn fresh(&mut self, name: &'static str, monotype: MonotypeId) -> Local {
        Local::fresh(self.next_local, SmolStr::new_static(name), monotype)
    }

    fn is_int(&self, monotype: MonotypeId) -> bool {
        matches!(self.monotypes.get(monotype), Monotype::Int)
    }
}

struct LeftFold {
    list: usize,
    accumulator: usize,
    element: Local,
    step: Expression,
    shape: ListShape,
}

fn list_case<'b>(
    body: &'b Expression,
    list: &Local,
) -> Option<(ListShape, &'b Expression, Local, Local, &'b Expression)> {
    let ExpressionKind::Case { scrutinees, alternatives } = &body.kind else { return None };
    let [scrutinee] = scrutinees.as_slice() else { return None };
    if scrutinee.kind != ExpressionKind::Local(list.id) {
        return None;
    }
    let [first, second] = alternatives.as_slice() else { return None };
    let (nil, nil_body) = alternative_of(first, 0).or_else(|| alternative_of(second, 0))?;
    let (cons, cons_body) = alternative_of(first, 2).or_else(|| alternative_of(second, 2))?;
    if nil.0 == cons.0 {
        return None;
    }
    let [element, rest] = cons.1.as_slice() else { return None };
    let (PatternKind::Variable(element), PatternKind::Variable(rest)) = (&element.kind, &rest.kind)
    else {
        return None;
    };
    if rest.monotype != list.monotype {
        return None;
    }
    let shape = ListShape { list: list.monotype, nil: nil.0, cons: cons.0 };
    Some((shape, nil_body, element.clone(), rest.clone(), cons_body))
}

type Matched<'b> = ((usize, &'b Vec<crate::monomorphic::Pattern>), &'b Expression);

fn alternative_of(alternative: &Alternative, fields: usize) -> Option<Matched<'_>> {
    let [pattern] = alternative.patterns.as_slice() else { return None };
    let PatternKind::Constructor { constructor, arguments, .. } = &pattern.kind else {
        return None;
    };
    let Guarded::Unconditional(body) = &alternative.body else { return None };
    (arguments.len() == fields).then_some(((*constructor, arguments), body))
}

fn self_call(expression: &Expression, own: Own, arity: usize) -> Option<&[Expression]> {
    let ExpressionKind::Apply { function, arguments } = &expression.kind else { return None };
    let calls_self = match (own, &function.kind) {
        (Own::Function(id), ExpressionKind::Function(called)) => id == *called,
        (Own::Local(id), ExpressionKind::Local(called)) => id == *called,
        _ => false,
    };
    (calls_self && arguments.len() == arity).then_some(arguments.as_slice())
}

fn is_empty_list(expression: &Expression, shape: ListShape) -> bool {
    matches!(&expression.kind, ExpressionKind::Construct { constructor, arguments, .. }
        if *constructor == shape.nil && arguments.is_empty())
        && expression.monotype == shape.list
}

fn is_element_wise(piece: &Expression, forbidden: &[LocalId]) -> bool {
    let mut binders = FxHashMap::default();
    collect_binders(piece, &mut binders);
    binders.is_empty()
        && !runs_any_effect(piece)
        && free_locals(piece).iter().all(|local| !forbidden.contains(local))
}

fn counter_step(next: &Expression, counter: LocalId) -> Option<bool> {
    let ExpressionKind::Foreign { foreign: Foreign::Operator(operator), arguments } = &next.kind
    else {
        return None;
    };
    let is_counter = |expression: &Expression| expression.kind == ExpressionKind::Local(counter);
    let is_one =
        |expression: &Expression| expression.kind == ExpressionKind::Literal(Literal::Int(1));
    match (operator, arguments.as_slice()) {
        (Operator::IntSubtract, [left, right]) if is_counter(left) && is_one(right) => Some(true),
        (Operator::IntAdd, [left, right])
            if (is_counter(left) && is_one(right)) || (is_one(left) && is_counter(right)) =>
        {
            Some(false)
        }
        _ => None,
    }
}

fn comparison_with(condition: &Expression, counter: LocalId) -> Option<(Comparison, Expression)> {
    let ExpressionKind::Foreign {
        foreign: Foreign::Operator(Operator::Compare(comparison)),
        arguments,
    } = &condition.kind
    else {
        return None;
    };
    let [left, right] = arguments.as_slice() else { return None };
    let is_counter = |expression: &Expression| expression.kind == ExpressionKind::Local(counter);
    if is_counter(left) {
        return Some((*comparison, right.clone()));
    }
    if !is_counter(right) {
        return None;
    }
    let flipped = match comparison {
        Comparison::LessThan => Comparison::GreaterThan,
        Comparison::GreaterThan => Comparison::LessThan,
        Comparison::LessThanOrEqual => Comparison::GreaterThanOrEqual,
        Comparison::GreaterThanOrEqual => Comparison::LessThanOrEqual,
        _ => return None,
    };
    Some((flipped, left.clone()))
}

fn is_indivisible(predicate: &Expression, element: LocalId, kept: LocalId) -> bool {
    let ExpressionKind::Foreign { foreign: Foreign::Operator(operator), arguments } =
        &predicate.kind
    else {
        return false;
    };
    match (operator, arguments.as_slice()) {
        (Operator::BooleanNot, [inner]) => is_divisible(inner, element, kept, Comparison::Equal),
        (Operator::Compare(_), _) => is_divisible(predicate, element, kept, Comparison::NotEqual),
        _ => false,
    }
}

fn is_divisible(test: &Expression, element: LocalId, kept: LocalId, expected: Comparison) -> bool {
    let ExpressionKind::Foreign {
        foreign: Foreign::Operator(Operator::Compare(comparison)),
        arguments,
    } = &test.kind
    else {
        return false;
    };
    if *comparison != expected {
        return false;
    }
    let is_zero =
        |expression: &Expression| expression.kind == ExpressionKind::Literal(Literal::Int(0));
    let is_remainder = |expression: &Expression| match &expression.kind {
        ExpressionKind::Foreign { foreign, arguments } if foreign.calls(INT_MODULO) => {
            matches!(arguments.as_slice(), [dividend, divisor]
                if dividend.kind == ExpressionKind::Local(element)
                    && divisor.kind == ExpressionKind::Local(kept))
        }
        _ => false,
    };
    match arguments.as_slice() {
        [left, right] => {
            (is_remainder(left) && is_zero(right)) || (is_zero(left) && is_remainder(right))
        }
        _ => false,
    }
}

fn foreign(foreign: Foreign, arguments: Vec<Expression>, monotype: MonotypeId) -> Expression {
    let foreign = foreign.interned();
    Expression::new(ExpressionKind::Foreign { foreign, arguments }, monotype)
}

fn operation(operator: Operator, arguments: Vec<Expression>, monotype: MonotypeId) -> Expression {
    foreign(Foreign::Operator(operator), arguments, monotype)
}
