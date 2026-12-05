use super::Simplifier;
use crate::foreign::{ARRAY_REPLICATE, Boundary, Foreign, Iteration};
use crate::monomorphic::{
    Alternative, Binding, Expression, ExpressionKind, Guarded, GuardedBranch, Literal, Local,
    Results,
};
use crate::monotype::{Monotype, MonotypeId};
use crate::purity::{is_trivial, is_within_size};

const COPIED_CALLBACK_SIZE: usize = 160;

#[derive(Clone, Copy, PartialEq, Eq)]
enum Leaf {
    Empty,
    Fused,
    Plain,
    Other,
}

#[derive(Default)]
struct Leaves {
    empty: usize,
    fused: usize,
    plain: usize,
    other: usize,
}

impl Leaves {
    fn consumed(&self) -> usize {
        self.fused + self.plain
    }

    fn distributes(&self) -> bool {
        self.fused > 0 && self.other == 0
    }
}

impl Simplifier<'_> {
    pub(super) fn consumed_in_branches(
        &mut self,
        consumer: &'static Foreign,
        arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Result<Expression, Vec<Expression>> {
        let Foreign::Call { boundary: Boundary { iteration: Some(iteration), .. }, .. } = consumer
        else {
            return Err(arguments);
        };
        let Some(position) = array_position(*iteration, arguments.len()) else {
            return Err(arguments);
        };
        let mut leaves = Leaves::default();
        self.count_leaves(&arguments[position], true, &mut leaves);
        if !leaves.distributes() || (leaves.empty > 0 && !has_empty_result(*iteration)) {
            return Err(arguments);
        }
        let copied = leaves.consumed() > 1;
        let callbacks_fit = arguments
            .iter()
            .enumerate()
            .all(|(at, argument)| at == position || is_within_size(argument, COPIED_CALLBACK_SIZE));
        if copied && !callbacks_fit {
            return Err(arguments);
        }
        let mut arguments = arguments;
        let array = arguments.remove(position);
        let mut bindings = vec![];
        for argument in &mut arguments {
            if is_trivial(argument) || self.is_function(argument.monotype) {
                continue;
            }
            let local = self.named_local("initial", argument.monotype);
            let value = std::mem::replace(argument, local.expression());
            bindings.push(Binding { local, value });
        }
        let mut consume = |simplifier: &mut Simplifier<'_>, leaf: Leaf, array: Expression| {
            if leaf == Leaf::Empty {
                return empty_result(*iteration, &arguments, monotype, simplifier);
            }
            let mut copy: Vec<Expression> =
                arguments.iter().map(|argument| simplifier.renamed(argument)).collect();
            copy.insert(position, array);
            simplifier.foreign(consumer, copy, monotype)
        };
        let distributed = self.consume_leaves(array, monotype, &mut consume);
        Ok(self.let_bindings(bindings, distributed))
    }

    pub(super) fn runs_each_in_branches(
        &self,
        array: &Expression,
        body: &Expression,
        monotype: MonotypeId,
    ) -> bool {
        let mut leaves = Leaves::default();
        self.count_leaves(array, true, &mut leaves);
        let fits = leaves.consumed() <= 1 || is_within_size(body, COPIED_CALLBACK_SIZE);
        leaves.distributes() && fits && self.monotypes.effect_result(monotype).is_some()
    }

    pub(super) fn each_in_branches(
        &mut self,
        array: Expression,
        element: Local,
        body: Expression,
        monotype: MonotypeId,
    ) -> Expression {
        let unit = self
            .monotypes
            .effect_result(monotype)
            .expect("invariant violated: an action run for each element has a result");
        let step_type = self.monotypes.function_shared(element.monotype, body.monotype);
        let parameters = vec![element];
        let step =
            Expression::new(ExpressionKind::Lambda { parameters, body: Box::new(body) }, step_type);
        let mut consume = |simplifier: &mut Simplifier<'_>, leaf: Leaf, array: Expression| {
            if leaf == Leaf::Empty {
                let unit = Box::new(Expression::new(ExpressionKind::Unit, unit));
                return Expression::new(ExpressionKind::EffectPure(unit), monotype);
            }
            let ExpressionKind::Lambda { mut parameters, body } = simplifier.renamed(&step).kind
            else {
                unreachable!("invariant violated: a renamed lambda is a lambda")
            };
            let element = parameters.remove(0);
            let results = Results::Discarded;
            let each =
                ExpressionKind::EffectEach { array: Box::new(array), element, body, results };
            Expression::new(each, monotype)
        };
        self.consume_leaves(array, monotype, &mut consume)
    }

    fn is_function(&self, monotype: MonotypeId) -> bool {
        matches!(self.monotypes.get(monotype), Monotype::Function { .. })
    }

    fn count_leaves(&self, array: &Expression, outermost: bool, leaves: &mut Leaves) {
        match &array.kind {
            ExpressionKind::If { then, otherwise, .. } => {
                self.count_leaves(then, false, leaves);
                self.count_leaves(otherwise, false, leaves);
            }
            ExpressionKind::Case { alternatives, .. } => {
                for alternative in alternatives {
                    match &alternative.body {
                        Guarded::Unconditional(body) => self.count_leaves(body, false, leaves),
                        Guarded::Guards(branches) => {
                            for branch in branches {
                                self.count_leaves(&branch.body, false, leaves);
                            }
                        }
                    }
                }
            }
            ExpressionKind::Let { body, .. } => self.count_leaves(body, outermost, leaves),
            _ if outermost => leaves.other += 1,
            _ => match self.leaf(array) {
                Leaf::Empty => leaves.empty += 1,
                Leaf::Fused => leaves.fused += 1,
                Leaf::Plain => leaves.plain += 1,
                Leaf::Other => leaves.other += 1,
            },
        }
    }

    fn leaf(&self, array: &Expression) -> Leaf {
        if self.is_empty_array(array) {
            return Leaf::Empty;
        }
        match &array.kind {
            ExpressionKind::Foreign { foreign: Foreign::Range, .. } => Leaf::Fused,
            ExpressionKind::Foreign { foreign, .. } if foreign.calls(ARRAY_REPLICATE) => {
                Leaf::Fused
            }
            ExpressionKind::Foreign {
                foreign: Foreign::Call { boundary: Boundary { iteration: Some(iteration), .. }, .. },
                ..
            } if is_stage(*iteration) => Leaf::Fused,
            ExpressionKind::Local(_) | ExpressionKind::Array(_) => Leaf::Plain,
            _ => Leaf::Other,
        }
    }

    fn consume_leaves(
        &mut self,
        array: Expression,
        monotype: MonotypeId,
        consume: &mut dyn FnMut(&mut Simplifier<'_>, Leaf, Expression) -> Expression,
    ) -> Expression {
        let kind = match array.kind {
            ExpressionKind::If { condition, then, otherwise } => ExpressionKind::If {
                condition,
                then: Box::new(self.consume_leaves(*then, monotype, consume)),
                otherwise: Box::new(self.consume_leaves(*otherwise, monotype, consume)),
            },
            ExpressionKind::Case { scrutinees, alternatives } => {
                let alternatives = alternatives.into_iter().map(|alternative| {
                    let body = match alternative.body {
                        Guarded::Unconditional(body) => {
                            Guarded::Unconditional(self.consume_leaves(body, monotype, consume))
                        }
                        Guarded::Guards(branches) => {
                            let branches = branches.into_iter().map(|branch| GuardedBranch {
                                guards: branch.guards,
                                body: self.consume_leaves(branch.body, monotype, consume),
                            });
                            Guarded::Guards(branches.collect())
                        }
                    };
                    Alternative { body, ..alternative }
                });
                let alternatives = alternatives.collect();
                ExpressionKind::Case { scrutinees, alternatives }
            }
            ExpressionKind::Let { bindings, body } => ExpressionKind::Let {
                bindings,
                body: Box::new(self.consume_leaves(*body, monotype, consume)),
            },
            kind => {
                let array = Expression { kind, ..array };
                let leaf = self.leaf(&array);
                return consume(self, leaf, array);
            }
        };
        Expression { kind, monotype, ..array }
    }
}

fn is_stage(iteration: Iteration) -> bool {
    matches!(
        iteration,
        Iteration::Map
            | Iteration::MapWithIndex
            | Iteration::Filter
            | Iteration::Bind
            | Iteration::ZipWith
    )
}

fn array_position(iteration: Iteration, count: usize) -> Option<usize> {
    match (iteration, count) {
        (Iteration::FoldLeft | Iteration::FoldRight, 3) => Some(2),
        (Iteration::Map | Iteration::MapWithIndex | Iteration::Filter, 2) => Some(1),
        (Iteration::Any | Iteration::All, 2) => Some(1),
        (Iteration::Bind, 2) => Some(0),
        _ => None,
    }
}

fn has_empty_result(iteration: Iteration) -> bool {
    matches!(
        iteration,
        Iteration::FoldLeft
            | Iteration::FoldRight
            | Iteration::Map
            | Iteration::MapWithIndex
            | Iteration::Filter
            | Iteration::Bind
            | Iteration::Any
            | Iteration::All
    )
}

fn empty_result(
    iteration: Iteration,
    arguments: &[Expression],
    monotype: MonotypeId,
    simplifier: &mut Simplifier<'_>,
) -> Expression {
    let kind = match iteration {
        Iteration::FoldLeft | Iteration::FoldRight => return simplifier.renamed(&arguments[1]),
        Iteration::Any => ExpressionKind::Literal(Literal::Boolean(false)),
        Iteration::All => ExpressionKind::Literal(Literal::Boolean(true)),
        _ => ExpressionKind::Array(vec![]),
    };
    Expression::new(kind, monotype)
}
