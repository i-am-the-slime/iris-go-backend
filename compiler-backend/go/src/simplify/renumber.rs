//! The ids one thread simplifying one component after another would have given the locals,
//! copies and types that simplification made: each piece of work's locals follow those of the
//! work before it, in the order it made them, and so do its copies; a new type takes its place
//! in the order of the work that first asked for it ([`crate::monotype::SettledTypes`]).

use crate::monomorphic::traversal::for_each_child_mut;
use crate::monomorphic::{
    Expression, ExpressionKind, Function, FunctionId, Guard, Guarded, Local, LocalId, Pattern,
    PatternKind,
};
use crate::monotype::{MonotypeId, SettledTypes};

/// Where the ids a piece of work took for its locals settle.
pub(super) struct LocalNumbering {
    first: u32,
    stride: u32,
    /// For each piece of work, the first id it took, how many of its range it used and where they
    /// settle.
    ranges: Vec<(u32, u32, u32)>,
    /// The chunks taken past every range, by first id, with how many were used and where they
    /// settle.
    chunks: Vec<(u32, u32, u32)>,
    /// The id after the last settled one.
    pub(super) next: u32,
    /// Whether every id already is where it settles, as when one thread took them all.
    pub(super) in_order: bool,
}

impl LocalNumbering {
    /// The numbering of `taken`, each piece of work's ranges with how many of each it used, the
    /// first of them its own range of `stride` ids from `first`.
    pub(super) fn new(
        first: u32,
        stride: u32,
        taken: &[Vec<(u32, u32)>],
        in_order: bool,
    ) -> LocalNumbering {
        let mut next = first;
        let mut ranges = vec![];
        let mut chunks = vec![];
        for work in taken {
            for (index, &(start, used)) in work.iter().enumerate() {
                match index {
                    0 => ranges.push((start, used, next)),
                    _ => chunks.push((start, used, next)),
                }
                next += used;
            }
        }
        chunks.sort_unstable();
        LocalNumbering { first, stride, ranges, chunks, next, in_order }
    }

    fn local(&self, id: LocalId) -> LocalId {
        let Some(offset) = id.0.checked_sub(self.first) else { return id };
        if self.stride > 0
            && let Some(&(start, used, settled)) = self.ranges.get((offset / self.stride) as usize)
            && (start..start + used).contains(&id.0)
        {
            return LocalId(settled + (id.0 - start));
        }
        let position = self.chunks.partition_point(|&(start, _, _)| start <= id.0);
        let &(start, used, settled) = position
            .checked_sub(1)
            .and_then(|position| self.chunks.get(position))
            .expect("invariant violated: a local's id was taken by a piece of work");
        assert!(
            id.0 - start < used,
            "invariant violated: a local's id was taken by a piece of work"
        );
        LocalId(settled + (id.0 - start))
    }
}

pub(super) struct Renumbering {
    pub(super) locals: LocalNumbering,
    pub(super) types: Option<SettledTypes>,
    /// The number of the program's functions, the first copy's id.
    pub(super) originals: u32,
    /// The id each copy settles at, by the id it was made with less `originals`.
    pub(super) copies: Vec<FunctionId>,
}

impl Renumbering {
    /// Whether every id already is where it settles.
    pub(super) fn changes_nothing(&self) -> bool {
        let copies_in_order = self
            .copies
            .iter()
            .enumerate()
            .all(|(index, copy)| copy.0 as usize == self.originals as usize + index);
        let types_in_order = self.types.as_ref().is_none_or(SettledTypes::changes_nothing);
        self.locals.in_order && copies_in_order && types_in_order
    }

    pub(super) fn function(&self, function: &mut Function) {
        function.parameters.iter_mut().for_each(|parameter| self.local_binding(parameter));
        function.result = self.monotype(function.result);
        self.expression(&mut function.body);
    }

    fn monotype(&self, id: MonotypeId) -> MonotypeId {
        match &self.types {
            Some(types) => types.id(id),
            None => id,
        }
    }

    fn function_id(&self, id: FunctionId) -> FunctionId {
        match id.0.checked_sub(self.originals) {
            Some(copy) => self.copies[copy as usize],
            None => id,
        }
    }

    fn local_binding(&self, local: &mut Local) {
        local.id = self.locals.local(local.id);
        local.monotype = self.monotype(local.monotype);
    }

    fn pattern(&self, pattern: &mut Pattern) {
        pattern.monotype = self.monotype(pattern.monotype);
        match &mut pattern.kind {
            PatternKind::Wildcard | PatternKind::Literal(_) => {}
            PatternKind::Variable(local) => self.local_binding(local),
            PatternKind::Named { local, pattern } => {
                self.local_binding(local);
                self.pattern(pattern);
            }
            PatternKind::Array(patterns) | PatternKind::Constructor { arguments: patterns, .. } => {
                patterns.iter_mut().for_each(|pattern| self.pattern(pattern))
            }
            PatternKind::Record(fields) => {
                fields.iter_mut().for_each(|(_, pattern)| self.pattern(pattern))
            }
        }
    }

    pub(super) fn expression(&self, expression: &mut Expression) {
        stack::guarded(|| self.expression_on_stack(expression))
    }

    fn expression_on_stack(&self, expression: &mut Expression) {
        expression.monotype = self.monotype(expression.monotype);
        match &mut expression.kind {
            ExpressionKind::Local(id) => *id = self.locals.local(*id),
            ExpressionKind::Function(id) => *id = self.function_id(*id),
            ExpressionKind::Lambda { parameters, .. } => {
                parameters.iter_mut().for_each(|parameter| self.local_binding(parameter))
            }
            ExpressionKind::Let { bindings, .. } => {
                bindings.iter_mut().for_each(|binding| self.local_binding(&mut binding.local))
            }
            ExpressionKind::EffectBind { local, .. }
            | ExpressionKind::EffectEach { element: local, .. } => self.local_binding(local),
            ExpressionKind::Case { alternatives, .. } => {
                for alternative in alternatives {
                    alternative.patterns.iter_mut().for_each(|pattern| self.pattern(pattern));
                    if let Guarded::Guards(branches) = &mut alternative.body {
                        for guard in branches.iter_mut().flat_map(|branch| &mut branch.guards) {
                            if let Guard::Pattern { pattern, .. } = guard {
                                self.pattern(pattern);
                            }
                        }
                    }
                }
            }
            _ => {}
        }
        for_each_child_mut(expression, &mut |child| self.expression(child));
    }
}
