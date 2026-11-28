use rustc_hash::FxHashMap;

use crate::graph::{on_cycles, strongly_connected};
use crate::monomorphic::traversal::{for_each_child, reference_graph};
use crate::monomorphic::{Expression, ExpressionKind, FunctionId, Program};

pub(super) type RepetitionScope = usize;

pub(super) struct Repetition {
    scope_of: FxHashMap<*const Expression, RepetitionScope>,
    enclosing: Vec<Option<RepetitionScope>>,
    repeats: Vec<bool>,
}

impl Repetition {
    pub(super) fn of(program: &Program) -> Repetition {
        let repeated_functions = repeated_functions(program);
        let mut repetition =
            Repetition { scope_of: FxHashMap::default(), enclosing: vec![], repeats: vec![] };
        for (function, &repeated) in program.functions.iter().zip(&repeated_functions) {
            let scope = repetition.open(None, repeated);
            repetition.enter(&function.body, scope);
        }
        repetition
    }

    pub(super) fn scope(&self, expression: *const Expression) -> Option<RepetitionScope> {
        self.scope_of.get(&expression).copied()
    }

    pub(super) fn repeats(&self, scope: RepetitionScope) -> bool {
        self.repeats[scope]
    }

    pub(super) fn encloses(&self, outer: RepetitionScope, inner: RepetitionScope) -> bool {
        let mut current = self.enclosing[inner];
        while let Some(scope) = current {
            if scope == outer {
                return true;
            }
            current = self.enclosing[scope];
        }
        false
    }

    fn open(&mut self, enclosing: Option<RepetitionScope>, repeats: bool) -> RepetitionScope {
        self.enclosing.push(enclosing);
        self.repeats.push(repeats);
        self.repeats.len() - 1
    }

    fn enter(&mut self, expression: &Expression, scope: RepetitionScope) {
        self.scope_of.insert(std::ptr::from_ref(expression), scope);
        match &expression.kind {
            ExpressionKind::Lambda { body, .. } => {
                let inner = self.open(Some(scope), true);
                self.enter(body, inner);
            }
            ExpressionKind::EffectEach { array, body, .. } => {
                self.enter(array, scope);
                let inner = self.open(Some(scope), true);
                self.enter(body, inner);
            }
            _ => for_each_child(expression, &mut |child| self.enter(child, scope)),
        }
    }
}

fn repeated_functions(program: &Program) -> Vec<bool> {
    let references = reference_graph(&program.functions);
    let mut repeated = on_cycles(&references, &strongly_connected(&references));
    for function in &program.functions {
        references_from(program, &function.body, false, &mut |id| repeated[id.0 as usize] = true);
    }
    let mut pending: Vec<usize> = (0..repeated.len()).filter(|&index| repeated[index]).collect();
    while let Some(index) = pending.pop() {
        for &callee in &references[index] {
            if !std::mem::replace(&mut repeated[callee], true) {
                pending.push(callee);
            }
        }
    }
    repeated
}

fn references_from(
    program: &Program,
    expression: &Expression,
    inside: bool,
    repeated: &mut impl FnMut(FunctionId),
) {
    match &expression.kind {
        ExpressionKind::Function(id) => {
            if inside || !program.function(*id).parameters.is_empty() {
                repeated(*id);
            }
        }
        ExpressionKind::Apply { function, arguments }
            if let ExpressionKind::Function(id) = function.kind =>
        {
            if inside || program.function(id).parameters.len() != arguments.len() {
                repeated(id);
            }
            for argument in arguments {
                references_from(program, argument, inside, repeated);
            }
        }
        ExpressionKind::Lambda { body, .. } => references_from(program, body, true, repeated),
        ExpressionKind::EffectEach { array, body, .. } => {
            references_from(program, array, inside, repeated);
            references_from(program, body, true, repeated);
        }
        _ => for_each_child(expression, &mut |child| {
            references_from(program, child, inside, repeated)
        }),
    }
}
