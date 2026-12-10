use smol_str::SmolStr;

use super::Simplifier;
use crate::foreign::{DEBUG_NOW, DEBUG_SPY, DEBUG_TOOK, DEBUG_TRACE, DebugForeign, Foreign};
use crate::monomorphic::{Binding, Expression, ExpressionKind, Local, LocalId};
use crate::monotype::{Monotype, MonotypeId};

impl Simplifier<'_> {
    /// A Debug foreign as the actions it performs where it is evaluated, each bound before the
    /// value it answers, so that it prints even when that value goes unused:
    ///
    /// - `_spy tag value` is `let v = value; _ = print tag v in v`;
    /// - `_trace value k` is `let _ = print value in k unit`;
    /// - `_traceTime name k` is `let started = now; r = k unit; _ = took name started in r`;
    /// - `_debugger k` is `k unit`.
    pub(super) fn debug_foreign(
        &mut self,
        operation: DebugForeign,
        arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Expression {
        let unit = self.monotypes.intern_shared(Monotype::Unit);
        let mut bindings = vec![];
        let invariant = "invariant violated: a Debug foreign has its arguments";
        let body = match operation {
            DebugForeign::Spy => {
                let [tag, value] = <[Expression; 2]>::try_from(arguments).expect(invariant);
                let value = self.shared_operand(value, "spied", &mut bindings);
                self.performed(&DEBUG_SPY, vec![tag, value.clone()], unit, &mut bindings);
                value
            }
            DebugForeign::Trace => {
                let [value, continuation] =
                    <[Expression; 2]>::try_from(arguments).expect(invariant);
                self.performed(&DEBUG_TRACE, vec![value], unit, &mut bindings);
                applied_to_unit(continuation, unit, monotype)
            }
            DebugForeign::TraceTime => {
                let [name, computation] = <[Expression; 2]>::try_from(arguments).expect(invariant);
                let number = self.monotypes.intern_shared(Monotype::Number);
                let started = self.performed(&DEBUG_NOW, vec![], number, &mut bindings);
                let result = applied_to_unit(computation, unit, monotype);
                let result = self.bound(result, "timed", &mut bindings);
                self.performed(&DEBUG_TOOK, vec![name, started], unit, &mut bindings);
                result
            }
            DebugForeign::Debugger => {
                let [computation] = <[Expression; 1]>::try_from(arguments).expect(invariant);
                applied_to_unit(computation, unit, monotype)
            }
        };
        let kind = ExpressionKind::Let { bindings, body: Box::new(body) };
        self.expression(Expression::new(kind, monotype))
    }

    /// Binds a foreign action, performed unsafely, to a fresh local and answers the local: the
    /// action runs where the binding is evaluated, whether or not anything reads it.
    fn performed(
        &mut self,
        foreign: &'static Foreign,
        arguments: Vec<Expression>,
        result: MonotypeId,
        bindings: &mut Vec<Binding>,
    ) -> Expression {
        let action = self.monotypes.intern_shared(Monotype::Effect(result));
        let action = Expression::new(ExpressionKind::Foreign { foreign, arguments }, action);
        let performed = ExpressionKind::Foreign {
            foreign: &Foreign::UnsafePerformEffect,
            arguments: vec![action],
        };
        self.bound(Expression::new(performed, result), "printed", bindings)
    }

    fn bound(
        &mut self,
        value: Expression,
        name: &'static str,
        bindings: &mut Vec<Binding>,
    ) -> Expression {
        let template =
            Local { id: LocalId(0), name: SmolStr::new_static(name), monotype: value.monotype };
        let local = self.fresh(&template);
        let reference = local.expression();
        bindings.push(Binding { local, value });
        reference
    }
}

fn applied_to_unit(function: Expression, unit: MonotypeId, monotype: MonotypeId) -> Expression {
    let kind = ExpressionKind::Apply {
        function: Box::new(function),
        arguments: vec![Expression::new(ExpressionKind::Unit, unit)],
    };
    Expression::new(kind, monotype)
}
