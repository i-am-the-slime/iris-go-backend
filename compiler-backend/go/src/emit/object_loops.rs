//! Foreign.Object's `map`, `mapWithKey`, `filter` and `filterWithKey` run in a loop of the
//! program's own over the object's entries, with their callbacks inline, and a `filter` of a
//! `map` runs both in one loop, without the object between them:
//!
//! ```go
//! kept := object.Keeping[int](source)
//! for slot, value := range source.Vals {
//!     mapped := value*3 + 1
//!     if mapped&1 == 0 {
//!         object.Keep(kept, source, slot, mapped)
//!     }
//! }
//! filtered := object.Kept(kept)
//! ```
//!
//! The loop visits the entries in the order they lie rather than in property order. The
//! callbacks are pure, so only the order of the kept keys could tell, and the kept array-index
//! keys sort by value while the others keep their order either way.

use super::iteration::Callback;
use super::{Emitter, Sink, builtin_call, call, field, identifier_expression, length};
use crate::error::GoResult;
use crate::foreign::{
    Foreign, OBJECT_FILTER, OBJECT_FILTER_WITH_KEY, OBJECT_MAP, OBJECT_MAP_WITH_KEY,
};
use crate::monomorphic::{Expression, ExpressionKind};
use crate::monotype::{Monotype, MonotypeId};
use crate::syntax::{GoBuiltin, GoExpression, GoPackage, GoStatement, GoType};

/// A map or a filter over an object, and whether its callback takes the key before the value.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Kind {
    Map { keyed: bool },
    Filter { keyed: bool },
}

impl Kind {
    fn keyed(self) -> bool {
        match self {
            Kind::Map { keyed } | Kind::Filter { keyed } => keyed,
        }
    }

    /// The position of the value among the callback's arguments.
    fn value_position(self) -> usize {
        usize::from(self.keyed())
    }
}

struct Stage<'e> {
    kind: Kind,
    callback: &'e Expression,
    object: &'e Expression,
}

/// The stage a foreign call runs over an object, when it is one of the four.
fn stage(foreign: Foreign, arguments: &[Expression]) -> Option<Stage<'_>> {
    let (kind, callback, object) = match arguments {
        [object, callback] if foreign.calls(OBJECT_MAP) => {
            (Kind::Map { keyed: false }, callback, object)
        }
        [object, callback] if foreign.calls(OBJECT_MAP_WITH_KEY) => {
            (Kind::Map { keyed: true }, callback, object)
        }
        [callback, object] if foreign.calls(OBJECT_FILTER) => {
            (Kind::Filter { keyed: false }, callback, object)
        }
        [callback, object] if foreign.calls(OBJECT_FILTER_WITH_KEY) => {
            (Kind::Filter { keyed: true }, callback, object)
        }
        _ => return None,
    };
    Some(Stage { kind, callback, object })
}

/// The stage an argument computes, when it is a map over an object.
fn inner_map(object: &Expression) -> Option<Stage<'_>> {
    let ExpressionKind::Foreign { foreign, arguments } = &object.kind else { return None };
    stage(**foreign, arguments).filter(|stage| matches!(stage.kind, Kind::Map { .. }))
}

impl<'q, Q> Emitter<'_, '_, 'q, Q>
where
    Q: checking::ExternalQueries,
{
    /// The object a map or a filter over an object makes, by a loop over its entries, when its
    /// callbacks can run inline.
    pub(super) fn object_loop(
        &mut self,
        foreign: Foreign,
        arguments: &[Expression],
        monotype: MonotypeId,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<Option<GoExpression>> {
        let Some(outer) = stage(foreign, arguments) else { return Ok(None) };
        if !self.runs_inline(&outer) {
            return Ok(None);
        }
        let (map, filter) = match outer.kind {
            Kind::Map { .. } => (Some((outer, monotype)), None),
            Kind::Filter { .. } => match inner_map(outer.object) {
                Some(inner) if self.runs_inline(&inner) => {
                    let produces = outer.object.monotype;
                    (Some((inner, produces)), Some(outer))
                }
                _ => (None, Some(outer)),
            },
        };
        let source = match (&map, &filter) {
            (Some((map, _)), _) => map.object,
            (None, Some(filter)) => filter.object,
            (None, None) => unreachable!("invariant violated: an object loop has a stage"),
        };
        let Some(element) = self.object_element(monotype) else { return Ok(None) };
        let produced = map.as_ref().map(|(_, produces)| self.object_element(*produces));
        let Some(produced) = produced.unwrap_or(Some(element)) else { return Ok(None) };
        let element_type = self.go_type(element)?;
        let source = self.value(source, out)?;
        let source = self.hoist(source, "source", out);
        let map = match map {
            Some((stage, _)) => {
                let found = self.callback(stage.callback, 1 + stage.kind.value_position());
                let found = found.expect("invariant violated: an inline map has its callback");
                Some((stage.kind, self.capture(found, out)?, produced))
            }
            None => None,
        };
        let filter = match filter {
            Some(stage) => {
                let found = self.callback(stage.callback, 1 + stage.kind.value_position());
                let found = found.expect("invariant violated: an inline filter has its callback");
                Some((stage.kind, self.capture(found, out)?))
            }
            None => None,
        };
        let built = self.temporary(if filter.is_some() { "kept" } else { "values" });
        let start = match &filter {
            Some(_) => {
                let keeping = self.qualified(GoPackage::Object, "Keeping");
                let keeping = GoExpression::Instantiation {
                    function: Box::new(keeping),
                    arguments: vec![element_type.clone()],
                };
                call(keeping, vec![source.clone()])
            }
            None => {
                let values = GoType::Slice(Box::new(element_type));
                let count = length(field(source.clone(), "Vals"));
                builtin_call(GoBuiltin::Make, vec![GoExpression::Type(values), count])
            }
        };
        out.push(GoStatement::Define { names: vec![built.clone()], values: vec![start] });
        let saved = self.tail_loop.take();
        let looped = self.object_loop_body(&source, &built, map.as_ref(), filter.as_ref());
        self.tail_loop = saved;
        out.push(looped?);
        let made = match filter {
            Some(_) => {
                let kept = self.qualified(GoPackage::Object, "Kept");
                call(kept, vec![identifier_expression(&built)])
            }
            None => {
                let with_values = self.qualified(GoPackage::Object, "WithValues");
                call(with_values, vec![source, identifier_expression(&built)])
            }
        };
        Ok(Some(self.hoist(made, if filter.is_some() { "filtered" } else { "mapped" }, out)))
    }

    /// The loop that runs the stages over every entry of `source` into `built`.
    fn object_loop_body(
        &mut self,
        source: &GoExpression,
        built: &str,
        map: Option<&(Kind, Callback<'_>, MonotypeId)>,
        filter: Option<&(Kind, Callback<'_>)>,
    ) -> GoResult<GoStatement> {
        let slot = self.temporary("slot");
        let value = self.temporary("value");
        let mut key = GoExpression::Index {
            value: Box::new(field(source.clone(), "Keys")),
            index: Box::new(identifier_expression(&slot)),
        };
        let mut body = vec![];
        let reads_key = |kind: Kind, callback: &Callback<'_>| kind.keyed() && callback.reads(0);
        let both_read_key = map.is_some_and(|(kind, callback, _)| reads_key(*kind, callback))
            && filter.is_some_and(|(kind, callback)| reads_key(*kind, callback));
        if both_read_key {
            let name = self.temporary("key");
            body.push(GoStatement::Define { names: vec![name.clone()], values: vec![key] });
            key = identifier_expression(&name);
        }
        let mut current = identifier_expression(&value);
        let value_read = match (map, filter) {
            (Some((kind, callback, _)), _) => callback.reads(kind.value_position()),
            (None, _) => true,
        };
        if let Some((kind, callback, produces)) = map {
            let arguments = self.object_arguments(*kind, callback, &key, current, &mut body)?;
            current = if filter.is_some() {
                let mapped = self.temporary("mapped");
                let sink = Sink::Define(mapped.clone());
                self.apply_callback(callback, arguments, *produces, sink, &mut body)?;
                identifier_expression(&mapped)
            } else {
                self.callback_value(callback, arguments, &mut body)?
            };
        }
        let store = match filter {
            Some((kind, callback)) => {
                let arguments =
                    self.object_arguments(*kind, callback, &key, current.clone(), &mut body)?;
                let condition = self.callback_value(callback, arguments, &mut body)?;
                let keep = self.qualified(GoPackage::Object, "Keep");
                let arguments = vec![
                    identifier_expression(built),
                    source.clone(),
                    identifier_expression(&slot),
                    current,
                ];
                GoStatement::If {
                    condition,
                    then: vec![GoStatement::Expression(call(keep, arguments))],
                    otherwise: vec![],
                }
            }
            None => GoStatement::Assign {
                targets: vec![GoExpression::Index {
                    value: Box::new(identifier_expression(built)),
                    index: Box::new(identifier_expression(&slot)),
                }],
                values: vec![current],
            },
        };
        body.push(store);
        Ok(GoStatement::Range {
            index: Some(slot),
            element: if value_read { value } else { "_".into() },
            iterable: field(source.clone(), "Vals"),
            body,
        })
    }

    /// The arguments a stage's callback takes for an entry: its key, when it takes one, and the
    /// value that reaches the stage.
    fn object_arguments(
        &mut self,
        kind: Kind,
        callback: &Callback<'_>,
        key: &GoExpression,
        value: GoExpression,
        body: &mut Vec<GoStatement>,
    ) -> GoResult<Vec<GoExpression>> {
        let mut arguments = vec![];
        if kind.keyed() {
            arguments.push(self.receive(key.clone(), callback, 0, true, body)?);
        }
        arguments.push(self.receive(value, callback, kind.value_position(), true, body)?);
        Ok(arguments)
    }

    /// Whether a stage's callback runs inline: a lambda or a known function, taking all its
    /// arguments, that returns no effect.
    fn runs_inline(&self, stage: &Stage<'_>) -> bool {
        let arity = 1 + stage.kind.value_position();
        !self.effect_after(stage.callback.monotype, arity)
            && self.callback(stage.callback, arity).is_some()
    }

    /// The type of the values of an object.
    fn object_element(&self, monotype: MonotypeId) -> Option<MonotypeId> {
        match self.monotypes.get(monotype) {
            Monotype::Object(element) => Some(*element),
            _ => None,
        }
    }
}
