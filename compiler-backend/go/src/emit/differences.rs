use super::fusion::{Demand, Need};
use super::{Emitter, binary, builtin_call, identifier_expression, is_simple, length};
use crate::error::GoResult;
use crate::monomorphic::Expression;
use crate::monotype::{Monotype, MonotypeId};
use crate::syntax::{
    GoBinaryOperator, GoBuiltin, GoExpression, GoPackage, GoStatement, GoType, GoUnaryOperator,
};

const SCANNED_LENGTH: i64 = 32;

#[derive(Clone, Copy, PartialEq, Eq)]
enum Strategy {
    Scanned,
    Counted,
    ByLength,
}

struct Difference {
    kept: GoExpression,
    difference: String,
    counts: String,
    strategy: Strategy,
}

impl<'q, Q> Emitter<'_, '_, 'q, Q>
where
    Q: checking::ExternalQueries,
{
    pub(super) fn array_difference(
        &mut self,
        arguments: &[Expression],
        monotype: MonotypeId,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        let [kept, removed] = arguments else {
            unreachable!("invariant violated: difference takes two arrays")
        };
        let Monotype::Array(element) = *self.monotypes.get(monotype) else {
            unreachable!("invariant violated: difference answers with an array")
        };
        let element_type = self.go_type(element)?;
        let kept = self.value(kept, out)?;
        let strategy = match known_length(&kept) {
            Some(length) if length <= SCANNED_LENGTH => Strategy::Scanned,
            Some(_) => Strategy::Counted,
            None => Strategy::ByLength,
        };
        let fresh = is_fresh_array(&kept);
        let kept = match (strategy, fresh) {
            (Strategy::Scanned, true) => kept,
            _ => self.hoist(kept, "kept", out),
        };
        let difference = Difference {
            kept,
            difference: self.temporary("difference"),
            counts: match strategy {
                Strategy::Scanned => String::new(),
                _ => self.temporary("counts"),
            },
            strategy,
        };
        self.prepare_difference(&difference, &element_type, fresh, out);
        self.remove_each(&difference, removed, out)?;
        if strategy != Strategy::Scanned {
            out.extend(self.keep_uncounted(&difference, element_type));
        }
        Ok(identifier_expression(&difference.difference))
    }

    fn prepare_difference(
        &mut self,
        difference: &Difference,
        element_type: &GoType,
        fresh: bool,
        out: &mut Vec<GoStatement>,
    ) {
        let Difference { kept, strategy, .. } = difference;
        let counts_type = GoType::Map(Box::new(element_type.clone()), Box::new(GoType::Int));
        let made_counts =
            builtin_call(GoBuiltin::Make, vec![GoExpression::Type(counts_type.clone())]);
        let copied = match fresh {
            true => kept.clone(),
            false => self.slices("Clone", vec![kept.clone()]),
        };
        match strategy {
            Strategy::Scanned => out.push(define(&difference.difference, copied)),
            Strategy::Counted => out.push(define(&difference.counts, made_counts)),
            Strategy::ByLength => {
                out.push(GoStatement::Variable {
                    name: difference.counts.clone(),
                    type_: counts_type,
                    value: None,
                });
                out.push(define(&difference.difference, kept.clone()));
                let long = binary(
                    GoBinaryOperator::GreaterThan,
                    length(kept.clone()),
                    GoExpression::Integer(SCANNED_LENGTH),
                );
                let otherwise = match fresh {
                    true => vec![],
                    false => vec![assign(identifier_expression(&difference.difference), copied)],
                };
                out.push(GoStatement::If {
                    condition: long,
                    then: vec![assign(identifier_expression(&difference.counts), made_counts)],
                    otherwise,
                });
            }
        }
    }

    fn remove_each(
        &mut self,
        difference: &Difference,
        removed: &Expression,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<()> {
        let pipeline = self.pipeline(removed, Demand::FORWARD, Need::Value, out)?;
        let saved = self.tail_loop.take();
        let opened = self.open(pipeline, Need::Value, None);
        self.tail_loop = saved;
        let mut opened = opened?;
        let removal = if opened.spread {
            let each = self.temporary("removed");
            let body = self.removal(difference, identifier_expression(&each));
            vec![GoStatement::Range { index: None, element: each, iterable: opened.element, body }]
        } else if is_simple(&opened.element) {
            self.removal(difference, opened.element)
        } else {
            let each = self.temporary("removed");
            let mut removal = vec![define(&each, opened.element)];
            removal.extend(self.removal(difference, identifier_expression(&each)));
            removal
        };
        opened.body.body().extend(removal);
        let statement = self.close(opened.body);
        out.push(statement);
        Ok(())
    }

    fn removal(&mut self, difference: &Difference, removed: GoExpression) -> Vec<GoStatement> {
        let count = counted_slot(&difference.counts, removed.clone());
        let counted = vec![assign(
            count.clone(),
            binary(GoBinaryOperator::Add, count, GoExpression::Integer(1)),
        )];
        if difference.strategy == Strategy::Counted {
            return counted;
        }
        let current = identifier_expression(&difference.difference);
        let position = self.temporary("position");
        let found = self.slices("Index", vec![current.clone(), removed]);
        let after = binary(
            GoBinaryOperator::Add,
            identifier_expression(&position),
            GoExpression::Integer(1),
        );
        let deleted =
            self.slices("Delete", vec![current.clone(), identifier_expression(&position), after]);
        let scanned = vec![
            define(&position, found),
            GoStatement::If {
                condition: binary(
                    GoBinaryOperator::GreaterThanOrEqual,
                    identifier_expression(&position),
                    GoExpression::Integer(0),
                ),
                then: vec![assign(current, deleted)],
                otherwise: vec![],
            },
        ];
        if difference.strategy == Strategy::Scanned {
            return scanned;
        }
        vec![GoStatement::If {
            condition: is_counting(difference),
            then: counted,
            otherwise: scanned,
        }]
    }

    fn keep_uncounted(
        &mut self,
        difference: &Difference,
        element_type: GoType,
    ) -> Vec<GoStatement> {
        let current = identifier_expression(&difference.difference);
        let each = self.temporary("element");
        let count = counted_slot(&difference.counts, identifier_expression(&each));
        let appended =
            builtin_call(GoBuiltin::Append, vec![current.clone(), identifier_expression(&each)]);
        let filter = GoStatement::Range {
            index: None,
            element: each,
            iterable: difference.kept.clone(),
            body: vec![GoStatement::If {
                condition: binary(
                    GoBinaryOperator::GreaterThan,
                    count.clone(),
                    GoExpression::Integer(0),
                ),
                then: vec![assign(
                    count.clone(),
                    binary(GoBinaryOperator::Subtract, count, GoExpression::Integer(1)),
                )],
                otherwise: vec![assign(current.clone(), appended)],
            }],
        };
        let made = builtin_call(
            GoBuiltin::Make,
            vec![
                GoExpression::Type(GoType::Slice(Box::new(element_type))),
                GoExpression::Integer(0),
                length(difference.kept.clone()),
            ],
        );
        match difference.strategy {
            Strategy::ByLength => vec![GoStatement::If {
                condition: is_counting(difference),
                then: vec![assign(current, made), filter],
                otherwise: vec![],
            }],
            _ => vec![define(&difference.difference, made), filter],
        }
    }
}

fn known_length(array: &GoExpression) -> Option<i64> {
    let GoExpression::Call { function, arguments } = array else { return None };
    match (function.name_in(GoPackage::Array), arguments.as_slice()) {
        (Some("Range"), [GoExpression::Integer(first), GoExpression::Integer(last)]) => {
            Some((last - first).abs() + 1)
        }
        _ => None,
    }
}

fn is_fresh_array(array: &GoExpression) -> bool {
    let GoExpression::Call { function, .. } = array else { return false };
    function.as_builtin() == Some(GoBuiltin::Make)
        || matches!(function.name_in(GoPackage::Array), Some("Range" | "Replicate"))
}

fn is_counting(difference: &Difference) -> GoExpression {
    binary(
        GoBinaryOperator::NotEqual,
        identifier_expression(&difference.counts),
        GoExpression::nil(),
    )
}

fn counted_slot(counts: &str, key: GoExpression) -> GoExpression {
    GoExpression::Index { value: Box::new(identifier_expression(counts)), index: Box::new(key) }
}

fn define(name: &str, value: GoExpression) -> GoStatement {
    GoStatement::Define { names: vec![name.to_string()], values: vec![value] }
}

fn assign(target: GoExpression, value: GoExpression) -> GoStatement {
    GoStatement::Assign { targets: vec![target], values: vec![value] }
}

struct Union {
    union: String,
    seen: String,
    seen_type: GoType,
}

impl<'q, Q> Emitter<'_, '_, 'q, Q>
where
    Q: checking::ExternalQueries,
{
    pub(super) fn array_union(
        &mut self,
        arguments: &[Expression],
        monotype: MonotypeId,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        let [kept, added] = arguments else {
            unreachable!("invariant violated: union takes two arrays")
        };
        let Monotype::Array(element) = *self.monotypes.get(monotype) else {
            unreachable!("invariant violated: union answers with an array")
        };
        let element_type = self.go_type(element)?;
        let kept = self.value(kept, out)?;
        let seen_type = GoType::Map(Box::new(element_type), Box::new(GoType::Bool));
        let union = Union {
            union: self.temporary("union"),
            seen: self.temporary("seen"),
            seen_type: seen_type.clone(),
        };
        out.push(GoStatement::Variable { name: union.seen.clone(), type_: seen_type, value: None });
        out.push(define(&union.union, self.slices("Clip", vec![kept])));
        out.push(self.see_all_when_long(&union));
        let pipeline = self.pipeline(added, Demand::FORWARD, Need::Value, out)?;
        let saved = self.tail_loop.take();
        let opened = self.open(pipeline, Need::Value, None);
        self.tail_loop = saved;
        let mut opened = opened?;
        let addition = if opened.spread {
            let each = self.temporary("added");
            let body = self.addition(&union, identifier_expression(&each));
            vec![GoStatement::Range { index: None, element: each, iterable: opened.element, body }]
        } else if is_simple(&opened.element) {
            self.addition(&union, opened.element)
        } else {
            let each = self.temporary("added");
            let mut addition = vec![define(&each, opened.element)];
            addition.extend(self.addition(&union, identifier_expression(&each)));
            addition
        };
        opened.body.body().extend(addition);
        let statement = self.close(opened.body);
        out.push(statement);
        Ok(identifier_expression(&union.union))
    }

    fn see_all_when_long(&mut self, union: &Union) -> GoStatement {
        let current = identifier_expression(&union.union);
        let seen = identifier_expression(&union.seen);
        let each = self.temporary("element");
        let made = builtin_call(
            GoBuiltin::Make,
            vec![GoExpression::Type(union.seen_type.clone()), length(current.clone())],
        );
        let marked = assign(
            counted_slot(&union.seen, identifier_expression(&each)),
            GoExpression::Boolean(true),
        );
        GoStatement::If {
            condition: binary(
                GoBinaryOperator::GreaterThan,
                length(current.clone()),
                GoExpression::Integer(SCANNED_LENGTH),
            ),
            then: vec![
                assign(seen, made),
                GoStatement::Range {
                    index: None,
                    element: each,
                    iterable: current,
                    body: vec![marked],
                },
            ],
            otherwise: vec![],
        }
    }

    fn addition(&mut self, union: &Union, added: GoExpression) -> Vec<GoStatement> {
        let current = identifier_expression(&union.union);
        let seen = counted_slot(&union.seen, added.clone());
        let appended = assign(
            current.clone(),
            builtin_call(GoBuiltin::Append, vec![current.clone(), added.clone()]),
        );
        let unseen =
            GoExpression::Unary { operator: GoUnaryOperator::Not, operand: Box::new(seen.clone()) };
        let counted = vec![GoStatement::If {
            condition: unseen,
            then: vec![assign(seen, GoExpression::Boolean(true)), appended.clone()],
            otherwise: vec![],
        }];
        let contained = self.slices("Contains", vec![current, added]);
        let missing =
            GoExpression::Unary { operator: GoUnaryOperator::Not, operand: Box::new(contained) };
        let scanned = vec![GoStatement::If {
            condition: missing,
            then: vec![appended, self.see_all_when_long(union)],
            otherwise: vec![],
        }];
        let watching = binary(
            GoBinaryOperator::NotEqual,
            identifier_expression(&union.seen),
            GoExpression::nil(),
        );
        vec![GoStatement::If { condition: watching, then: counted, otherwise: scanned }]
    }
}
