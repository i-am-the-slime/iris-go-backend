use super::conditions::negated;
use super::{binary, builtin_call, call, identifier_expression};
use crate::go_traversal::{self, Walk};
use crate::syntax::{
    GoBinaryOperator, GoBuiltin, GoDeclaration, GoExpression, GoPackage, GoStatement, GoType,
};
use rayon::prelude::*;

pub fn count_ascii_prefixes_in_place(declarations: &mut [GoDeclaration]) {
    declarations.par_iter_mut().for_each(|declaration| {
        go_traversal::declaration(&mut InPlace, declaration);
    });
}

struct InPlace;

impl Walk for InPlace {
    fn block(&mut self, body: &mut Vec<GoStatement>) {
        body.iter_mut().for_each(|statement| self.statement(statement));
        let mut position = 0;
        while position < body.len() {
            match counted_in_place(&body[position]) {
                Some(counting) => {
                    let added = counting.len();
                    body.splice(position..=position, counting);
                    position += added;
                }
                None => position += 1,
            }
        }
    }
}

fn counted_in_place(statement: &GoStatement) -> Option<Vec<GoStatement>> {
    let GoStatement::Define { names, values } = statement else { return None };
    let ([count], [GoExpression::Call { function, arguments }]) =
        (names.as_slice(), values.as_slice())
    else {
        return None;
    };
    if !function.is_qualified(GoPackage::Prim, "CodeUnitCountPrefix") {
        return None;
    }
    let [predicate, text @ GoExpression::Identifier(_)] = arguments.as_slice() else {
        return None;
    };
    if !matches!(predicate, GoExpression::Identifier(_) | GoExpression::Qualified { .. }) {
        return None;
    }
    let counted = identifier_expression(count);
    let byte_at_count =
        GoExpression::Index { value: Box::new(text.clone()), index: Box::new(counted.clone()) };
    let ascii = GoExpression::Integer(0x80);
    let before_end = binary(
        GoBinaryOperator::LessThan,
        counted.clone(),
        builtin_call(GoBuiltin::Len, vec![text.clone()]),
    );
    let read_as_char =
        GoExpression::Conversion { type_: GoType::Rune, value: Box::new(byte_at_count.clone()) };
    let keeps_counting = binary(
        GoBinaryOperator::LogicalAnd,
        binary(
            GoBinaryOperator::LogicalAnd,
            before_end.clone(),
            binary(GoBinaryOperator::LessThan, byte_at_count.clone(), ascii.clone()),
        ),
        call(predicate.clone(), vec![read_as_char]),
    );
    let one_more = binary(GoBinaryOperator::Add, counted.clone(), GoExpression::Integer(1));
    let counting = GoStatement::Loop(vec![
        GoStatement::If {
            condition: negated(&keeps_counting),
            then: vec![GoStatement::Break],
            otherwise: vec![],
        },
        GoStatement::Assign { targets: vec![counted.clone()], values: vec![one_more] },
    ]);
    let rest = GoExpression::Slice {
        value: Box::new(text.clone()),
        low: Some(Box::new(counted.clone())),
        high: None,
    };
    let counted_beyond = call(
        GoExpression::qualified(GoPackage::Prim, "CodeUnitCountPrefix"),
        vec![predicate.clone(), rest],
    );
    let beyond_ascii = GoStatement::If {
        condition: binary(
            GoBinaryOperator::LogicalAnd,
            before_end,
            binary(GoBinaryOperator::GreaterThanOrEqual, byte_at_count, ascii),
        ),
        then: vec![GoStatement::Assign {
            targets: vec![counted.clone()],
            values: vec![binary(GoBinaryOperator::Add, counted, counted_beyond)],
        }],
        otherwise: vec![],
    };
    let start =
        GoStatement::Define { names: vec![count.clone()], values: vec![GoExpression::Integer(0)] };
    Some(vec![start, counting, beyond_ascii])
}
