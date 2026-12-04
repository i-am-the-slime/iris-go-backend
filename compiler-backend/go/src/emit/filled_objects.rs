use crate::go_traversal::{each_block_in_declaration, each_expression_in_statement};
use crate::syntax::{GoBuiltin, GoDeclaration, GoExpression, GoPackage, GoStatement};
use rayon::prelude::*;

pub(super) fn presize_filled_objects(declarations: &mut [GoDeclaration]) {
    declarations.par_iter_mut().for_each(|declaration| {
        each_block_in_declaration(declaration, |block| {
            for position in 0..block.len() {
                let Some(name) = new_object(&block[position]).map(str::to_string) else {
                    continue;
                };
                let next = (position + 1..block.len())
                    .find(|&next| !matches!(block[next], GoStatement::Line(_)));
                let Some(capacity) = next.and_then(|next| poked_entries(&mut block[next], &name))
                else {
                    continue;
                };
                presize(&mut block[position], capacity);
            }
        });
    });
}

fn new_object(statement: &GoStatement) -> Option<&str> {
    let GoStatement::Define { names, values } = statement else { return None };
    let ([name], [GoExpression::Call { function, arguments }]) =
        (names.as_slice(), values.as_slice())
    else {
        return None;
    };
    let GoExpression::Instantiation { function, .. } = function.as_ref() else { return None };
    (arguments.is_empty() && function.is_qualified(GoPackage::Object, "New")).then_some(name)
}

fn poked_entries(statement: &mut GoStatement, name: &str) -> Option<GoExpression> {
    let (capacity, body) = match statement {
        GoStatement::Range { iterable: iterable @ GoExpression::Identifier(_), body, .. } => {
            let length = GoExpression::builtin(GoBuiltin::Len);
            let capacity = GoExpression::Call {
                function: Box::new(length),
                arguments: vec![iterable.clone()],
            };
            (capacity, body)
        }
        GoStatement::Counting {
            start: GoExpression::Integer(0),
            end: end @ (GoExpression::Identifier(_) | GoExpression::Integer(_)),
            body,
            ..
        } => (end.clone(), body),
        _ => return None,
    };
    let last = body.iter().rposition(|statement| !matches!(statement, GoStatement::Line(_)))?;
    let pokes_once = pokes(&body[last], name)
        && body[..last].iter().all(|statement| {
            matches!(statement, GoStatement::Define { .. } | GoStatement::Line(_))
        })
        && body.iter_mut().map(|statement| mentions(statement, name)).sum::<usize>() == 1;
    pokes_once.then_some(capacity)
}

fn pokes(statement: &GoStatement, name: &str) -> bool {
    let GoStatement::Expression(GoExpression::Call { function, arguments }) = statement else {
        return false;
    };
    function.is_qualified(GoPackage::Object, "Poke")
        && matches!(arguments.as_slice(), [_, _, GoExpression::Identifier(object)] if object == name)
}

fn mentions(statement: &mut GoStatement, name: &str) -> usize {
    let mut count = 0;
    each_expression_in_statement(statement, |expression| {
        if matches!(expression, GoExpression::Identifier(found) if found == name) {
            count += 1;
        }
    });
    count
}

fn presize(statement: &mut GoStatement, capacity: GoExpression) {
    let GoStatement::Define { values, .. } = statement else { return };
    let [GoExpression::Call { function, arguments }] = values.as_mut_slice() else { return };
    let GoExpression::Instantiation { function: made, .. } = function.as_mut() else { return };
    **made = GoExpression::qualified(GoPackage::Object, "NewWithCapacity");
    *arguments = vec![capacity];
}
