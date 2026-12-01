use crate::go_traversal::{self, Walk, each_expression_in_statement};
use crate::syntax::{GoDeclaration, GoExpression, GoPackage, GoStatement};

pub fn sum_code_points_at_source(declarations: &mut [GoDeclaration]) {
    for declaration in declarations {
        go_traversal::declaration(&mut AtSource, declaration);
    }
}

struct AtSource;

impl Walk for AtSource {
    fn expression(&mut self, value: &mut GoExpression) {
        go_traversal::expression(self, value);
        summed_at_source(value);
    }

    fn block(&mut self, body: &mut Vec<GoStatement>) {
        body.iter_mut().for_each(|statement| self.statement(statement));
        summed_joins(body);
    }
}

fn summed_at_source(value: &mut GoExpression) {
    let GoExpression::Call { function, arguments } = value else { return };
    if !function.is_qualified(GoPackage::Prim, "SumCodePoints") {
        return;
    }
    let [GoExpression::Call { function: producer, arguments: produced_from }, initial] =
        arguments.as_mut_slice()
    else {
        return;
    };
    let (package, summed, source) = match produced_from.as_mut_slice() {
        [text] if producer.is_qualified(GoPackage::Prim, "StringToLower") => {
            (GoPackage::Prim, "SumLoweredCodePoints", text)
        }
        [text] if producer.is_qualified(GoPackage::Prim, "StringToUpper") => {
            (GoPackage::Prim, "SumUpperedCodePoints", text)
        }
        [text] if producer.is_qualified(GoPackage::Prim, "ShowString") => {
            (GoPackage::Prim, "SumShownCodePoints", text)
        }
        [_, points] if producer.is_qualified(GoPackage::Direct, "CodePointsFromArray") => {
            (GoPackage::Direct, "SumCodePointArray", points)
        }
        [_, count, text] if producer.is_qualified(GoPackage::Direct, "CodePointTake") => {
            let count = std::mem::replace(count, GoExpression::nil());
            let text = std::mem::replace(text, GoExpression::nil());
            let initial = std::mem::replace(initial, GoExpression::nil());
            *value = GoExpression::Call {
                function: Box::new(GoExpression::qualified(GoPackage::Prim, "SumCodePointPrefix")),
                arguments: vec![count, text, initial],
            };
            return;
        }
        _ => return,
    };
    let source = std::mem::replace(source, GoExpression::nil());
    let initial = std::mem::replace(initial, GoExpression::nil());
    *value = GoExpression::Call {
        function: Box::new(GoExpression::qualified(package, summed)),
        arguments: vec![source, initial],
    };
}

fn summed_joins(body: &mut Vec<GoStatement>) {
    let mut position = 0;
    while position < body.len() {
        match Join::at(body, position) {
            Some(join) => join.sum_instead(body),
            None => position += 1,
        }
    }
}

struct Join {
    first: usize,
    last: usize,
    user: usize,
    built: String,
    parts: GoExpression,
}

impl Join {
    fn at(body: &mut [GoStatement], first: usize) -> Option<Join> {
        let GoStatement::Define { names, values } = &body[first] else { return None };
        let ([buffer], [GoExpression::Conversion { value: empty, .. }]) =
            (names.as_slice(), values.as_slice())
        else {
            return None;
        };
        if **empty != GoExpression::nil() {
            return None;
        }
        let looped = next_code(body, first)?;
        let GoStatement::Range { index: None, element, iterable, body: steps } = &body[looped]
        else {
            return None;
        };
        let GoExpression::Identifier(_) = iterable else { return None };
        let steps: Vec<&GoStatement> =
            steps.iter().filter(|step| !matches!(step, GoStatement::Line(_))).collect();
        let [GoStatement::Assign { targets, values }] = steps.as_slice() else { return None };
        let appends = matches!(
            (targets.as_slice(), values.as_slice()),
            ([GoExpression::Identifier(target)], [GoExpression::Call { function, arguments }])
                if target == buffer
                    && function.is_qualified(GoPackage::Prim, "AppendString")
                    && matches!(arguments.as_slice(),
                        [GoExpression::Identifier(into), GoExpression::Identifier(appended)]
                            if into == buffer && appended == element)
        );
        if !appends {
            return None;
        }
        let last = next_code(body, looped)?;
        let GoStatement::Define { names, values } = &body[last] else { return None };
        let ([built], [GoExpression::Call { function, arguments }]) =
            (names.as_slice(), values.as_slice())
        else {
            return None;
        };
        let finishes = function.is_qualified(GoPackage::Prim, "BufferString")
            && matches!(arguments.as_slice(), [GoExpression::Identifier(finished)] if finished == buffer);
        if !finishes {
            return None;
        }
        let user = next_code(body, last)?;
        let (built, buffer, parts) = (built.clone(), buffer.clone(), iterable.clone());
        let sums_only = counted(&mut body[user], &built, true) == 1
            && counted(&mut body[user], &built, false) == 1
            && body[user + 1..].iter_mut().all(|statement| {
                counted(statement, &built, false) == 0 && counted(statement, &buffer, false) == 0
            })
            && counted(&mut body[user], &buffer, false) == 0;
        sums_only.then_some(Join { first, last, user, built, parts })
    }

    fn sum_instead(self, body: &mut Vec<GoStatement>) {
        let Join { first, last, user, built, parts } = self;
        let mut parts = Some(parts);
        each_expression_in_statement(&mut body[user], |expression| {
            let GoExpression::Call { function, arguments } = expression else { return };
            let sums_built = function.is_qualified(GoPackage::Prim, "SumCodePoints")
                && matches!(arguments.first(), Some(GoExpression::Identifier(name)) if *name == built);
            if let Some(parts) = parts.take_if(|_| sums_built) {
                **function = GoExpression::qualified(GoPackage::Prim, "SumJoinedCodePoints");
                arguments[0] = parts;
            }
        });
        body.drain(first..=last);
    }
}

fn next_code(body: &[GoStatement], after: usize) -> Option<usize> {
    (after + 1..body.len()).find(|&position| !matches!(body[position], GoStatement::Line(_)))
}

fn counted(statement: &mut GoStatement, name: &str, only_summed: bool) -> usize {
    let mut count = 0;
    each_expression_in_statement(statement, |expression| match expression {
        GoExpression::Identifier(identifier) if !only_summed && identifier == name => count += 1,
        GoExpression::Call { function, arguments }
            if only_summed && function.is_qualified(GoPackage::Prim, "SumCodePoints") =>
        {
            if matches!(arguments.first(), Some(GoExpression::Identifier(summed)) if summed == name)
            {
                count += 1;
            }
        }
        _ => {}
    });
    count
}
