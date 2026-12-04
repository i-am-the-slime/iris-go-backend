use rayon::prelude::*;
use rustc_hash::FxHashSet;

use crate::go_traversal::{self, Walk, each_block_in_declaration};
use crate::syntax::{GoCase, GoDeclaration, GoExpression, GoStatement};

/// Whether two blocks are the same code apart from the PureScript lines they are attributed to.
pub(super) fn same_code(left: &[GoStatement], right: &[GoStatement]) -> bool {
    without_lines(left) == without_lines(right)
}

fn without_lines(statements: &[GoStatement]) -> Vec<GoStatement> {
    struct Strip;
    impl Walk for Strip {
        fn block(&mut self, body: &mut Vec<GoStatement>) {
            body.retain(|statement| !matches!(statement, GoStatement::Line(_)));
            body.iter_mut().for_each(|statement| self.statement(statement));
        }

        fn expression(&mut self, value: &mut GoExpression) {
            while let GoExpression::Attributed { value: inner, .. } = value {
                *value = std::mem::replace(inner, GoExpression::Boolean(false));
            }
            go_traversal::expression(self, value);
        }
    }
    let mut statements = statements.to_vec();
    Strip.block(&mut statements);
    statements
}

/// Neighbouring `if`s that test the same thing become one: `paired < 1` choosing one slice and
/// then the other is one test choosing both. The first `if` must not change what the test
/// reads, and must not leave the block on either branch; the variables declared between the
/// two move up.
pub(super) fn join_repeated_tests(declarations: &mut [GoDeclaration]) {
    declarations.par_iter_mut().for_each(|declaration| {
        let strings = super::known::unchanging_strings(declaration);
        each_block_in_declaration(declaration, |block| {
            let mut position = 0;
            while position < block.len() {
                if !join_next_test(block, position, &strings) {
                    position += 1;
                }
            }
        });
    });
}

fn join_next_test(
    block: &mut Vec<GoStatement>,
    position: usize,
    strings: &FxHashSet<String>,
) -> bool {
    let GoStatement::If { condition, then, otherwise } = &block[position] else { return false };
    let stable = super::known::reads_only(condition, strings);
    if !stable || [then, otherwise].iter().any(|branch| leaves(branch)) {
        return false;
    }
    let declared = block[position + 1..]
        .iter()
        .take_while(|statement| matches!(statement, GoStatement::Variable { value: None, .. }))
        .count();
    let next = position + 1 + declared;
    let same = matches!(block.get(next), Some(GoStatement::If { condition: repeated, .. })
        if repeated == condition);
    if !same {
        return false;
    }
    let mut read = vec![];
    go_traversal::each_expression_in_statement(
        &mut GoStatement::Expression(condition.clone()),
        |expression| {
            if let GoExpression::Identifier(name) = expression {
                read.push(name.clone());
            }
        },
    );
    let GoStatement::If { then, otherwise, .. } = &mut block[position] else { unreachable!() };
    let changes = then
        .iter_mut()
        .chain(otherwise.iter_mut())
        .any(|statement| read.iter().any(|name| super::aliases::writes(statement, name)));
    if changes {
        return false;
    }
    let GoStatement::If { then: more, otherwise: more_otherwise, .. } = block.remove(next) else {
        unreachable!()
    };
    let GoStatement::If { then, otherwise, .. } = &mut block[position] else { unreachable!() };
    then.extend(more);
    otherwise.extend(more_otherwise);
    let declarations: Vec<GoStatement> = block.drain(position + 1..next).collect();
    block.splice(position..position, declarations);
    true
}

/// Whether a branch ends by leaving the block it is in.
fn leaves(branch: &[GoStatement]) -> bool {
    branch.last().is_some_and(|last| {
        last.is_panic()
            || matches!(
                last,
                GoStatement::Return(_)
                    | GoStatement::Break
                    | GoStatement::Continue
                    | GoStatement::BreakTo(_)
            )
    })
}

pub(super) fn join_identical_cases(declarations: &mut [GoDeclaration]) {
    declarations.par_iter_mut().for_each(|declaration| {
        each_block_in_declaration(declaration, |block| {
            for statement in block.iter_mut() {
                if let GoStatement::Switch { value: Some(_), cases, .. } = statement {
                    join_cases_of_same_code(cases);
                }
            }
        });
    });
}

fn join_cases_of_same_code(cases: &mut Vec<GoCase>) {
    if !cases.iter().all(|case| case.values.iter().all(is_constant_case_value)) {
        return;
    }
    let mut joined: Vec<GoCase> = Vec::with_capacity(cases.len());
    for case in cases.drain(..) {
        match joined.iter_mut().find(|earlier| same_code_up_to_names(&earlier.body, &case.body)) {
            Some(earlier) => earlier.values.extend(case.values),
            None => joined.push(case),
        }
    }
    *cases = joined;
}

fn is_constant_case_value(value: &GoExpression) -> bool {
    matches!(
        value,
        GoExpression::Integer(_)
            | GoExpression::String(_)
            | GoExpression::Rune(_)
            | GoExpression::Boolean(_)
            | GoExpression::Qualified { .. }
    )
}

fn same_code_up_to_names(left: &[GoStatement], right: &[GoStatement]) -> bool {
    named_in_order(without_lines(left)) == named_in_order(without_lines(right))
}

fn named_in_order(mut statements: Vec<GoStatement>) -> Vec<GoStatement> {
    #[derive(Default)]
    struct NameInOrder {
        names: rustc_hash::FxHashMap<String, String>,
    }
    impl NameInOrder {
        fn declare(&mut self, name: &mut String) {
            let ordered = format!("declared {}", self.names.len());
            self.names.insert(std::mem::replace(name, ordered.clone()), ordered);
        }

        fn rename(&self, name: &mut String) {
            if let Some(ordered) = self.names.get(name) {
                *name = ordered.clone();
            }
        }
    }
    impl Walk for NameInOrder {
        fn statement(&mut self, statement: &mut GoStatement) {
            go_traversal::statement(self, statement);
            match statement {
                GoStatement::Define { names, .. } => {
                    names.iter_mut().for_each(|name| self.declare(name))
                }
                GoStatement::Variable { name, .. } | GoStatement::IfAssert { name, .. } => {
                    self.declare(name)
                }
                GoStatement::BreakTo(label) => self.rename(label),
                _ => {}
            }
        }

        fn expression(&mut self, value: &mut GoExpression) {
            if let GoExpression::Identifier(name) = value {
                self.rename(name);
            }
            go_traversal::expression(self, value);
        }
    }
    NameInOrder::default().block(&mut statements);
    statements
}
