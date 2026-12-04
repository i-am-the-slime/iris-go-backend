//! One comparison of two Strings for a choice among less, equal and greater.
//!
//! `case compare key k of LT -> …; EQ -> …; GT -> …` of Strings, as `Data.Map`'s `lookup`,
//! `insert` and `delete` make at every node, is a comparison in PureScript's code-unit order
//! followed by an equality test:
//!
//! ```go
//! if prim.CompareString(key, k) < 0 {
//!     node = node.Left
//!     continue
//! }
//! if key == k {
//!     return node.Value
//! }
//! ```
//!
//! Where the keys share a long prefix both read it, and the equal key is read twice. The
//! comparison's answer is kept and tested instead:
//!
//! ```go
//! compared := prim.CompareString(key, k)
//! if compared < 0 { … }
//! if compared == 0 { … }
//! ```
//!
//! - **Shape in**: `if prim.CompareString(a, b) <op> 0`, of locals or their fields, followed by
//!   tests of `a == b`, `a != b` or `prim.CompareString(a, b) <op> 0` of the same two: in its
//!   `else`, or after it when its branch ends in a `return`, `continue` or `break`.
//! - **Shape out**: `compared := prim.CompareString(a, b)` before the first test, and each test
//!   of the chain a test of `compared` against 0.
//! - **Why not earlier**: `Ord String`'s `compare` is a choice by `<` and `==`, which the
//!   sorting and map passes read as the order it is; only Go tells `<` of Strings from `==`.
//! - **Relies on**: end-blocks-at-divergence, so that a branch that leaves ends with the
//!   statement that leaves; `prim.CompareString` answering 0 exactly for equal Strings.
//! - **Leaves for**: nothing.
//! - **Pays on**: <holdout5 template naive, whose contexts are `Map String Value`s looked up by
//!   field name, 3 %>.
//! - **Fires on**:
//!   1805922101_a_map_of_strings_compares_each_key_once_per_node,
//!   1803800003_a_record_accumulator_read_by_a_helper_before_its_map_is_updated_is_a_go_map,
//!   1803800004_a_record_accumulator_read_by_a_helper_before_its_hash_map_is_updated_inserts_in_place.

use rayon::prelude::*;
use rustc_hash::FxHashSet;

use super::build::{call, identifier_expression};
use crate::go_traversal::each_block_in_declaration;
use crate::syntax::{GoBinaryOperator, GoDeclaration, GoExpression, GoPackage, GoStatement};

pub(super) fn compare_strings_once(
    declarations: &mut [GoDeclaration],
    taken: &(dyn Fn(&str) -> bool + Sync),
) {
    declarations.par_iter_mut().for_each(|declaration| {
        let mut names = declaration.declared_names().names;
        each_block_in_declaration(declaration, |block| {
            let mut position = 0;
            while position < block.len() {
                if compare_once_at(block, position, &mut names, taken) {
                    position += 1;
                }
                position += 1;
            }
        });
    });
}

/// The two Strings a test compares by `prim.CompareString`.
#[derive(PartialEq)]
struct Compared {
    left: GoExpression,
    right: GoExpression,
}

fn compare_once_at(
    block: &mut Vec<GoStatement>,
    position: usize,
    names: &mut FxHashSet<String>,
    taken: &(dyn Fn(&str) -> bool + Sync),
) -> bool {
    let GoStatement::If { condition, .. } = &block[position] else { return false };
    let Some(compared) = three_way(condition) else { return false };
    if !later_test(block, position, &compared) {
        return false;
    }
    let name = fresh_name("compared", names, taken);
    let answer = identifier_expression(&name);
    let mut at = Some(position);
    let mut block_of_test: &mut Vec<GoStatement> = block;
    while let Some(test) = at {
        let GoStatement::If { condition, .. } = &mut block_of_test[test] else { break };
        if !retest(condition, &compared, &answer) {
            break;
        }
        let next = next_test(block_of_test, test);
        block_of_test = match next {
            Next::Else => {
                let GoStatement::If { otherwise, .. } = &mut block_of_test[test] else {
                    unreachable!("invariant violated: the test is an if")
                };
                at = first_statement(otherwise);
                otherwise
            }
            Next::After(after) => {
                at = Some(after);
                block_of_test
            }
            Next::None => break,
        };
    }
    let comparison = call(
        GoExpression::qualified(GoPackage::Prim, "CompareString"),
        vec![compared.left, compared.right],
    );
    block.insert(position, GoStatement::Define { names: vec![name], values: vec![comparison] });
    true
}

/// Whether a test after the first one compares the same two Strings.
fn later_test(block: &[GoStatement], position: usize, compared: &Compared) -> bool {
    let (statements, at) = match next_test(block, position) {
        Next::Else => {
            let GoStatement::If { otherwise, .. } = &block[position] else { return false };
            let Some(at) = first_statement(otherwise) else { return false };
            (otherwise.as_slice(), at)
        }
        Next::After(after) => (block, after),
        Next::None => return false,
    };
    let GoStatement::If { condition, .. } = &statements[at] else { return false };
    equality(condition).is_some_and(|tested| same_strings(&tested, compared))
        || three_way(condition).is_some_and(|tested| tested == *compared)
}

enum Next {
    /// The next test is the first statement of the `else`.
    Else,
    /// The next test follows the `if` in its block, at this position.
    After(usize),
    None,
}

/// Where the test that runs only when the `if` at the position fails is.
fn next_test(block: &[GoStatement], position: usize) -> Next {
    let GoStatement::If { then, otherwise, .. } = &block[position] else { return Next::None };
    if !otherwise.is_empty() {
        return match first_statement(otherwise) {
            Some(_) => Next::Else,
            None => Next::None,
        };
    }
    let leaves = then.iter().rev().find(|statement| !matches!(statement, GoStatement::Line(_)));
    if !leaves.is_some_and(leaves_block) {
        return Next::None;
    }
    match (position + 1..block.len()).find(|&at| !matches!(block[at], GoStatement::Line(_))) {
        Some(after) if matches!(block[after], GoStatement::If { .. }) => Next::After(after),
        _ => Next::None,
    }
}

/// The position of the first statement of a block that is not a line directive, when it is an
/// `if`.
fn first_statement(block: &[GoStatement]) -> Option<usize> {
    let at = block.iter().position(|statement| !matches!(statement, GoStatement::Line(_)))?;
    matches!(block[at], GoStatement::If { .. }).then_some(at)
}

fn leaves_block(statement: &GoStatement) -> bool {
    matches!(
        statement,
        GoStatement::Return(_)
            | GoStatement::Continue
            | GoStatement::Break
            | GoStatement::BreakTo(_)
    ) || statement.is_panic()
}

/// The test against the kept answer, when the condition compares the same two Strings.
fn retest(condition: &mut GoExpression, compared: &Compared, answer: &GoExpression) -> bool {
    let tests_compared = match (three_way(condition), equality(condition)) {
        (Some(tested), _) => tested == *compared,
        (_, Some(tested)) => same_strings(&tested, compared),
        _ => false,
    };
    let GoExpression::Binary { operator, .. } = condition else { return false };
    if !tests_compared {
        return false;
    }
    let operator = *operator;
    *condition = GoExpression::Binary {
        operator,
        left: Box::new(answer.clone()),
        right: Box::new(GoExpression::Integer(0)),
    };
    true
}

/// `prim.CompareString(a, b) <op> 0` of two plain values.
fn three_way(condition: &GoExpression) -> Option<Compared> {
    let GoExpression::Binary { operator, left, right } = condition else { return None };
    if !is_comparison(*operator) || **right != GoExpression::Integer(0) {
        return None;
    }
    let GoExpression::Call { function, arguments } = &**left else { return None };
    if !function.is_qualified(GoPackage::Prim, "CompareString") {
        return None;
    }
    let [first, second] = arguments.as_slice() else { return None };
    (is_plain(first) && is_plain(second))
        .then(|| Compared { left: first.clone(), right: second.clone() })
}

/// `a == b` or `a != b` of two plain values.
fn equality(condition: &GoExpression) -> Option<Compared> {
    let GoExpression::Binary { operator, left, right } = condition else { return None };
    if !matches!(operator, GoBinaryOperator::Equal | GoBinaryOperator::NotEqual) {
        return None;
    }
    (is_plain(left) && is_plain(right))
        .then(|| Compared { left: (**left).clone(), right: (**right).clone() })
}

/// Whether an equality test is of the two Strings, in either order: `==` is symmetric.
fn same_strings(tested: &Compared, compared: &Compared) -> bool {
    tested == compared || (tested.left == compared.right && tested.right == compared.left)
}

fn is_comparison(operator: GoBinaryOperator) -> bool {
    matches!(
        operator,
        GoBinaryOperator::Equal
            | GoBinaryOperator::NotEqual
            | GoBinaryOperator::LessThan
            | GoBinaryOperator::LessThanOrEqual
            | GoBinaryOperator::GreaterThan
            | GoBinaryOperator::GreaterThanOrEqual
    )
}

/// A local or a field of one, which reads the same wherever the chain reads it: no statement
/// runs between the tests.
fn is_plain(value: &GoExpression) -> bool {
    match value {
        GoExpression::Identifier(_) => true,
        GoExpression::Field { value, .. } => is_plain(value),
        _ => false,
    }
}

fn fresh_name(
    base: &str,
    names: &mut FxHashSet<String>,
    taken: &(dyn Fn(&str) -> bool + Sync),
) -> String {
    let mut candidate = base.to_string();
    let mut suffix = 2;
    while names.contains(&candidate) || taken(&candidate) {
        candidate = format!("{base}{suffix}");
        suffix += 1;
    }
    names.insert(candidate.clone());
    candidate
}
