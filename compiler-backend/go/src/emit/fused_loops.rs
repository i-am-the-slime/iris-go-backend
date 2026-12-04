//! An array that one loop fills, a slot a step, and the next loop only reads, a step at a time,
//! is never made: the second loop's body runs at the end of the first's, on the value the first
//! would have stored.
//!
//! ```go
//! collected := make([]int, len(values))      ref := 0
//! for index, i := range values {             accumulator := 0
//!     ref = ref + i                          for index, i := range values {
//!     collected[index] = ref           =>        ref = ref + i
//! }                                              i := ref
//! accumulator := 0                               accumulator += (1 + index%2) * i
//! for index, i := range collected {          }
//!     accumulator += (1 + index%2) * i
//! }
//! ```
//!
//! Running the reading loop's steps between the filling loop's steps must not be observable, so
//! the reading loop's body only works out scalars from local variables: no calls, no reads
//! through slices or pointers, no division that can fail and no way out of the loop. Neither
//! loop writes a variable the other one reads, and the statements between them, which move up
//! before the first loop, only define variables from values that need no work.

use rayon::prelude::*;
use rustc_hash::FxHashSet;

use crate::go_traversal::{each_block_in_declaration, each_expression_in_statement};
use crate::syntax::{
    GoBinaryOperator, GoBuiltin, GoDeclaration, GoExpression, GoPackage, GoStatement,
    GoUnaryOperator,
};

pub(super) fn fuse_filled_array_loops(declarations: &mut [GoDeclaration]) {
    declarations.par_iter_mut().for_each(|declaration| {
        each_block_in_declaration(declaration, |block| while fuse_one(block) {});
    });
}

/// Fuses the first fill and read in the block, telling whether it found one.
fn fuse_one(block: &mut Vec<GoStatement>) -> bool {
    for made in 0..block.len() {
        let Some(fused) = fusion_at(block, made) else { continue };
        apply(block, made, fused);
        return true;
    }
    false
}

/// Where the parts of a fill and a read lie in the block.
struct Fusion {
    filling: usize,
    between: Vec<usize>,
    reading: usize,
}

fn fusion_at(block: &[GoStatement], made: usize) -> Option<Fusion> {
    let (array, source) = made_array(&block[made])?;
    let filling = next_code(block, made + 1)?;
    let GoStatement::Range {
        index: Some(index),
        element: filling_element,
        iterable: GoExpression::Identifier(iterated),
        body: filling_body,
    } = &block[filling]
    else {
        return None;
    };
    if *iterated != source {
        return None;
    }
    let store = filling_body.iter().rposition(is_code)?;
    stored_value(&filling_body[store], &array, index)?;
    let mut between = vec![];
    let mut at = filling + 1;
    let reading = loop {
        let next = next_code(block, at)?;
        match &block[next] {
            GoStatement::Range { iterable: GoExpression::Identifier(read), .. }
                if *read == array =>
            {
                break next;
            }
            statement if settled_definition(statement) => between.push(next),
            _ => return None,
        }
        at = next + 1;
    };
    let GoStatement::Range { index: reading_index, element, body: reading_body, .. } =
        &block[reading]
    else {
        return None;
    };
    let fusion = Fusion { filling, between, reading };
    let filling_names = Names::of(&filling_body[..store]);
    let reading_names = Names::of(reading_body);
    let mut bound: FxHashSet<&str> = FxHashSet::default();
    bound.insert(element);
    if let Some(reading_index) = reading_index {
        bound.insert(reading_index);
    }
    let reading_reads_outside =
        |name: &str| reading_names.mentioned.contains(name) && !bound.contains(name);
    let stays_apart = filling_names.defined_here.iter().all(|name| !reading_reads_outside(name))
        && filling_names.assigned.iter().all(|name| !reading_names.mentioned.contains(name))
        && reading_names.assigned.iter().all(|name| !filling_names.mentioned.contains(name))
        && filling_names.addressed.iter().all(|name| !reading_names.mentioned.contains(name))
        && !filling_names.defined_here.contains(element.as_str())
        && element != index
        && reading_index.as_ref().is_none_or(|name| {
            name == index
                || (name != filling_element && !filling_names.defined_here.contains(name.as_str()))
        })
        && !reading_reads_outside(index)
        && !reading_reads_outside(filling_element)
        && !filling_names.exits
        && !filling_names.mentioned.contains(&array)
        && reading_body.iter().all(is_scalar_statement);
    let moved_apart = fusion.between.iter().all(|&position| {
        let names = Names::of(std::slice::from_ref(&block[position]));
        names.defined_here.iter().all(|name| !filling_names.mentioned.contains(name))
            && names.mentioned.iter().all(|name| !filling_names.assigned.contains(name))
            && !names.mentioned.contains(&array)
    });
    let unread_after = block[reading + 1..].iter().all(|statement| !mentions(statement, &array));
    (stays_apart && moved_apart && unread_after).then_some(fusion)
}

fn apply(block: &mut Vec<GoStatement>, made: usize, fusion: Fusion) {
    let Fusion { filling, between, reading } = fusion;
    let GoStatement::Range { index: reading_index, element, body: reading_body, .. } =
        std::mem::replace(&mut block[reading], GoStatement::Continue)
    else {
        unreachable!("invariant violated: a fused read is a range loop")
    };
    let moved: Vec<GoStatement> = between
        .iter()
        .map(|&position| std::mem::replace(&mut block[position], GoStatement::Continue))
        .collect();
    let GoStatement::Range { index: Some(index), body, .. } = &mut block[filling] else {
        unreachable!("invariant violated: a fill is a range loop with an index")
    };
    let store = body.iter().rposition(is_code).expect("invariant violated: a fill stores");
    let GoStatement::Assign { values, .. } = body.remove(store) else {
        unreachable!("invariant violated: a fill ends in a store")
    };
    let value = values.into_iter().next().expect("invariant violated: a store has a value");
    let read = Names::of(&reading_body).mentioned;
    let mut rest = vec![];
    if read.contains(&element) {
        rest.push(GoStatement::Define { names: vec![element], values: vec![value] });
    }
    if let Some(reading_index) = reading_index
        && reading_index != *index
        && read.contains(&reading_index)
    {
        let values = vec![GoExpression::Identifier(index.clone())];
        rest.push(GoStatement::Define { names: vec![reading_index], values });
    }
    rest.extend(reading_body);
    body.splice(store..store, rest);
    let placeholders: FxHashSet<usize> = between.iter().copied().chain([reading, made]).collect();
    let mut position = 0;
    block.retain(|_| {
        position += 1;
        !placeholders.contains(&(position - 1))
    });
    let filling = filling - 1;
    block.splice(filling..filling, moved);
}

/// The array and the slice whose length it has, of `array := make([]T, len(source))`.
fn made_array(statement: &GoStatement) -> Option<(String, String)> {
    let GoStatement::Define { names, values } = statement else { return None };
    let ([array], [GoExpression::Call { function, arguments }]) =
        (names.as_slice(), values.as_slice())
    else {
        return None;
    };
    if **function != GoExpression::builtin(GoBuiltin::Make) {
        return None;
    }
    let [GoExpression::Type(_), GoExpression::Call { function: length, arguments: measured }] =
        arguments.as_slice()
    else {
        return None;
    };
    let [GoExpression::Identifier(source)] = measured.as_slice() else { return None };
    (**length == GoExpression::builtin(GoBuiltin::Len)).then(|| (array.clone(), source.clone()))
}

/// The value of `array[index] = value`.
fn stored_value<'s>(
    statement: &'s GoStatement,
    array: &str,
    index: &str,
) -> Option<&'s GoExpression> {
    let GoStatement::Assign { targets, values } = statement else { return None };
    let ([GoExpression::Index { value: target, index: slot }], [value]) =
        (targets.as_slice(), values.as_slice())
    else {
        return None;
    };
    let stores = matches!(target.as_ref(), GoExpression::Identifier(name) if name == array)
        && matches!(slot.as_ref(), GoExpression::Identifier(name) if name == index);
    stores.then_some(value)
}

/// Whether a statement only defines variables from values that need no work.
fn settled_definition(statement: &GoStatement) -> bool {
    let values = match statement {
        GoStatement::Define { values, .. } => values.as_slice(),
        GoStatement::Variable { value: Some(value), .. } => std::slice::from_ref(value),
        _ => return false,
    };
    values.iter().all(|value| {
        matches!(
            value,
            GoExpression::Integer(_)
                | GoExpression::Float(_)
                | GoExpression::Boolean(_)
                | GoExpression::String(_)
                | GoExpression::Rune(_)
                | GoExpression::Identifier(_)
        )
    })
}

/// Whether a statement works out scalars from local variables, and cannot fail or leave.
fn is_scalar_statement(statement: &GoStatement) -> bool {
    match statement {
        GoStatement::Define { values, .. } => values.iter().all(is_scalar),
        GoStatement::Variable { value, .. } => value.iter().all(is_scalar),
        GoStatement::Assign { targets, values } => {
            targets.iter().all(|target| matches!(target, GoExpression::Identifier(_)))
                && values.iter().all(is_scalar)
        }
        GoStatement::If { condition, then, otherwise } => {
            is_scalar(condition)
                && then.iter().all(is_scalar_statement)
                && otherwise.iter().all(is_scalar_statement)
        }
        GoStatement::Line(_) => true,
        _ => false,
    }
}

fn is_scalar(value: &GoExpression) -> bool {
    match value {
        GoExpression::Identifier(_)
        | GoExpression::Integer(_)
        | GoExpression::Float(_)
        | GoExpression::Boolean(_)
        | GoExpression::Rune(_) => true,
        GoExpression::Binary { operator, left, right } => {
            let divides =
                matches!(operator, GoBinaryOperator::Divide | GoBinaryOperator::Remainder);
            let safe_divisor = !divides
                || matches!(right.as_ref(), GoExpression::Integer(divisor) if *divisor != 0);
            safe_divisor && is_scalar(left) && is_scalar(right)
        }
        GoExpression::Unary { operator, operand } => {
            *operator != GoUnaryOperator::Dereference && is_scalar(operand)
        }
        GoExpression::Call { function, arguments } => {
            total_arithmetic(function, arguments) && arguments.iter().all(is_scalar)
        }
        GoExpression::Attributed { value, .. } => is_scalar(value),
        _ => false,
    }
}

/// Whether a call is one of prim's Int and Number operations, which answer for every argument:
/// division by zero is 0, and the Positive ones are only ever called with a positive constant.
fn total_arithmetic(function: &GoExpression, arguments: &[GoExpression]) -> bool {
    const TOTAL: &[&str] = &[
        "IntAdd",
        "IntMul",
        "IntSub",
        "IntAnd",
        "IntOr",
        "IntXor",
        "IntShl",
        "IntShr",
        "IntZshr",
        "IntComplement",
        "IntDiv",
        "IntMod",
        "NumAdd",
        "NumMul",
        "NumSub",
    ];
    const POSITIVE: &[&str] = &["IntDivPositive", "IntModPositive"];
    let named =
        |names: &[&str]| names.iter().any(|name| function.is_qualified(GoPackage::Prim, name));
    named(TOTAL)
        || named(POSITIVE)
            && matches!(arguments, [_, GoExpression::Integer(divisor)] if *divisor > 0)
}

fn is_code(statement: &GoStatement) -> bool {
    !matches!(statement, GoStatement::Line(_))
}

fn next_code(block: &[GoStatement], from: usize) -> Option<usize> {
    (from..block.len()).find(|&position| is_code(&block[position]))
}

fn mentions(statement: &GoStatement, name: &str) -> bool {
    Names::of(std::slice::from_ref(statement)).mentioned.contains(name)
}

/// The variables a block of statements reads, writes, defines and takes the address of.
#[derive(Default)]
struct Names {
    mentioned: FxHashSet<String>,
    /// The variables assigned to, by the names their targets start from.
    assigned: FxHashSet<String>,
    /// The variables defined in the block itself, which statements after it in the same block
    /// would see.
    defined_here: FxHashSet<String>,
    addressed: FxHashSet<String>,
    /// Whether the statements break, continue or return, anywhere outside function literals.
    exits: bool,
}

impl Names {
    fn of(statements: &[GoStatement]) -> Names {
        let mut names = Names::default();
        for statement in statements {
            match statement {
                GoStatement::Define { names: defined, .. } => {
                    names.defined_here.extend(defined.iter().cloned());
                }
                GoStatement::Variable { name, .. } => {
                    names.defined_here.insert(name.clone());
                }
                _ => {}
            }
            names.statement(statement);
        }
        names
    }

    fn statement(&mut self, statement: &GoStatement) {
        match statement {
            GoStatement::Assign { targets, .. } => {
                for target in targets {
                    if let Some(root) = root(target) {
                        self.assigned.insert(root.to_string());
                    }
                }
            }
            GoStatement::Break
            | GoStatement::BreakTo(_)
            | GoStatement::Continue
            | GoStatement::Return(_) => self.exits = true,
            _ => {}
        }
        let nested: &[&Vec<GoStatement>] = match statement {
            GoStatement::If { then, otherwise, .. } => &[then, otherwise],
            GoStatement::Range { body, .. }
            | GoStatement::Counting { body, .. }
            | GoStatement::CountingDown { body, .. }
            | GoStatement::IfAssert { then: body, .. }
            | GoStatement::Loop(body)
            | GoStatement::LabeledLoop { body, .. } => &[body],
            _ => &[],
        };
        for body in nested {
            body.iter().for_each(|statement| self.statement(statement));
        }
        if let GoStatement::Switch { cases, default, .. } = statement {
            for case in cases {
                case.body.iter().for_each(|statement| self.statement(statement));
            }
            if let Some(default) = default {
                default.body.iter().for_each(|statement| self.statement(statement));
            }
        }
        let mut copy = statement.clone();
        each_expression_in_statement(&mut copy, |expression| match expression {
            GoExpression::Identifier(name) => {
                self.mentioned.insert(name.clone());
            }
            GoExpression::Address(value) => {
                if let Some(root) = root(value) {
                    self.addressed.insert(root.to_string());
                }
            }
            _ => {}
        });
        match statement {
            GoStatement::Define { names, .. } => self.mentioned.extend(names.iter().cloned()),
            GoStatement::Variable { name, .. } => {
                self.mentioned.insert(name.clone());
            }
            GoStatement::Range { index, element, .. } => {
                self.mentioned.extend(index.iter().cloned());
                self.mentioned.insert(element.clone());
            }
            _ => {}
        }
    }
}

/// The variable a target of an assignment starts from.
fn root(target: &GoExpression) -> Option<&str> {
    match target {
        GoExpression::Identifier(name) => Some(name),
        GoExpression::Index { value, .. } | GoExpression::Field { value, .. } => root(value),
        GoExpression::Unary { operator: GoUnaryOperator::Dereference, operand } => root(operand),
        GoExpression::Attributed { value, .. } => root(value),
        _ => None,
    }
}
