//! A `Just` of a record that a function's final loop returns is boxed after the loop, not in it.
//!
//! A Maybe of a record is a pointer to it, and `Data.Map.findMin` walks to the leftmost node in a
//! loop that returns `JustKeyValue(KeyValue{Key: k, Value: v})` from inside it. Inlined into a
//! caller, the record is a value of that loop whose address outlives the iteration, so Go keeps
//! it on the heap even where the caller only reads it: a `minimumBy` over the first entries of a
//! map's queues allocates one per queue per pass. The loop instead carries the record out in a
//! local that nothing takes the address of, and the box is made once the loop is left:
//!
//! ```go
//! func FindMin(value *Map) *KeyValue {
//!     var carried KeyValue
//! found:
//!     for {
//!         if value == Leaf {
//!             return nil
//!         }
//!         …
//!         if l == Leaf {
//!             carried = KeyValue{Key: k, Value: v}
//!             break found
//!         }
//!         value = l
//!     }
//!     returned := carried
//!     return &returned
//! }
//! ```
//!
//! The box is declared where only a `Just` reaches, so a call that is not inlined allocates for a
//! `Just` as it did and nothing for a `Nothing`; an inlined one declares it in the caller's own
//! scope, where it stays on the stack when nothing keeps the pointer. Only the loop a function
//! ends with is changed, whose every `Just` is of one record type: leaving it leaves the function.

use rayon::prelude::*;
use rustc_hash::FxHashSet;

use super::carried_maybes::Justs;
use super::scalars::fresh;
use crate::syntax::{GoDeclaration, GoExpression, GoStatement, GoType};

pub(super) fn build_returned_justs_outside_loops(
    declarations: &mut [GoDeclaration],
    justs: &Justs,
) {
    if justs.is_empty() {
        return;
    }
    declarations.par_iter_mut().for_each(|declaration| {
        let mut names = declaration.all_names();
        let GoDeclaration::Function { body, .. } = declaration else { return };
        carry_out_of_final_loop(body, justs, &mut names);
    });
}

fn carry_out_of_final_loop(
    body: &mut Vec<GoStatement>,
    justs: &Justs,
    names: &mut FxHashSet<String>,
) {
    let Some(GoStatement::Loop(looped)) = body.last() else { return };
    let mut record_types = vec![];
    collect_returned_justs(looped, justs, &mut record_types);
    let [record_type] = record_types.as_slice() else { return };
    let record_type = record_type.clone();
    let carried = fresh("carried", "Just", names);
    let returned = fresh("returned", "Just", names);
    let label = fresh("found", "Just", names);
    let Some(GoStatement::Loop(mut looped)) = body.pop() else { unreachable!() };
    carry_out(&mut looped, justs, &carried, &label);
    body.push(GoStatement::Variable { name: carried.clone(), type_: record_type, value: None });
    body.push(GoStatement::LabeledLoop { label, body: looped, once: false });
    body.push(GoStatement::Define {
        names: vec![returned.clone()],
        values: vec![GoExpression::Identifier(carried)],
    });
    let address = GoExpression::Address(Box::new(GoExpression::Identifier(returned)));
    body.push(GoStatement::Return(Some(address)));
}

/// The record a `return` of a `Just` boxes, and the name of the `Just`.
fn returned_just<'s>(
    statement: &'s GoStatement,
    justs: &Justs,
) -> Option<(&'s str, &'s GoExpression)> {
    let GoStatement::Return(Some(GoExpression::Call { function, arguments })) = statement else {
        return None;
    };
    let GoExpression::Identifier(just) = function.as_ref() else { return None };
    let [record] = arguments.as_slice() else { return None };
    justs.contains_key(just).then_some((just.as_str(), record))
}

/// The record types of the `Just`s that the statements return, outside function literals.
fn collect_returned_justs(body: &[GoStatement], justs: &Justs, record_types: &mut Vec<GoType>) {
    for statement in body {
        if let Some((just, _)) = returned_just(statement, justs) {
            let record_type = &justs[just];
            if !record_types.contains(record_type) {
                record_types.push(record_type.clone());
            }
            continue;
        }
        for block in blocks(statement) {
            collect_returned_justs(block, justs, record_types);
        }
    }
}

/// Every `return` of a `Just` becomes the record carried out and a `break` out of the loop.
fn carry_out(body: &mut Vec<GoStatement>, justs: &Justs, carried: &str, label: &str) {
    let mut position = 0;
    while position < body.len() {
        if let Some((_, record)) = returned_just(&body[position], justs) {
            let assign = GoStatement::Assign {
                targets: vec![GoExpression::Identifier(carried.to_string())],
                values: vec![record.clone()],
            };
            body[position] = GoStatement::BreakTo(label.to_string());
            body.insert(position, assign);
            position += 2;
            continue;
        }
        for block in blocks_mut(&mut body[position]) {
            carry_out(block, justs, carried, label);
        }
        position += 1;
    }
}

fn blocks(statement: &GoStatement) -> Vec<&Vec<GoStatement>> {
    match statement {
        GoStatement::If { then, otherwise, .. } => vec![then, otherwise],
        GoStatement::IfAssert { then, .. } => vec![then],
        GoStatement::Switch { cases, default, .. } => {
            let mut blocks: Vec<_> = cases.iter().map(|case| &case.body).collect();
            blocks.extend(default.iter().map(|default| &default.body));
            blocks
        }
        GoStatement::Loop(body)
        | GoStatement::Range { body, .. }
        | GoStatement::Counting { body, .. }
        | GoStatement::CountingDown { body, .. }
        | GoStatement::LabeledLoop { body, .. } => vec![body],
        _ => vec![],
    }
}

fn blocks_mut(statement: &mut GoStatement) -> Vec<&mut Vec<GoStatement>> {
    match statement {
        GoStatement::If { then, otherwise, .. } => vec![then, otherwise],
        GoStatement::IfAssert { then, .. } => vec![then],
        GoStatement::Switch { cases, default, .. } => {
            let mut blocks: Vec<_> = cases.iter_mut().map(|case| &mut case.body).collect();
            blocks.extend(default.iter_mut().map(|default| &mut default.body));
            blocks
        }
        GoStatement::Loop(body)
        | GoStatement::Range { body, .. }
        | GoStatement::Counting { body, .. }
        | GoStatement::CountingDown { body, .. }
        | GoStatement::LabeledLoop { body, .. } => vec![body],
        _ => vec![],
    }
}
