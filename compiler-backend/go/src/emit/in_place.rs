use rustc_hash::{FxHashMap, FxHashSet};

use super::aliases::{is_named, mentions, writes};
use super::scalars::Structs;
use crate::go_traversal::{self, Walk};
use crate::syntax::{GoDeclaration, GoExpression, GoStatement, GoType, GoUnaryOperator};

const IN_PLACE: &str = "InPlace";

const BORROWED: &str = "Borrowed";

pub(super) fn update_fixed_arrays_in_place(
    declarations: &mut Vec<GoDeclaration>,
    structs: &Structs,
) {
    let holders = fixed_array_holders(structs);
    if holders.is_empty() {
        return;
    }
    update_through_pointers(declarations, &holders);
    read_through_pointers(declarations, &holders);
}

fn update_through_pointers(declarations: &mut Vec<GoDeclaration>, holders: &FxHashSet<String>) {
    let candidates = updating_functions(declarations, holders);
    if candidates.is_empty() {
        return;
    }
    let taken = declarations.iter().filter_map(|declaration| declaration.name());
    let taken: FxHashSet<&str> = taken.collect();
    let variants = candidates.into_iter().filter_map(|(name, (updated, through_pointer))| {
        let variant = Variant { name: format!("{name}{IN_PLACE}"), updated, through_pointer };
        (!taken.contains(variant.name.as_str())).then_some((name, variant))
    });
    let variants: FxHashMap<String, Variant> = variants.collect();
    let mut written = vec![];
    for declaration in declarations.iter() {
        let GoDeclaration::Function { name, parameters, body, .. } = declaration else { continue };
        let Some(variant) = variants.get(name) else { continue };
        written.push(in_place_variant(variant, parameters, body, &variants));
    }
    for declaration in declarations.iter_mut().chain(written.iter_mut()) {
        if let GoDeclaration::Function { body, .. } = declaration {
            call_variants_on_locals(body, &variants);
            go_traversal::each_block(body, |block| update_cells_in_place(block, &variants));
        }
    }
    declarations.extend(written);
}

struct Variant {
    name: String,
    updated: usize,
    through_pointer: bool,
}

fn fixed_array_holders(structs: &Structs) -> FxHashSet<String> {
    let holders = structs.iter().filter_map(|(name, fields)| {
        let holds = fields.iter().any(|(_, type_)| matches!(type_, GoType::Array(..)));
        holds.then(|| name.clone())
    });
    holders.collect()
}

fn updating_functions(
    declarations: &[GoDeclaration],
    holders: &FxHashSet<String>,
) -> FxHashMap<String, (usize, bool)> {
    let mut updating = FxHashMap::default();
    for declaration in declarations {
        let GoDeclaration::Function { name, parameters, result: Some(GoType::Named(result)), body } =
            declaration
        else {
            continue;
        };
        if !holders.contains(result) {
            continue;
        }
        let named = |type_: &GoType| is_named_type(type_, result);
        let mut positions = parameters.iter().enumerate().filter(|(_, (_, type_))| {
            named(type_) || matches!(type_, GoType::Pointer(pointee) if named(pointee))
        });
        let (Some((position, (parameter, type_))), None) = (positions.next(), positions.next())
        else {
            continue;
        };
        if captures(body, parameter) {
            continue;
        }
        updating.insert(name.clone(), (position, matches!(type_, GoType::Pointer(_))));
    }
    updating
}

fn is_named_type(type_: &GoType, name: &str) -> bool {
    matches!(type_, GoType::Named(named) if named == name)
}

fn captures(body: &[GoStatement], parameter: &str) -> bool {
    let mut found = false;
    let mut body = body.to_vec();
    for statement in &mut body {
        go_traversal::each_expression_in_statement(statement, |expression| {
            if let GoExpression::Function { body, .. } = expression {
                found |= body.iter_mut().any(|statement| mentions(statement, parameter));
            }
            if let GoExpression::Address(inner) = expression {
                found |= is_named(inner, parameter);
            }
        });
    }
    found
}

fn in_place_variant(
    variant: &Variant,
    parameters: &[(String, GoType)],
    body: &[GoStatement],
    variants: &FxHashMap<String, Variant>,
) -> GoDeclaration {
    let mut parameters = parameters.to_vec();
    let (pointer, pointee) = parameters[variant.updated].clone();
    let mut body = body.to_vec();
    if variant.through_pointer {
        assume_present(&mut body, &pointer);
    } else {
        parameters[variant.updated].1 = GoType::Pointer(Box::new(pointee));
        let mut through = Through { pointer: &pointer };
        through.block(&mut body);
    }
    return_through(&mut body, &pointer, variants);
    take_over_copies(&mut body, &pointer);
    go_traversal::each_block(&mut body, |block| alias_field_snapshots(block, &pointer));
    go_traversal::each_block(&mut body, store_into_branches);
    go_traversal::each_block(&mut body, |block| write_copies_in_place(block, &pointer));
    go_traversal::each_block(&mut body, drop_self_stores);
    GoDeclaration::Function { name: variant.name.clone(), parameters, result: None, body }
}

fn assume_present(body: &mut Vec<GoStatement>, pointer: &str) {
    let absent = GoExpression::Binary {
        operator: crate::syntax::GoBinaryOperator::Equal,
        left: Box::new(GoExpression::Identifier(pointer.to_string())),
        right: Box::new(GoExpression::nil()),
    };
    let present = present(pointer);
    for statement in body.iter_mut() {
        go_traversal::each_expression_in_statement(statement, |expression| {
            if *expression == absent {
                *expression = GoExpression::Boolean(false);
            } else if *expression == present {
                *expression = GoExpression::Boolean(true);
            }
        });
    }
    go_traversal::each_block(body, |block| {
        let mut position = 0;
        while position < block.len() {
            let GoStatement::If { condition: GoExpression::Boolean(holds), then, otherwise } =
                &block[position]
            else {
                position += 1;
                continue;
            };
            let chosen = if *holds { then.clone() } else { otherwise.clone() };
            block.splice(position..=position, chosen);
        }
        let mut position = 0;
        while position + 1 < block.len() {
            let merged = match (&block[position], &block[position + 1]) {
                (
                    GoStatement::Variable { name, value: None, .. },
                    GoStatement::Assign { targets, values },
                ) if targets.len() == 1 && is_named(&targets[0], name) => {
                    Some(GoStatement::Define { names: vec![name.clone()], values: values.clone() })
                }
                _ => None,
            };
            match merged {
                Some(defined) => {
                    block.splice(position..=position + 1, [defined]);
                }
                None => position += 1,
            }
        }
    });
}

fn pointee(pointer: &str) -> GoExpression {
    GoExpression::Unary {
        operator: GoUnaryOperator::Dereference,
        operand: Box::new(GoExpression::Identifier(pointer.to_string())),
    }
}

fn is_pointee(value: &GoExpression, pointer: &str) -> bool {
    matches!(value, GoExpression::Unary { operator: GoUnaryOperator::Dereference, operand }
        if is_named(operand, pointer))
}

struct Through<'a> {
    pointer: &'a str,
}

impl Walk for Through<'_> {
    fn expression(&mut self, value: &mut GoExpression) {
        match value {
            GoExpression::Field { value: record, .. } if is_named(record, self.pointer) => {}
            GoExpression::Identifier(name) if name == self.pointer => {
                *value = pointee(self.pointer);
            }
            _ => go_traversal::expression(self, value),
        }
    }
}

fn return_through(
    body: &mut Vec<GoStatement>,
    pointer: &str,
    variants: &FxHashMap<String, Variant>,
) {
    let mut position = 0;
    while position < body.len() {
        let replacement = match &mut body[position] {
            GoStatement::Return(Some(value)) => Some(returned_through(value, pointer, variants)),
            statement => {
                for block in nested_blocks(statement) {
                    return_through(block, pointer, variants);
                }
                None
            }
        };
        match replacement {
            Some(statements) => {
                let added = statements.len();
                body.splice(position..=position, statements);
                position += added;
            }
            None => position += 1,
        }
    }
}

fn returned_through(
    value: &GoExpression,
    pointer: &str,
    variants: &FxHashMap<String, Variant>,
) -> Vec<GoStatement> {
    let value = value.unattributed();
    if is_pointee(value, pointer) {
        return vec![GoStatement::Return(None)];
    }
    if let GoExpression::Call { function, arguments } = value
        && let GoExpression::Identifier(callee) = function.unattributed()
        && let Some(variant) = variants.get(callee)
        && !variant.through_pointer
        && is_pointee(&arguments[variant.updated], pointer)
        && !arguments.iter().enumerate().any(|(position, argument)| {
            position != variant.updated && expression_mentions(argument, pointer)
        })
    {
        let mut arguments = arguments.clone();
        arguments[variant.updated] = GoExpression::Identifier(pointer.to_string());
        let function = Box::new(GoExpression::Identifier(variant.name.clone()));
        let call = GoExpression::Call { function, arguments };
        return vec![GoStatement::Expression(call), GoStatement::Return(None)];
    }
    let targets = vec![pointee(pointer)];
    let store = GoStatement::Assign { targets, values: vec![value.clone()] };
    vec![store, GoStatement::Return(None)]
}

fn nested_blocks(statement: &mut GoStatement) -> Vec<&mut Vec<GoStatement>> {
    match statement {
        GoStatement::If { then, otherwise, .. } => vec![then, otherwise],
        GoStatement::Switch { cases, default, .. } => {
            let blocks = cases.iter_mut().map(|case| &mut case.body);
            let mut blocks: Vec<&mut Vec<GoStatement>> = blocks.collect();
            if let Some(default) = default {
                blocks.push(&mut default.body);
            }
            blocks
        }
        GoStatement::IfAssert { then: body, .. }
        | GoStatement::Range { body, .. }
        | GoStatement::Counting { body, .. }
        | GoStatement::CountingDown { body, .. }
        | GoStatement::Loop(body)
        | GoStatement::LabeledLoop { body, .. } => vec![body],
        _ => vec![],
    }
}

fn expression_mentions(value: &GoExpression, name: &str) -> bool {
    let mut statement = GoStatement::Expression(value.clone());
    mentions(&mut statement, name)
}

fn take_over_copies(body: &mut Vec<GoStatement>, pointer: &str) {
    go_traversal::each_block(body, |block| {
        let mut position = 0;
        while position < block.len() {
            if !take_over_at(block, position, pointer) {
                position += 1;
            }
        }
    });
}

fn take_over_at(block: &mut Vec<GoStatement>, position: usize, pointer: &str) -> bool {
    let GoStatement::Define { names, values } = &block[position] else { return false };
    let ([copy], [source]) = (names.as_slice(), values.as_slice()) else { return false };
    if !is_pointee(source, pointer) {
        return false;
    }
    let copy = copy.clone();
    let mut rest = block[position + 1..].to_vec();
    if !rest.iter_mut().any(|statement| mentions(statement, &copy)) {
        return false;
    }
    if captures(&rest, &copy) {
        return false;
    }
    let storing_back = |statement: &GoStatement| {
        matches!(statement, GoStatement::Assign { targets, values }
            if targets.len() == 1 && is_pointee(&targets[0], pointer) && is_named(&values[0], &copy))
    };
    let order = TakeOver { copy: &copy, pointer, storing_back: &storing_back };
    if order.statements(&mut rest, false).is_none() {
        return false;
    }
    block.remove(position);
    let mut retarget = Through { pointer: &copy };
    for statement in &mut block[position..] {
        retarget.statement(statement);
        rename(statement, &copy, pointer);
    }
    true
}

struct TakeOver<'a> {
    copy: &'a str,
    pointer: &'a str,
    storing_back: &'a dyn Fn(&GoStatement) -> bool,
}

impl TakeOver<'_> {
    fn statements(&self, statements: &mut [GoStatement], written: bool) -> Option<bool> {
        let mut written = written;
        for statement in statements {
            written = self.statement(statement, written)?;
        }
        Some(written)
    }

    fn statement(&self, statement: &mut GoStatement, written: bool) -> Option<bool> {
        if (self.storing_back)(statement) {
            return Some(written);
        }
        if writes_through(statement, self.pointer) {
            return None;
        }
        let branches = match statement {
            GoStatement::If { condition, .. } => Some(vec![condition.clone()]),
            GoStatement::Switch { value, cases, .. } => {
                let mut tested: Vec<GoExpression> = value.iter().cloned().collect();
                tested.extend(cases.iter().flat_map(|case| case.values.iter().cloned()));
                Some(tested)
            }
            _ => None,
        };
        if let Some(tested) = branches {
            for value in &tested {
                let reads_pointer = expression_mentions(value, self.pointer);
                if expression_mentions(value, self.copy) || (written && reads_pointer) {
                    return None;
                }
            }
            let mut after = written;
            for branch in nested_blocks(statement) {
                after |= self.statements(branch, written)?;
            }
            return Some(after);
        }
        let mentions_pointer = mentions(statement, self.pointer);
        let mentions_copy = mentions(statement, self.copy);
        if written && mentions_pointer {
            return None;
        }
        if mentions_copy && mentions_pointer {
            let GoStatement::Assign { targets, values } = statement else { return None };
            let into_copy = targets.len() == 1 && is_rooted_at(&targets[0], self.copy);
            if !into_copy || values.iter().any(|value| expression_mentions(value, self.copy)) {
                return None;
            }
        }
        Some(written || mentions_copy)
    }
}

fn writes_through(statement: &GoStatement, pointer: &str) -> bool {
    let mut statement = statement.clone();
    let mut found = false;
    go_traversal::each_block(&mut vec![statement.clone()], |block| {
        for statement in block.iter() {
            if let GoStatement::Assign { targets, .. } = statement {
                found |= targets.iter().any(|target| is_rooted_at(target, pointer));
            }
        }
    });
    go_traversal::each_expression_in_statement(&mut statement, |expression| {
        if let GoExpression::Call { arguments, .. } = expression {
            found |= arguments.iter().any(|argument| is_named(argument, pointer));
        }
    });
    found
}

fn is_rooted_at(target: &GoExpression, pointer: &str) -> bool {
    match target {
        GoExpression::Identifier(name) => name == pointer,
        GoExpression::Field { value, .. }
        | GoExpression::Index { value, .. }
        | GoExpression::Unary { operator: GoUnaryOperator::Dereference, operand: value } => {
            is_rooted_at(value, pointer)
        }
        _ => false,
    }
}

fn rename(statement: &mut GoStatement, from: &str, to: &str) {
    go_traversal::each_expression_in_statement(statement, |expression| {
        if is_named(expression, from) {
            *expression = GoExpression::Identifier(to.to_string());
        }
    });
}

fn drop_self_stores(block: &mut Vec<GoStatement>) {
    block.retain(|statement| {
        !matches!(statement, GoStatement::Assign { targets, values }
            if targets.len() == 1 && targets == values)
    });
}

fn call_variants_on_locals(body: &mut Vec<GoStatement>, variants: &FxHashMap<String, Variant>) {
    go_traversal::each_block(body, |block| {
        for statement in block.iter_mut() {
            let GoStatement::Assign { targets, values } = statement else { continue };
            let ([GoExpression::Identifier(local)], [value]) =
                (targets.as_slice(), values.as_slice())
            else {
                continue;
            };
            let GoExpression::Call { function, arguments } = value.unattributed() else { continue };
            let GoExpression::Identifier(callee) = function.unattributed() else { continue };
            let Some(variant) = variants.get(callee) else { continue };
            if variant.through_pointer || !is_named(&arguments[variant.updated], local) {
                continue;
            }
            let others_mention = arguments.iter().enumerate().any(|(position, argument)| {
                position != variant.updated && expression_mentions(argument, local)
            });
            if others_mention {
                continue;
            }
            let mut arguments = arguments.clone();
            let local = GoExpression::Identifier(local.clone());
            arguments[variant.updated] = GoExpression::Address(Box::new(local));
            let function = Box::new(GoExpression::Identifier(variant.name.clone()));
            *statement = GoStatement::Expression(GoExpression::Call { function, arguments });
        }
    });
}

fn significant(block: &[GoStatement], from: usize) -> std::vec::IntoIter<usize> {
    let significant = |&position: &usize| !matches!(block[position], GoStatement::Line(_));
    let positions: Vec<usize> = (from..block.len()).filter(significant).collect();
    positions.into_iter()
}

fn alias_field_snapshots(block: &mut Vec<GoStatement>, pointer: &str) {
    let mut position = 0;
    while position < block.len() {
        if !alias_snapshot_at(block, position, pointer) {
            position += 1;
        }
    }
}

fn alias_snapshot_at(block: &mut Vec<GoStatement>, position: usize, pointer: &str) -> bool {
    let GoStatement::Define { names, values } = &block[position] else { return false };
    let ([snapshot], [field @ GoExpression::Field { value: record, .. }]) =
        (names.as_slice(), values.as_slice())
    else {
        return false;
    };
    if !is_named(record, pointer) {
        return false;
    }
    let (snapshot, field) = (snapshot.clone(), field.clone());
    let rest = &mut block[position + 1..];
    let Some(last_read) = rest.iter_mut().rposition(|statement| mentions(statement, &snapshot))
    else {
        return false;
    };
    if rest[..=last_read].iter().any(|statement| writes_through(statement, pointer)) {
        return false;
    }
    let mut rest_copy = rest.to_vec();
    if rest_copy.iter_mut().any(|statement| writes(statement, &snapshot))
        || captures(&rest_copy, &snapshot)
    {
        return false;
    }
    block.remove(position);
    for statement in &mut block[position..] {
        go_traversal::each_expression_in_statement(statement, |expression| {
            if is_named(expression, &snapshot) {
                *expression = field.clone();
            }
        });
    }
    true
}

fn store_into_branches(block: &mut Vec<GoStatement>) {
    let mut position = 0;
    while position < block.len() {
        if !store_into_branches_at(block, position) {
            position += 1;
        }
    }
}

fn store_into_branches_at(block: &mut Vec<GoStatement>, position: usize) -> bool {
    let GoStatement::Variable { name: result, value: None, .. } = &block[position] else {
        return false;
    };
    let result = result.clone();
    let mut following = significant(block, position + 1);
    let (Some(choice), Some(store)) = (following.next(), following.next()) else { return false };
    let GoStatement::Assign { targets, values } = &block[store] else { return false };
    let ([target], [stored]) = (targets.as_slice(), values.as_slice()) else { return false };
    if !is_named(stored, &result) || expression_mentions(target, &result) {
        return false;
    }
    let target = target.clone();
    let GoExpression::Field { value: record, .. } = &target else { return false };
    let GoExpression::Identifier(record) = record.as_ref() else { return false };
    if block[store + 1..].iter_mut().any(|statement| mentions(statement, &result)) {
        return false;
    }
    let mut choice_statement = block[choice].clone();
    if writes(&mut choice_statement, record) {
        return false;
    }
    if !assigns_last_everywhere(&mut choice_statement, &result, &target) {
        return false;
    }
    block[choice] = choice_statement;
    block.remove(store);
    block.remove(position);
    true
}

fn assigns_last_everywhere(
    statement: &mut GoStatement,
    result: &str,
    target: &GoExpression,
) -> bool {
    let complete = match statement {
        GoStatement::If { otherwise, .. } => !otherwise.is_empty(),
        GoStatement::Switch { default, .. } => default.is_some(),
        _ => false,
    };
    if !complete {
        return false;
    }
    nested_blocks(statement).into_iter().all(|branch| {
        let Some(last) = significant(branch, 0).last() else { return false };
        let before_last = branch[..last].iter_mut().any(|statement| mentions(statement, result));
        if before_last {
            return false;
        }
        match &mut branch[last] {
            GoStatement::Assign { targets, values }
                if targets.len() == 1 && is_named(&targets[0], result) =>
            {
                if expression_mentions(&values[0], result) {
                    return false;
                }
                targets[0] = target.clone();
                true
            }
            nested @ (GoStatement::If { .. } | GoStatement::Switch { .. }) => {
                assigns_last_everywhere(nested, result, target)
            }
            _ => false,
        }
    })
}

fn write_copies_in_place(block: &mut Vec<GoStatement>, pointer: &str) {
    let mut position = 0;
    while position < block.len() {
        if !write_copy_in_place_at(block, position, pointer) {
            position += 1;
        }
    }
}

fn write_copy_in_place_at(block: &mut Vec<GoStatement>, position: usize, pointer: &str) -> bool {
    let GoStatement::Define { names, values } = &block[position] else { return false };
    let ([copy], [source]) = (names.as_slice(), values.as_slice()) else { return false };
    if !matches!(source, GoExpression::Field { value, .. } if is_named(value, pointer)) {
        return false;
    }
    let (copy, source) = (copy.clone(), source.clone());
    let stores_back = |statement: &GoStatement| {
        matches!(statement, GoStatement::Assign { targets, values }
            if targets.len() == 1 && targets[0] == source && is_named(&values[0], &copy))
    };
    let Some(store) = (position + 1..block.len()).find(|&index| stores_back(&block[index])) else {
        return false;
    };
    if block[position + 1..store].iter_mut().any(|statement| mentions(statement, pointer)) {
        return false;
    }
    if block[store + 1..].iter_mut().any(|statement| mentions(statement, &copy)) {
        return false;
    }
    if captures(&block[position + 1..store], &copy) {
        return false;
    }
    block.remove(store);
    block.remove(position);
    for statement in &mut block[position..store - 1] {
        go_traversal::each_expression_in_statement(statement, |expression| {
            if is_named(expression, &copy) {
                *expression = source.clone();
            }
        });
    }
    true
}

fn update_cells_in_place(block: &mut Vec<GoStatement>, variants: &FxHashMap<String, Variant>) {
    let mut position = 0;
    while position < block.len() {
        if !update_cell_in_place_at(block, position, variants) {
            position += 1;
        }
    }
}

fn update_cell_in_place_at(
    block: &mut Vec<GoStatement>,
    position: usize,
    variants: &FxHashMap<String, Variant>,
) -> bool {
    let Some(write) = CellWrite::at(block, position, variants) else { return false };
    if let Some(passed) = PassedThrough::before(block, position, &write) {
        let rewritten = write.passed_through_in_place(block, &passed);
        block.splice(passed.start..=write.write, rewritten);
        return true;
    }
    let rewritten = write.in_place(block, variants);
    block.splice(position..=write.write, rewritten);
    true
}

struct CellWrite<'v> {
    variant: &'v Variant,
    arguments: Vec<GoExpression>,
    between: Vec<usize>,
    cell: String,
    slot: GoExpression,
    constructor: GoExpression,
    write: usize,
}

impl<'v> CellWrite<'v> {
    fn at(
        block: &mut [GoStatement],
        position: usize,
        variants: &'v FxHashMap<String, Variant>,
    ) -> Option<CellWrite<'v>> {
        let GoStatement::Define { names, values } = &block[position] else { return None };
        let ([value], [GoExpression::Call { function, arguments }]) =
            (names.as_slice(), values.as_slice())
        else {
            return None;
        };
        let GoExpression::Identifier(callee) = function.unattributed() else { return None };
        let variant = variants.get(callee).filter(|variant| !variant.through_pointer)?;
        let (value, arguments) = (value.clone(), arguments.clone());
        let mut between = vec![];
        let mut following = significant(block, position + 1);
        let read = loop {
            let next = following.next()?;
            match &block[next] {
                GoStatement::Define { names, values: slots }
                    if matches!(slots.as_slice(), [GoExpression::Index { .. }])
                        && names.len() == 1
                        && matches!(following.clone().next(), Some(index) if matches!(block[index], GoStatement::If { .. })) =>
                {
                    break next;
                }
                GoStatement::Define { names, values } => {
                    let mentioned = names.iter().any(|name| {
                        arguments.iter().any(|argument| expression_mentions(argument, name))
                    });
                    let uses_value = values.iter().any(|item| expression_mentions(item, &value));
                    if mentioned || uses_value {
                        return None;
                    }
                    between.push(next);
                }
                _ => return None,
            }
        };
        let write = following.next()?;
        let GoStatement::Define { names, values: slots } = &block[read] else { return None };
        let (cell, slot) = (names[0].clone(), slots[0].clone());
        let GoStatement::If { condition, then, otherwise } = &block[write] else { return None };
        if *condition != present(&cell) {
            return None;
        }
        let overwrites = matches!(then.as_slice(), [GoStatement::Assign { targets, values }]
            if targets.len() == 1 && is_pointee(&targets[0], &cell) && is_named(&values[0], &value));
        let [GoStatement::Assign { targets, values: built }] = otherwise.as_slice() else {
            return None;
        };
        if !overwrites || targets.len() != 1 || targets[0] != slot {
            return None;
        }
        let GoExpression::Call { function: constructor, arguments: wrapped } = &built[0] else {
            return None;
        };
        if !matches!(wrapped.as_slice(), [argument] if is_named(argument, &value)) {
            return None;
        }
        let constructor = (**constructor).clone();
        if block[write + 1..].iter_mut().any(|statement| mentions(statement, &value)) {
            return None;
        }
        let others_read_slot = arguments.iter().enumerate().any(|(index, argument)| {
            index != variant.updated
                && (contains(argument, &slot) || expression_mentions(argument, &cell))
        });
        if others_read_slot || expression_mentions(&arguments[variant.updated], &cell) {
            return None;
        }
        Some(CellWrite { variant, arguments, between, cell, slot, constructor, write })
    }

    fn statements_between(&self, block: &[GoStatement]) -> Vec<GoStatement> {
        let between = self.between.iter().map(|&index| block[index].clone());
        between.collect()
    }

    fn variant_call(&self) -> GoStatement {
        let mut arguments = self.arguments.clone();
        arguments[self.variant.updated] = GoExpression::Identifier(self.cell.clone());
        let function = Box::new(GoExpression::Identifier(self.variant.name.clone()));
        GoStatement::Expression(GoExpression::Call { function, arguments })
    }

    fn in_place(
        &self,
        block: &[GoStatement],
        variants: &FxHashMap<String, Variant>,
    ) -> Vec<GoStatement> {
        let cell = GoExpression::Identifier(self.cell.clone());
        let mut updated = self.arguments[self.variant.updated].clone();
        replace(&mut updated, &self.slot, &cell);
        let mut then = vec![];
        if let Some(refreshed) = refreshed_through(&updated, &self.cell, variants) {
            then.push(refreshed);
        } else if !is_pointee(&updated, &self.cell) {
            then.push(GoStatement::Assign {
                targets: vec![pointee(&self.cell)],
                values: vec![updated],
            });
        }
        then.push(self.variant_call());
        let fresh = GoExpression::Call {
            function: Box::new(self.constructor.clone()),
            arguments: vec![self.arguments[self.variant.updated].clone()],
        };
        let otherwise = vec![
            GoStatement::Assign { targets: vec![cell.clone()], values: vec![fresh] },
            GoStatement::Assign { targets: vec![self.slot.clone()], values: vec![cell] },
            self.variant_call(),
        ];
        let mut rewritten = self.statements_between(block);
        rewritten.push(GoStatement::Define {
            names: vec![self.cell.clone()],
            values: vec![self.slot.clone()],
        });
        rewritten.push(GoStatement::If { condition: present(&self.cell), then, otherwise });
        rewritten
    }

    fn passed_through_in_place(
        &self,
        block: &[GoStatement],
        passed: &PassedThrough,
    ) -> Vec<GoStatement> {
        let cell = GoExpression::Identifier(self.cell.clone());
        let fresh = GoExpression::Call {
            function: Box::new(self.constructor.clone()),
            arguments: vec![passed.fresh.clone()],
        };
        let absent = GoExpression::Binary {
            operator: crate::syntax::GoBinaryOperator::Equal,
            left: Box::new(cell.clone()),
            right: Box::new(GoExpression::nil()),
        };
        let then = vec![
            GoStatement::Assign { targets: vec![cell.clone()], values: vec![fresh] },
            GoStatement::Assign { targets: vec![self.slot.clone()], values: vec![cell.clone()] },
        ];
        let mut rewritten = self.statements_between(block);
        rewritten.push(GoStatement::Define {
            names: vec![self.cell.clone()],
            values: vec![self.slot.clone()],
        });
        rewritten.push(GoStatement::If { condition: absent, then, otherwise: vec![] });
        for &index in &passed.updates {
            let mut update = block[index].clone();
            rename(&mut update, &passed.child, &self.cell);
            rewritten.push(update);
        }
        rewritten.push(self.variant_call());
        rewritten
    }
}

struct PassedThrough {
    start: usize,
    child: String,
    fresh: GoExpression,
    updates: Vec<usize>,
}

impl PassedThrough {
    fn before(
        block: &mut [GoStatement],
        position: usize,
        write: &CellWrite<'_>,
    ) -> Option<PassedThrough> {
        let GoExpression::Identifier(child) = &write.arguments[write.variant.updated] else {
            return None;
        };
        let child = child.clone();
        let significant = |&index: &usize| !matches!(block[index], GoStatement::Line(_));
        let earlier: Vec<usize> = (0..position).filter(significant).collect();
        let mut updates = vec![];
        let mut cursor = earlier.len();
        while cursor > 0 {
            let index = earlier[cursor - 1];
            let GoStatement::Assign { targets, values } = &block[index] else { break };
            let updates_child = targets.len() == 1
                && matches!(&targets[0], GoExpression::Field { value, .. } if is_named(value, &child));
            if !updates_child || values.iter().any(|value| mentions_whole(value, &child)) {
                break;
            }
            updates.insert(0, index);
            cursor -= 1;
        }
        if cursor < 3 {
            return None;
        }
        let [read, declared, chosen] = earlier[cursor - 3..cursor] else { return None };
        let GoStatement::Define { names, values } = &block[read] else { return None };
        let ([scrutinee], [slot]) = (names.as_slice(), values.as_slice()) else { return None };
        if *slot != write.slot {
            return None;
        }
        if !matches!(&block[declared], GoStatement::Variable { name, value: None, .. } if *name == child)
        {
            return None;
        }
        let GoStatement::If { condition, then, otherwise } = &block[chosen] else { return None };
        let absent = GoExpression::Binary {
            operator: crate::syntax::GoBinaryOperator::Equal,
            left: Box::new(GoExpression::Identifier(scrutinee.clone())),
            right: Box::new(GoExpression::nil()),
        };
        if *condition != absent {
            return None;
        }
        let [GoStatement::Assign { targets: fresh_targets, values: fresh_values }] =
            then.as_slice()
        else {
            return None;
        };
        let [GoStatement::Assign { targets: kept_targets, values: kept_values }] =
            otherwise.as_slice()
        else {
            return None;
        };
        if !matches!(fresh_targets.as_slice(), [target] if is_named(target, &child))
            || !matches!(kept_targets.as_slice(), [target] if is_named(target, &child))
            || !matches!(kept_values.as_slice(), [kept] if is_pointee(kept, scrutinee))
        {
            return None;
        }
        let fresh = fresh_values[0].clone();
        if expression_mentions(&fresh, &child) || expression_mentions(&fresh, scrutinee) {
            return None;
        }
        let scrutinee = scrutinee.clone();
        let after_call = &mut block[position + 1..];
        if after_call
            .iter_mut()
            .any(|statement| mentions(statement, &child) || mentions(statement, &scrutinee))
        {
            return None;
        }
        let others = write.arguments.iter().enumerate().any(|(index, argument)| {
            index != write.variant.updated
                && (expression_mentions(argument, &child)
                    || expression_mentions(argument, &scrutinee))
        });
        if others {
            return None;
        }
        Some(PassedThrough { start: read, child, fresh, updates })
    }
}

fn mentions_whole(value: &GoExpression, name: &str) -> bool {
    let mut whole = WholeReads { name, found: false };
    let mut value = value.clone();
    whole.expression(&mut value);
    whole.found
}

struct WholeReads<'a> {
    name: &'a str,
    found: bool,
}

impl Walk for WholeReads<'_> {
    fn expression(&mut self, value: &mut GoExpression) {
        match value {
            GoExpression::Field { value: record, .. } if is_named(record, self.name) => {}
            GoExpression::Identifier(name) if name == self.name => self.found = true,
            _ => go_traversal::expression(self, value),
        }
    }
}

fn refreshed_through(
    updated: &GoExpression,
    cell: &str,
    variants: &FxHashMap<String, Variant>,
) -> Option<GoStatement> {
    let GoExpression::Call { function, arguments } = updated.unattributed() else { return None };
    let GoExpression::Identifier(callee) = function.unattributed() else { return None };
    let variant = variants.get(callee).filter(|variant| variant.through_pointer)?;
    if !is_named(&arguments[variant.updated], cell) {
        return None;
    }
    let others = arguments
        .iter()
        .enumerate()
        .any(|(index, argument)| index != variant.updated && expression_mentions(argument, cell));
    if others {
        return None;
    }
    let function = Box::new(GoExpression::Identifier(variant.name.clone()));
    Some(GoStatement::Expression(GoExpression::Call { function, arguments: arguments.clone() }))
}

fn present(cell: &str) -> GoExpression {
    GoExpression::Binary {
        operator: crate::syntax::GoBinaryOperator::NotEqual,
        left: Box::new(GoExpression::Identifier(cell.to_string())),
        right: Box::new(GoExpression::nil()),
    }
}

fn contains(value: &GoExpression, part: &GoExpression) -> bool {
    let mut found = false;
    let mut statement = GoStatement::Expression(value.clone());
    go_traversal::each_expression_in_statement(&mut statement, |expression| {
        found |= expression == part;
    });
    found
}

fn replace(value: &mut GoExpression, part: &GoExpression, by: &GoExpression) {
    let mut statement = GoStatement::Expression(value.clone());
    go_traversal::each_expression_in_statement(&mut statement, |expression| {
        if expression == part {
            *expression = by.clone();
        }
    });
    let GoStatement::Expression(replaced) = statement else { unreachable!("an expression") };
    *value = replaced;
}

fn read_through_pointers(declarations: &mut Vec<GoDeclaration>, holders: &FxHashSet<String>) {
    let taken = declarations.iter().filter_map(|declaration| declaration.name());
    let taken: FxHashSet<&str> = taken.collect();
    let mut readers: FxHashMap<String, Variant> = FxHashMap::default();
    for declaration in declarations.iter() {
        let GoDeclaration::Function { name, parameters, body, .. } = declaration else { continue };
        let mut positions = parameters.iter().enumerate().filter(|(_, (_, type_))| {
            matches!(type_, GoType::Named(parameter) if holders.contains(parameter))
        });
        let (Some((position, (parameter, _))), None) = (positions.next(), positions.next()) else {
            continue;
        };
        let name_of_variant = format!("{name}{BORROWED}");
        let variant = Variant { name: name_of_variant, updated: position, through_pointer: true };
        if taken.contains(variant.name.as_str()) || captures(body, parameter) {
            continue;
        }
        readers.insert(name.clone(), variant);
    }
    loop {
        let mut unread = vec![];
        for declaration in declarations.iter() {
            let GoDeclaration::Function { name, parameters, body, .. } = declaration else {
                continue;
            };
            let Some(variant) = readers.get(name) else { continue };
            let parameter = &parameters[variant.updated].0;
            let mut body = body.clone();
            let mut uses = BorrowedUses { name: parameter, readers: &readers, other: false };
            uses.block(&mut body);
            if uses.other {
                unread.push(name.clone());
            }
        }
        if unread.is_empty() {
            break;
        }
        for name in unread {
            readers.remove(&name);
        }
    }
    if readers.is_empty() {
        return;
    }
    let mut written = vec![];
    for declaration in declarations.iter() {
        let GoDeclaration::Function { name, parameters, body, result } = declaration else {
            continue;
        };
        let Some(variant) = readers.get(name) else { continue };
        let mut parameters = parameters.clone();
        let pointee = parameters[variant.updated].1.clone();
        parameters[variant.updated].1 = GoType::Pointer(Box::new(pointee));
        let pointer = parameters[variant.updated].0.clone();
        let declaration = GoDeclaration::Function {
            name: variant.name.clone(),
            parameters,
            result: result.clone(),
            body: body.clone(),
        };
        written.push((declaration, pointer));
    }
    let originals = declarations.iter_mut().map(|declaration| (declaration, None));
    let variants = written.iter_mut();
    let variants = variants.map(|(declaration, pointer)| (declaration, Some(pointer.as_str())));
    for (declaration, pointer) in originals.chain(variants) {
        if let GoDeclaration::Function { body, .. } = declaration {
            go_traversal::each_block(body, |block| read_cells_through_pointers(block, &readers));
            let mut passing = PassBorrowed { readers: &readers, pointer };
            passing.block(body);
        }
    }
    declarations.extend(written.into_iter().map(|(declaration, _)| declaration));
}

struct BorrowedUses<'a> {
    name: &'a str,
    readers: &'a FxHashMap<String, Variant>,
    other: bool,
}

impl Walk for BorrowedUses<'_> {
    fn statement(&mut self, statement: &mut GoStatement) {
        if let GoStatement::Assign { targets, .. } = statement
            && targets.iter().any(|target| is_rooted_at(target, self.name))
        {
            self.other = true;
        }
        go_traversal::statement(self, statement);
    }

    fn expression(&mut self, value: &mut GoExpression) {
        match value {
            GoExpression::Field { value: record, .. } if is_named(record, self.name) => {}
            GoExpression::Identifier(name) if name == self.name => self.other = true,
            GoExpression::Call { function, arguments }
                if let GoExpression::Identifier(callee) = function.unattributed()
                    && let Some(reader) = self.readers.get(callee) =>
            {
                for (position, argument) in arguments.iter_mut().enumerate() {
                    if position == reader.updated && is_named(argument, self.name) {
                        continue;
                    }
                    self.expression(argument);
                }
            }
            _ => go_traversal::expression(self, value),
        }
    }
}

struct PassBorrowed<'a> {
    readers: &'a FxHashMap<String, Variant>,
    pointer: Option<&'a str>,
}

impl Walk for PassBorrowed<'_> {
    fn expression(&mut self, value: &mut GoExpression) {
        go_traversal::expression(self, value);
        let GoExpression::Call { function, arguments } = value else { return };
        let GoExpression::Identifier(callee) = function.unattributed() else { return };
        let Some(reader) = self.readers.get(callee) else { return };
        let argument = &arguments[reader.updated];
        let borrowed = match argument {
            GoExpression::Identifier(name) if Some(name.as_str()) == self.pointer => {
                argument.clone()
            }
            GoExpression::Unary { operator: GoUnaryOperator::Dereference, operand } => {
                (**operand).clone()
            }
            GoExpression::Identifier(_) => GoExpression::Address(Box::new(argument.clone())),
            _ => return,
        };
        arguments[reader.updated] = borrowed;
        **function = GoExpression::Identifier(reader.name.clone());
    }
}

fn read_cells_through_pointers(block: &mut Vec<GoStatement>, readers: &FxHashMap<String, Variant>) {
    let mut position = 0;
    while position < block.len() {
        let Some((copy, pointer)) = dereferenced_copy(&block[position]) else {
            position += 1;
            continue;
        };
        let rest = &mut block[position + 1..];
        let mut uses = BorrowedUses { name: &copy, readers, other: false };
        rest.iter_mut().for_each(|statement| uses.statement(statement));
        let changes = rest
            .iter_mut()
            .any(|statement| writes_through_anything(statement) || writes(statement, &pointer));
        if uses.other || changes || captures(rest, &copy) {
            position += 1;
            continue;
        }
        block.remove(position);
        let read = pointee(&pointer);
        for statement in &mut block[position..] {
            go_traversal::each_expression_in_statement(statement, |expression| {
                if is_named(expression, &copy) {
                    *expression = read.clone();
                }
            });
        }
    }
}

fn dereferenced_copy(statement: &GoStatement) -> Option<(String, String)> {
    let GoStatement::Define { names, values } = statement else { return None };
    let ([copy], [GoExpression::Unary { operator: GoUnaryOperator::Dereference, operand }]) =
        (names.as_slice(), values.as_slice())
    else {
        return None;
    };
    let GoExpression::Identifier(pointer) = operand.as_ref() else { return None };
    Some((copy.clone(), pointer.clone()))
}

fn writes_through_anything(statement: &GoStatement) -> bool {
    let mut found = false;
    go_traversal::each_block(&mut vec![statement.clone()], |block| {
        for statement in block.iter() {
            match statement {
                GoStatement::Assign { targets, .. } => {
                    found |= !targets.iter().all(is_local);
                }
                GoStatement::Expression(_) => found = true,
                _ => {}
            }
        }
    });
    found
}

fn is_local(target: &GoExpression) -> bool {
    matches!(target, GoExpression::Identifier(_))
}
