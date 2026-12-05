use rustc_hash::{FxHashMap, FxHashSet};

use super::aliases::{is_named, mentions, target_root, writes};
use super::scalars::Structs;
use crate::go_traversal::{self, Walk};
use crate::syntax::{GoDeclaration, GoExpression, GoStatement, GoType, GoUnaryOperator};

const IN_PLACE: &str = "InPlace";

const BORROWED: &str = "Borrowed";

/// A function that returns an update of a struct it is given, called as `x = f(x)` in a
/// loop, writes the struct in place through a pointer instead: a struct holding a Go array,
/// or one too large for Go to keep in registers, would otherwise be copied in and out at
/// every step. A function that only reads a struct holding a Go array borrows it instead.
pub(super) fn update_structs_in_place(declarations: &mut Vec<GoDeclaration>, structs: &Structs) {
    let updated = updated_through_pointers(structs);
    if !updated.is_empty() {
        update_through_pointers(declarations, &updated);
    }
    let holders = fixed_array_holders(structs);
    if !holders.is_empty() {
        read_through_pointers(declarations, &holders);
    }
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

fn updated_through_pointers(structs: &Structs) -> FxHashSet<String> {
    let holders = fixed_array_holders(structs);
    let large =
        structs.iter().filter(|(_, fields)| struct_bytes(fields, structs, 0) >= LARGE_STRUCT_BYTES);
    holders.into_iter().chain(large.map(|(name, _)| name.clone())).collect()
}

fn fixed_array_holders(structs: &Structs) -> FxHashSet<String> {
    let holders = structs.iter().filter_map(|(name, fields)| {
        let holds = fields.iter().any(|(_, type_)| matches!(type_, GoType::Array(..)));
        holds.then(|| name.clone())
    });
    holders.collect()
}

/// The size from which copying a struct at every step of a loop costs more than writing it
/// through a pointer: four words, a slice and a counter.
const LARGE_STRUCT_BYTES: usize = 32;

fn struct_bytes(fields: &[(String, GoType)], structs: &Structs, depth: usize) -> usize {
    let bytes = fields.iter().map(|(_, type_)| type_bytes(type_, structs, depth));
    bytes.sum()
}

/// What a value of the type takes, counting every scalar as a word: alignment pads small
/// scalars next to wider fields to about that.
fn type_bytes(type_: &GoType, structs: &Structs, depth: usize) -> usize {
    const WORD: usize = 8;
    match type_ {
        GoType::EmptyStruct => 0,
        GoType::String | GoType::Any | GoType::Erased(_) => 2 * WORD,
        GoType::Slice(_) => 3 * WORD,
        GoType::Array(length, element) => length * type_bytes(element, structs, depth),
        GoType::Struct(fields) => {
            let fields = fields.iter().map(|field| type_bytes(&field.type_, structs, depth));
            fields.sum()
        }
        GoType::Named(name) if depth < 4 && structs.contains_key(name) => {
            struct_bytes(&structs[name], structs, depth + 1)
        }
        _ => WORD,
    }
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
    let mut declared = Declared(parameters.iter().map(|(name, _)| name.clone()).collect());
    declared.block(&mut body);
    go_traversal::each_block(&mut body, |block| merge_copies_of_copies(block, &declared.0));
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

/// `later := earlier` in a block that returns, where `earlier` is read only before `later`
/// first changes and is never changed itself, makes `later` another name for `earlier`: the
/// update `later` begins continues in `earlier`, which then holds what the copy would. That
/// leaves one copy of the pointee to take over, `earlier`, where each step of an update had
/// made its own.
fn merge_copies_of_copies(block: &mut Vec<GoStatement>, locals: &FxHashSet<String>) {
    if !significant(block, 0)
        .last()
        .is_some_and(|last| matches!(block[last], GoStatement::Return(_)))
    {
        return;
    }
    let mut position = 0;
    while position < block.len() {
        if !merge_copy_at(block, position, locals) {
            position += 1;
        }
    }
}

fn merge_copy_at(
    block: &mut Vec<GoStatement>,
    position: usize,
    locals: &FxHashSet<String>,
) -> bool {
    let GoStatement::Define { names, values } = &block[position] else { return false };
    let ([later], [GoExpression::Identifier(earlier)]) = (names.as_slice(), values.as_slice())
    else {
        return false;
    };
    // A package-level value, as a shared empty list, is no copy the update may continue in.
    if later == earlier || !locals.contains(earlier) {
        return false;
    }
    let (later, earlier) = (later.clone(), earlier.clone());
    let rest = &mut block[position + 1..];
    if rest.iter_mut().any(|statement| writes(statement, &earlier))
        || captures(rest, &later)
        || captures(rest, &earlier)
    {
        return false;
    }
    let first_change = rest.iter_mut().position(|statement| writes(statement, &later));
    let first_change = first_change.unwrap_or(rest.len());
    if rest[first_change..].iter_mut().any(|statement| mentions(statement, &earlier)) {
        return false;
    }
    for statement in rest.iter_mut() {
        rename(statement, &later, &earlier);
    }
    block.remove(position);
    true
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
    // Running off the end of the block leaves it too: a loop's step goes round again, a
    // branch goes on after it and a body returns, each reading the pointee as it was.
    match order.statements(&mut rest, Drift::default()) {
        Some(left) if left.is_none() || diverges(&rest) => {}
        _ => return false,
    }
    block.remove(position);
    let mut retarget = Through { pointer: &copy };
    for statement in &mut block[position..] {
        retarget.statement(statement);
        rename(statement, &copy, pointer);
    }
    true
}

/// Whether `copy := *pointer` may become `pointer` itself: every read of the pointee sees
/// what it would see of the original, and every way out stores the copy back or leaves it
/// as the pointee was.
struct TakeOver<'a> {
    copy: &'a str,
    pointer: &'a str,
    storing_back: &'a dyn Fn(&GoStatement) -> bool,
}

/// How far the copy has drifted from the pointee: the fields written into it, or anything.
#[derive(Clone, Default)]
struct Drift {
    fields: FxHashSet<String>,
    whole: bool,
}

impl Drift {
    fn is_none(&self) -> bool {
        !self.whole && self.fields.is_empty()
    }

    fn join(&mut self, other: Drift) {
        self.whole |= other.whole;
        self.fields.extend(other.fields);
    }

    /// Whether the value reads a part of the pointee that the copy has changed.
    fn read_by(&self, value: &GoExpression, pointer: &str) -> bool {
        if self.is_none() {
            return false;
        }
        self.changed(&FieldReads::of(value, pointer))
    }

    fn read_by_statement(&self, statement: &GoStatement, pointer: &str) -> bool {
        if self.is_none() {
            return false;
        }
        let mut reads = FieldReads { name: pointer, whole: false, fields: vec![] };
        reads.statement(&mut statement.clone());
        self.changed(&reads)
    }

    fn changed(&self, reads: &FieldReads<'_>) -> bool {
        let touched = reads.whole || !reads.fields.is_empty();
        let changed_field = reads.fields.iter().any(|field| self.fields.contains(field));
        (self.whole && touched) || reads.whole || changed_field
    }
}

impl TakeOver<'_> {
    fn statements(&self, statements: &mut [GoStatement], drift: Drift) -> Option<Drift> {
        let mut drift = drift;
        for statement in statements {
            drift = self.statement(statement, drift)?;
        }
        Some(drift)
    }

    fn statement(&self, statement: &mut GoStatement, drift: Drift) -> Option<Drift> {
        if (self.storing_back)(statement) {
            return Some(Drift::default());
        }
        if matches!(statement, GoStatement::Return(None)) {
            return drift.is_none().then(Drift::default);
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
            if tested.iter().any(|value| drift.read_by(value, self.pointer)) {
                return None;
            }
            let mut after = drift.clone();
            for branch in nested_blocks(statement) {
                after.join(self.statements(branch, drift.clone())?);
            }
            return Some(after);
        }
        if escapes(statement) && (!drift.is_none() || writes(statement, self.copy)) {
            return None;
        }
        if writes_through(statement, self.pointer) {
            return None;
        }
        let mut drift = drift;
        if let GoStatement::Assign { targets, values } = statement
            && let ([GoExpression::Field { value: record, name: field }], [value]) =
                (targets.as_slice(), values.as_slice())
            && is_named(record, self.copy)
        {
            if drift.read_by(value, self.pointer) {
                return None;
            }
            drift.fields.insert(field.clone());
            return Some(drift);
        }
        if drift.read_by_statement(statement, self.pointer) {
            return None;
        }
        if writes(statement, self.copy) {
            drift.whole = true;
        }
        Some(drift)
    }
}

/// Whether the statement can leave the block it stands in other than by running on to the
/// next statement: by `continue` or `break` to a loop around it, or by a `return` in a loop or
/// a type test that `TakeOver` does not look into.
fn escapes(statement: &GoStatement) -> bool {
    let leaves = |statement: &GoStatement| {
        matches!(
            statement,
            GoStatement::Return(_)
                | GoStatement::Continue
                | GoStatement::Break
                | GoStatement::BreakTo(_)
        )
    };
    let mut found = leaves(statement);
    go_traversal::each_block(&mut vec![statement.clone()], |block| {
        found |= block.iter().any(leaves);
    });
    found
}

/// Whether every way through the block ends in a `return`, so that none runs off its end.
fn diverges(block: &[GoStatement]) -> bool {
    match block.last() {
        Some(GoStatement::Return(_)) => true,
        Some(GoStatement::If { then, otherwise, .. }) => diverges(then) && diverges(otherwise),
        Some(GoStatement::Switch { cases, default: Some(default), .. }) => {
            cases.iter().all(|case| diverges(&case.body)) && diverges(&default.body)
        }
        _ => false,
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

/// `local = f(local)` becomes `fInPlace(&local)`, and so does `local = f(copy)` where `copy`
/// is `local` with some fields changed: `copy := local; copy.x = …` then writes into `local`.
///
/// The variant changes `local` while it runs, where `f` would have changed it only on
/// returning, so a local that a closure sees or whose address is taken elsewhere keeps the
/// call as it is: the closure could read it halfway.
fn call_variants_on_locals(body: &mut Vec<GoStatement>, variants: &FxHashMap<String, Variant>) {
    let shared = Shared::in_body(body);
    go_traversal::each_block(body, |block| {
        let mut position = 0;
        while position < block.len() {
            position = match VariantCall::at(block, position, variants, &shared) {
                Some(call) => call.in_place(block),
                None => position + 1,
            };
        }
    });
}

/// A call `local = f(…, passed, …)` of a function with a variant that writes in place.
struct VariantCall<'v> {
    variant: &'v Variant,
    arguments: Vec<GoExpression>,
    local: String,
    position: usize,
    /// Where `passed := local` is, and the updates of `passed` up to the call, when the call
    /// passes such a copy of `local`.
    copy: Option<(usize, Vec<usize>)>,
}

impl<'v> VariantCall<'v> {
    fn at(
        block: &mut [GoStatement],
        position: usize,
        variants: &'v FxHashMap<String, Variant>,
        shared: &Shared,
    ) -> Option<VariantCall<'v>> {
        let GoStatement::Assign { targets, values } = &block[position] else { return None };
        let ([GoExpression::Identifier(local)], [value]) = (targets.as_slice(), values.as_slice())
        else {
            return None;
        };
        let GoExpression::Call { function, arguments } = value.unattributed() else { return None };
        let GoExpression::Identifier(callee) = function.unattributed() else { return None };
        let variant = variants.get(callee).filter(|variant| !variant.through_pointer)?;
        let GoExpression::Identifier(passed) = &arguments[variant.updated] else { return None };
        let (local, passed, arguments) = (local.clone(), passed.clone(), arguments.clone());
        let others_mention = arguments.iter().enumerate().any(|(index, argument)| {
            index != variant.updated
                && (expression_mentions(argument, &local) || expression_mentions(argument, &passed))
        });
        if others_mention || shared.contains(&local) {
            return None;
        }
        let copy = if passed == local {
            None
        } else {
            if shared.contains(&passed)
                || block[position + 1..].iter_mut().any(|statement| mentions(statement, &passed))
            {
                return None;
            }
            Some(updated_copy(block, position, &local, &passed)?)
        };
        Some(VariantCall { variant, arguments, local, position, copy })
    }

    /// Rewrites the call and returns the position after it.
    fn in_place(self, block: &mut Vec<GoStatement>) -> usize {
        let mut arguments = self.arguments;
        let local = GoExpression::Identifier(self.local.clone());
        arguments[self.variant.updated] = GoExpression::Address(Box::new(local));
        let function = Box::new(GoExpression::Identifier(self.variant.name.clone()));
        block[self.position] = GoStatement::Expression(GoExpression::Call { function, arguments });
        let Some((defined, updates)) = self.copy else { return self.position + 1 };
        let GoStatement::Define { names, .. } = &block[defined] else {
            unreachable!("invariant violated: a copy is defined where it was found")
        };
        let passed = names[0].clone();
        for index in updates {
            rename(&mut block[index], &passed, &self.local);
        }
        block.remove(defined);
        self.position
    }
}

/// `passed := local` followed by nothing but updates of `passed`'s fields up to `call`, none
/// of which reads `local` whole or reads one of its fields after `passed` changed it.
fn updated_copy(
    block: &[GoStatement],
    call: usize,
    local: &str,
    passed: &str,
) -> Option<(usize, Vec<usize>)> {
    let mut updates = vec![];
    let mut cursor = call;
    let defined = loop {
        cursor = cursor.checked_sub(1)?;
        match &block[cursor] {
            GoStatement::Line(_) => {}
            GoStatement::Define { names, values } if matches!(names.as_slice(), [name] if name == passed) =>
            {
                let [source] = values.as_slice() else { return None };
                if !is_named(source, local) {
                    return None;
                }
                break cursor;
            }
            GoStatement::Assign { targets, values } => {
                let [GoExpression::Field { value: record, .. }] = targets.as_slice() else {
                    return None;
                };
                if !is_named(record, passed) || values.len() != 1 {
                    return None;
                }
                updates.push(cursor);
            }
            _ => return None,
        }
    };
    updates.reverse();
    let mut written: Vec<&str> = vec![];
    for &index in &updates {
        let GoStatement::Assign { targets, values } = &block[index] else { return None };
        let [GoExpression::Field { name: field, .. }] = targets.as_slice() else { return None };
        let of_passed = FieldReads::of(&values[0], passed);
        let of_local = FieldReads::of(&values[0], local);
        if of_passed.whole || of_local.whole {
            return None;
        }
        if of_local.fields.iter().any(|read| written.contains(&read.as_str())) {
            return None;
        }
        written.push(field);
    }
    Some((defined, updates))
}

/// The fields of a local an expression reads, and whether it reads the local whole.
struct FieldReads<'a> {
    name: &'a str,
    whole: bool,
    fields: Vec<String>,
}

impl<'a> FieldReads<'a> {
    fn of(value: &GoExpression, name: &'a str) -> FieldReads<'a> {
        let mut reads = FieldReads { name, whole: false, fields: vec![] };
        reads.expression(&mut value.clone());
        reads
    }
}

impl Walk for FieldReads<'_> {
    fn expression(&mut self, value: &mut GoExpression) {
        match value {
            GoExpression::Field { value: record, name } if is_named(record, self.name) => {
                self.fields.push(name.clone());
            }
            GoExpression::Identifier(name) if name == self.name => self.whole = true,
            GoExpression::Function { .. } if expression_mentions(value, self.name) => {
                self.whole = true;
            }
            _ => go_traversal::expression(self, value),
        }
    }
}

/// The locals of a body that a closure mentions or whose address is taken.
struct Shared {
    names: FxHashSet<String>,
}

impl Shared {
    fn in_body(body: &[GoStatement]) -> Shared {
        let mut shared = Shared { names: FxHashSet::default() };
        let mut body = body.to_vec();
        shared.block(&mut body);
        shared
    }

    fn contains(&self, name: &str) -> bool {
        self.names.contains(name)
    }
}

impl Walk for Shared {
    fn expression(&mut self, value: &mut GoExpression) {
        match value {
            GoExpression::Function { body, .. } => {
                let mut names = Names::default();
                names.block(body);
                self.names.extend(names.0);
            }
            GoExpression::Address(inner) => {
                if let Some(root) = target_root(inner) {
                    self.names.insert(root.to_string());
                }
                go_traversal::expression(self, value);
            }
            _ => go_traversal::expression(self, value),
        }
    }
}

/// The names a function's parameters and statements declare.
struct Declared(FxHashSet<String>);

impl Walk for Declared {
    fn statement(&mut self, statement: &mut GoStatement) {
        match statement {
            GoStatement::Define { names, .. } => self.0.extend(names.iter().cloned()),
            GoStatement::Variable { name, .. } => {
                self.0.insert(name.clone());
            }
            GoStatement::Range { index, element, .. } => {
                self.0.extend(index.iter().cloned());
                self.0.insert(element.clone());
            }
            _ => {}
        }
        go_traversal::statement(self, statement);
    }
}

#[derive(Default)]
struct Names(FxHashSet<String>);

impl Walk for Names {
    fn expression(&mut self, value: &mut GoExpression) {
        if let GoExpression::Identifier(name) = value {
            self.0.insert(name.clone());
        }
        go_traversal::expression(self, value);
    }

    fn statement(&mut self, statement: &mut GoStatement) {
        match statement {
            GoStatement::Define { names, .. } => self.0.extend(names.iter().cloned()),
            GoStatement::Variable { name, .. } => {
                self.0.insert(name.clone());
            }
            _ => {}
        }
        go_traversal::statement(self, statement);
    }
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

#[cfg(test)]
mod tests;
