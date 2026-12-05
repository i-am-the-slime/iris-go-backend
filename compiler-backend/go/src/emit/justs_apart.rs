//! A function that returns a Maybe of a record returns the record and whether there is one to the
//! callers that only test the Maybe and read the record.
//!
//! A Maybe of a record is a pointer to it, so `Data.Map.lookup` boxes the value it finds on every
//! hit, although its caller only asks whether there was one and reads it:
//!
//! ```go
//! keyframe := LookupGo(id, keyframes)
//! if keyframe != nil {
//!     nodes = keyframe.Nodes
//! }
//! ```
//!
//! A local that keeps such a call's result, is never given another value and is only tested for
//! `nil` and read through, keeps the results of a variant of the function instead, which returns
//! the record by value and whether there is one, and allocates nothing:
//!
//! ```go
//! keyframeValue, keyframeFound := LookupGoFound(id, keyframes)
//! if keyframeFound {
//!     nodes = keyframeValue.Nodes
//! }
//! ```
//!
//! The variant returns `nil` as `R{}, false`, a `Just` of a record or the address of one as the
//! record and `true`, a call of another such function as the results of that function's variant,
//! and any other Maybe as what it points to, if anything. The function itself stays for the callers
//! that use its result whole.

use rayon::prelude::*;
use rustc_hash::{FxHashMap, FxHashSet};

use super::builders::Worker;
use super::carried_maybes::Justs;
use super::scalars::fresh;
use crate::go_traversal::{self, Walk};
use crate::naming::numbered;
use crate::syntax::{
    GoBinaryOperator, GoDeclaration, GoExpression, GoStatement, GoType, GoUnaryOperator,
};

/// A function whose result is a Maybe of a record: the name of its variant and the record's type.
struct Returning {
    variant: String,
    record: GoType,
}

type Returnings = FxHashMap<String, Returning>;

/// Calls the variants where callers only test and read the result, adds the variants that are
/// called, and returns them with the functions they are variants of.
pub(super) fn return_justs_apart(
    declarations: &mut Vec<GoDeclaration>,
    justs: &Justs,
    taken: &dyn Fn(&str) -> bool,
) -> Vec<Worker> {
    let returnings = returnings(declarations, justs, taken);
    if returnings.is_empty() {
        return vec![];
    }
    let called: Vec<FxHashSet<String>> = declarations
        .par_iter_mut()
        .map(|declaration| call_variants_in(declaration, &returnings))
        .collect();
    let called: FxHashSet<String> = called.into_iter().flatten().collect();
    if called.is_empty() {
        return vec![];
    }
    add_variants(declarations, called, &returnings, justs)
}

/// Every function whose result is a pointer to a record that a `Just` boxes, by name.
fn returnings(
    declarations: &[GoDeclaration],
    justs: &Justs,
    taken: &dyn Fn(&str) -> bool,
) -> Returnings {
    let records = justs.values().filter_map(|record| match record {
        GoType::Named(name) => Some(name.as_str()),
        _ => None,
    });
    let records: FxHashSet<&str> = records.collect();
    let mut chosen = FxHashSet::default();
    let mut returnings = Returnings::default();
    for declaration in declarations {
        let GoDeclaration::Function { name, result: Some(GoType::Pointer(record)), .. } =
            declaration
        else {
            continue;
        };
        let GoType::Named(record_name) = record.as_ref() else { continue };
        if !records.contains(record_name.as_str()) {
            continue;
        }
        let variant =
            numbered(&format!("{name}Found"), |name| taken(name) || chosen.contains(name));
        chosen.insert(variant.clone());
        returnings.insert(name.clone(), Returning { variant, record: record.as_ref().clone() });
    }
    returnings
}

/// Makes the locals of one declaration that only test and read a returned Maybe keep the results
/// of the function's variant, and returns the functions whose variants it calls.
fn call_variants_in(declaration: &mut GoDeclaration, returnings: &Returnings) -> FxHashSet<String> {
    let mut called = FxHashSet::default();
    if !matches!(declaration, GoDeclaration::Function { .. }) || !calls_any(declaration, returnings)
    {
        return called;
    }
    let mut names = declaration.all_names();
    go_traversal::each_block_in_declaration(declaration, |block| {
        for position in 0..block.len() {
            let Some((local, function)) = kept_call(&block[position], returnings) else {
                continue;
            };
            let (before, rest) = block.split_at_mut(position + 1);
            let mut census = Census { local: &local, tested: false, read: false, refused: false };
            rest.iter_mut().for_each(|statement| census.statement(statement));
            if census.refused || !census.tested && !census.read {
                continue;
            }
            let found = if census.tested { fresh(&local, "Found", &mut names) } else { "_".into() };
            let value = if census.read { fresh(&local, "Value", &mut names) } else { "_".into() };
            let variant = &returnings[&function].variant;
            before[position] = defined_apart(&before[position], variant, [&value, &found]);
            let mut reads = Reads { local: &local, found: &found, value: &value };
            rest.iter_mut().for_each(|statement| reads.statement(statement));
            called.insert(function);
        }
    });
    called
}

fn calls_any(declaration: &mut GoDeclaration, returnings: &Returnings) -> bool {
    let mut calls = false;
    go_traversal::each_expression_in_declaration(declaration, |expression| {
        calls |= called_returning(expression, returnings).is_some();
    });
    calls
}

/// The function a call of a returning function calls.
fn called_returning<'a>(value: &'a GoExpression, returnings: &Returnings) -> Option<&'a str> {
    let GoExpression::Call { function, .. } = value.unattributed() else { return None };
    let GoExpression::Identifier(name) = function.unattributed() else { return None };
    returnings.contains_key(name).then_some(name.as_str())
}

/// The local a statement defines as the result of a call of a returning function, and the function.
fn kept_call(statement: &GoStatement, returnings: &Returnings) -> Option<(String, String)> {
    let (local, value) = match statement {
        GoStatement::Define { names, values } => match (names.as_slice(), values.as_slice()) {
            ([local], [value]) => (local, value),
            _ => return None,
        },
        GoStatement::Variable { name, value: Some(value), .. } => (name, value),
        _ => return None,
    };
    let function = called_returning(value, returnings)?;
    (local != "_").then(|| (local.clone(), function.to_string()))
}

/// `value, found := FVariant(arguments)` for the definition of a local by `F(arguments)`.
fn defined_apart(definition: &GoStatement, variant: &str, names: [&str; 2]) -> GoStatement {
    let value = match definition {
        GoStatement::Define { values, .. } => &values[0],
        GoStatement::Variable { value: Some(value), .. } => value,
        _ => unreachable!("invariant violated: a kept call is a definition"),
    };
    let mut value = value.clone();
    renamed_call(&mut value, variant);
    GoStatement::Define { names: names.map(str::to_string).to_vec(), values: vec![value] }
}

fn renamed_call(value: &mut GoExpression, variant: &str) {
    match value {
        GoExpression::Attributed { value, .. } => renamed_call(value, variant),
        GoExpression::Call { function, .. } => renamed_function(function, variant),
        _ => unreachable!("invariant violated: a kept call is a call"),
    }
}

fn renamed_function(function: &mut GoExpression, variant: &str) {
    match function {
        GoExpression::Attributed { value, .. } => renamed_function(value, variant),
        function => *function = GoExpression::Identifier(variant.to_string()),
    }
}

/// How the code after a local's definition uses it: whether it only tests it for `nil` and reads
/// through it, and never binds its name again, assigns it or mentions it in a function literal.
struct Census<'a> {
    local: &'a str,
    tested: bool,
    read: bool,
    refused: bool,
}

impl Census<'_> {
    fn binds(&mut self, name: &str) {
        self.refused |= name == self.local;
    }
}

impl Walk for Census<'_> {
    fn statement(&mut self, statement: &mut GoStatement) {
        if self.refused {
            return;
        }
        match statement {
            GoStatement::Define { names, .. } => names.iter().for_each(|name| self.binds(name)),
            GoStatement::Variable { name, .. } | GoStatement::IfAssert { name, .. } => {
                self.binds(&name.clone())
            }
            GoStatement::Range { index, element, .. } => {
                index.clone().iter().for_each(|index| self.binds(index));
                self.binds(&element.clone());
            }
            GoStatement::Counting { variable, .. } | GoStatement::CountingDown { variable, .. } => {
                self.binds(&variable.clone())
            }
            GoStatement::Assign { targets, .. } => {
                self.refused |= targets.iter_mut().any(|target| mentions(target, self.local));
            }
            _ => {}
        }
        go_traversal::statement(self, statement);
    }

    fn expression(&mut self, value: &mut GoExpression) {
        match value {
            GoExpression::Binary { operator, left, right }
                if is_named(left, self.local) || is_named(right, self.local) =>
            {
                let tested =
                    matches!(operator, GoBinaryOperator::Equal | GoBinaryOperator::NotEqual)
                        && (left.unattributed().is_nil() || right.unattributed().is_nil());
                self.tested |= tested;
                self.refused |= !tested;
            }
            GoExpression::Unary { operator: GoUnaryOperator::Dereference, operand }
                if is_named(operand, self.local) =>
            {
                self.read = true
            }
            GoExpression::Field { value, .. } if is_named(value, self.local) => self.read = true,
            GoExpression::Identifier(name) if name == self.local => self.refused = true,
            GoExpression::Function { .. } => self.refused |= mentions(value, self.local),
            _ => go_traversal::expression(self, value),
        }
    }
}

/// Tests of a local for `nil` become tests of `found`, and reads through it reads of `value`.
struct Reads<'a> {
    local: &'a str,
    found: &'a str,
    value: &'a str,
}

impl Walk for Reads<'_> {
    fn expression(&mut self, value: &mut GoExpression) {
        match value {
            GoExpression::Binary { operator, left, right }
                if is_named(left, self.local) || is_named(right, self.local) =>
            {
                let found = identifier(self.found);
                *value = match operator {
                    GoBinaryOperator::NotEqual => found,
                    _ => GoExpression::Unary {
                        operator: GoUnaryOperator::Not,
                        operand: Box::new(found),
                    },
                };
            }
            GoExpression::Unary { operator: GoUnaryOperator::Dereference, operand }
                if is_named(operand, self.local) =>
            {
                *value = identifier(self.value);
            }
            GoExpression::Field { value: base, .. } if is_named(base, self.local) => {
                **base = identifier(self.value);
            }
            _ => go_traversal::expression(self, value),
        }
    }
}

/// Adds the variant of every function called, and of every function a variant's `return` calls,
/// each after its function.
fn add_variants(
    declarations: &mut Vec<GoDeclaration>,
    called: FxHashSet<String>,
    returnings: &Returnings,
    justs: &Justs,
) -> Vec<Worker> {
    let positions: FxHashMap<String, usize> = declarations
        .iter()
        .enumerate()
        .filter_map(|(position, declaration)| match declaration {
            GoDeclaration::Function { name, .. } if returnings.contains_key(name) => {
                Some((name.clone(), position))
            }
            _ => None,
        })
        .collect();
    let mut pending: Vec<String> = called.into_iter().collect();
    let mut variants: FxHashMap<usize, GoDeclaration> = FxHashMap::default();
    while let Some(function) = pending.pop() {
        let position = positions[&function];
        if variants.contains_key(&position) {
            continue;
        }
        let variant = variant_of(&mut declarations[position], returnings, justs, &mut pending);
        variants.insert(position, variant);
    }
    let mut workers = vec![];
    let mut added = Vec::with_capacity(declarations.len() + variants.len());
    for (position, declaration) in std::mem::take(declarations).into_iter().enumerate() {
        let variant = variants.remove(&position);
        if let (Some(variant), GoDeclaration::Function { name, .. }) = (&variant, &declaration) {
            let name = name.clone();
            workers.push(Worker { name: variant.name().unwrap_or_default().into(), builder: name });
        }
        added.push(declaration);
        added.extend(variant);
    }
    *declarations = added;
    workers
}

/// The variant of a function: its body, returning the record and whether there is one.
fn variant_of(
    declaration: &mut GoDeclaration,
    returnings: &Returnings,
    justs: &Justs,
    pending: &mut Vec<String>,
) -> GoDeclaration {
    let mut names = declaration.all_names();
    let GoDeclaration::Function { name, parameters, body, .. } = declaration else {
        unreachable!("invariant violated: a returning function is a function")
    };
    let returning = &returnings[name.as_str()];
    let mut body = body.clone();
    let mut returns =
        Returns { record: &returning.record, returnings, justs, names: &mut names, pending };
    returns.block(&mut body);
    GoDeclaration::Function {
        name: returning.variant.clone(),
        parameters: parameters.clone(),
        result: Some(GoType::Results(vec![returning.record.clone(), GoType::Bool])),
        body,
    }
}

/// The `return`s of a variant's body, outside function literals, return the record and whether
/// there is one.
struct Returns<'a> {
    record: &'a GoType,
    returnings: &'a Returnings,
    justs: &'a Justs,
    names: &'a mut FxHashSet<String>,
    pending: &'a mut Vec<String>,
}

impl Returns<'_> {
    fn returned(&mut self, value: GoExpression) -> Vec<GoStatement> {
        let unattributed = value.unattributed();
        if unattributed.is_nil() {
            return vec![self.nothing()];
        }
        match unattributed {
            GoExpression::Call { function, arguments } if arguments.len() == 1 => {
                if let GoExpression::Identifier(just) = function.unattributed()
                    && self.justs.get(just) == Some(self.record)
                {
                    return vec![found(arguments[0].clone())];
                }
            }
            GoExpression::Address(record) => return vec![found(record.as_ref().clone())],
            _ => {}
        }
        if let Some(function) = called_returning(&value, self.returnings)
            && self.returnings[function].record == *self.record
        {
            let variant = self.returnings[function].variant.clone();
            self.pending.push(function.to_string());
            let mut value = value;
            renamed_call(&mut value, &variant);
            return vec![GoStatement::Return(Some(value))];
        }
        let (maybe, held) = match unattributed {
            GoExpression::Identifier(name) => (name.clone(), None),
            _ => {
                let held = fresh("returned", "Maybe", self.names);
                let definition =
                    GoStatement::Define { names: vec![held.clone()], values: vec![value] };
                (held, Some(definition))
            }
        };
        let absent = GoExpression::Binary {
            operator: GoBinaryOperator::Equal,
            left: Box::new(identifier(&maybe)),
            right: Box::new(GoExpression::nil()),
        };
        let pointed = GoExpression::Unary {
            operator: GoUnaryOperator::Dereference,
            operand: Box::new(identifier(&maybe)),
        };
        let mut statements: Vec<GoStatement> = held.into_iter().collect();
        statements.push(GoStatement::If {
            condition: absent,
            then: vec![self.nothing()],
            otherwise: vec![],
        });
        statements.push(found(pointed));
        statements
    }

    fn nothing(&self) -> GoStatement {
        let zero = GoExpression::Composite { type_: self.record.clone(), fields: vec![] };
        GoStatement::Return(Some(GoExpression::Results(vec![zero, GoExpression::Boolean(false)])))
    }
}

fn found(record: GoExpression) -> GoStatement {
    GoStatement::Return(Some(GoExpression::Results(vec![record, GoExpression::Boolean(true)])))
}

impl Walk for Returns<'_> {
    fn expression(&mut self, _: &mut GoExpression) {}

    fn block(&mut self, body: &mut Vec<GoStatement>) {
        for statement in std::mem::take(body) {
            match statement {
                GoStatement::Return(Some(value)) => body.extend(self.returned(value)),
                mut statement => {
                    go_traversal::statement(self, &mut statement);
                    body.push(statement);
                }
            }
        }
    }
}

fn mentions(value: &mut GoExpression, name: &str) -> bool {
    let mut mentioned = false;
    go_traversal::each_expression_in_statement(
        &mut GoStatement::Expression(value.clone()),
        |expression| {
            mentioned |= matches!(expression, GoExpression::Identifier(found) if found == name);
        },
    );
    mentioned
}

fn is_named(value: &GoExpression, name: &str) -> bool {
    matches!(value.unattributed(), GoExpression::Identifier(identifier) if identifier == name)
}

fn identifier(name: &str) -> GoExpression {
    GoExpression::Identifier(name.to_string())
}
