//! A Maybe of a record that a local carries lives as whether it is a `Just` and the record.
//!
//! A Maybe of a record is a pointer to it, so every `Just` a local is given allocates a cell: a
//! `minimumBy` over a loop's candidates, a fold or a tail loop carrying its best so far, writes
//! `best = maybe.JustChoice(choice)` once per iteration. When the local is only tested for
//! `nil`, dereferenced and given `Just`s, `nil` or other Maybes, it becomes two locals:
//!
//! ```go
//! var bestFound bool
//! var bestValue shared.Choice
//! for … {
//!     if !bestFound || choice.Cost < bestValue.Cost {
//!         bestValue, bestFound = choice, true
//!     }
//! }
//! ```
//!
//! A use of the Maybe whole, as a value returned or stored, builds the cell from the two where
//! it is used. That is only done where it runs no more often than the local is defined, or where
//! it returns, so the cell is never built more often than it was, and a local used whole is only
//! carried apart when it is given `Just`s in a loop inside its definition's, as a fold's
//! accumulator is, so that fewer cells are built. A local stays a pointer when a
//! closure mentions it, its address is taken, it is compared with another pointer, or what it
//! points to is written.

use rayon::prelude::*;
use rustc_hash::{FxHashMap, FxHashSet};

use super::conditions::is_pure;
use super::scalars::fresh;
use crate::go_traversal::{self, Walk};
use crate::syntax::{
    GoBinaryOperator, GoDeclaration, GoExpression, GoStatement, GoType, GoUnaryOperator,
};

/// The function building each Maybe of a record that is a pointer, with the record's type.
pub(super) type Justs = FxHashMap<String, GoType>;

pub(super) fn carry_maybes_apart(declarations: &mut [GoDeclaration], justs: &Justs) {
    if justs.is_empty() {
        return;
    }
    declarations.par_iter_mut().for_each(|declaration| {
        let mut names = declaration.all_names();
        if let GoDeclaration::Function { parameters, body, .. } = declaration {
            carry_apart_in(parameters, body, justs, &mut names);
        }
    });
}

/// Carries apart the Maybes of one function's body, and of the function literals in it.
fn carry_apart_in(
    parameters: &[(String, GoType)],
    body: &mut Vec<GoStatement>,
    justs: &Justs,
    names: &mut FxHashSet<String>,
) {
    let mut literals = Literals { justs, names };
    literals.block(body);
    let mut seen = FxHashSet::default();
    while let Some(carried) = next_carried(parameters, body, justs, &mut seen) {
        // The cells built for whole uses are given `Just`s too, and stay as they are.
        let known = names.clone();
        carried.apply(body, names);
        seen.extend(names.difference(&known).cloned());
    }
}

/// A local to carry apart: the Maybe it holds, and whether it is a parameter.
struct Carried {
    local: String,
    just: String,
    payload: GoType,
    parameter: bool,
}

fn next_carried(
    parameters: &[(String, GoType)],
    body: &mut Vec<GoStatement>,
    justs: &Justs,
    seen: &mut FxHashSet<String>,
) -> Option<Carried> {
    let mut given = GivenJusts { justs, given: vec![] };
    given.block(body);
    // Last written first: a local given another's Maybe is carried apart before the other, which
    // is then only tested and read and so carried apart too.
    for (local, just) in given.given.into_iter().rev() {
        if !seen.insert(local.clone()) {
            continue;
        }
        let payload = justs[&just].clone();
        let parameter = parameters.iter().find(|(name, _)| *name == local);
        if parameter.is_some_and(|(_, type_)| *type_ != pointer_to(&payload)) {
            continue;
        }
        let mut census = Census::new(&local, &just, parameter.is_some());
        census.block(body);
        if census.carries_apart() {
            return Some(Carried { local, just, payload, parameter: parameter.is_some() });
        }
    }
    None
}

/// The locals given a `Just` of a record, with the function that builds it, in order of first
/// writing.
struct GivenJusts<'a> {
    justs: &'a Justs,
    given: Vec<(String, String)>,
}

impl GivenJusts<'_> {
    fn note(&mut self, local: &str, value: &GoExpression) {
        let Some(just) = just_of(value, self.justs) else { return };
        if !self.given.iter().any(|(known, _)| known == local) {
            self.given.push((local.to_string(), just.to_string()));
        }
    }
}

impl Walk for GivenJusts<'_> {
    fn statement(&mut self, statement: &mut GoStatement) {
        match statement {
            GoStatement::Define { names, values } if names.len() == values.len() => {
                names.iter().zip(values.iter()).for_each(|(name, value)| self.note(name, value));
            }
            GoStatement::Variable { name, value: Some(value), .. } => self.note(name, value),
            GoStatement::Assign { targets, values } if targets.len() == values.len() => {
                for (target, value) in targets.iter().zip(values.iter()) {
                    if let GoExpression::Identifier(name) = target.unattributed() {
                        self.note(name, value);
                    }
                }
            }
            _ => {}
        }
        go_traversal::statement(self, statement);
    }

    fn expression(&mut self, value: &mut GoExpression) {
        if !matches!(value, GoExpression::Function { .. }) {
            go_traversal::expression(self, value);
        }
    }
}

/// Carries apart the Maybes of the function literals in a body, each in its own scope.
struct Literals<'a> {
    justs: &'a Justs,
    names: &'a mut FxHashSet<String>,
}

impl Walk for Literals<'_> {
    fn expression(&mut self, value: &mut GoExpression) {
        match value {
            GoExpression::Function { parameters, body, .. } => {
                carry_apart_in(parameters, body, self.justs, self.names);
            }
            _ => go_traversal::expression(self, value),
        }
    }
}

/// What a local is given.
enum Given {
    Just,
    Nothing,
    Itself,
    Maybe,
}

fn given(value: &GoExpression, local: &str, just: &str) -> Given {
    match value.unattributed() {
        GoExpression::Call { function, arguments }
            if arguments.len() == 1 && is_named(function, just) =>
        {
            Given::Just
        }
        nil if nil.is_nil() => Given::Nothing,
        GoExpression::Identifier(name) if name == local => Given::Itself,
        _ => Given::Maybe,
    }
}

fn just_of<'a>(value: &GoExpression, justs: &'a Justs) -> Option<&'a str> {
    let GoExpression::Call { function, arguments } = value.unattributed() else { return None };
    let GoExpression::Identifier(name) = function.unattributed() else { return None };
    let (just, _) = justs.get_key_value(name)?;
    (arguments.len() == 1).then_some(just.as_str())
}

/// How a local is used, and whether every use can read the two locals instead.
struct Census<'a> {
    local: &'a str,
    just: &'a str,
    /// How many loops enclose the code visited, and the local's definition.
    depth: usize,
    defined_at: Option<usize>,
    justs_given: usize,
    /// Whether a `Just` is given more often than the local is defined, in a loop inside its
    /// definition's.
    justs_repeated: bool,
    wholes: usize,
    refused: bool,
}

impl<'a> Census<'a> {
    fn new(local: &'a str, just: &'a str, parameter: bool) -> Census<'a> {
        let defined_at = parameter.then_some(0);
        Census {
            local,
            just,
            depth: 0,
            defined_at,
            justs_given: 0,
            justs_repeated: false,
            wholes: 0,
            refused: false,
        }
    }

    /// Whether carrying the local apart leaves out cells: those of its `Just`s when it is never
    /// used whole, or those of the `Just`s given in a loop when it is used whole outside it.
    fn carries_apart(&self) -> bool {
        let saves = self.wholes == 0 || self.justs_repeated;
        !self.refused && self.defined_at.is_some() && self.justs_given > 0 && saves
    }

    /// Whether a whole use here builds the cell no more often than the local is defined.
    fn whole_allowed(&self) -> bool {
        self.defined_at == Some(self.depth)
    }

    fn uses(&mut self, value: &mut GoExpression, whole_allowed: bool) {
        let mut uses = Uses { local: self.local, wholes: 0, refused: false };
        uses.expression(value);
        self.wholes += uses.wholes;
        self.refused |= uses.refused || uses.wholes > 0 && !whole_allowed;
    }

    fn uses_here(&mut self, value: &mut GoExpression) {
        let allowed = self.whole_allowed();
        self.uses(value, allowed);
    }

    fn defines(&mut self, value: Option<&mut GoExpression>) {
        if self.defined_at.is_some() {
            self.refused = true;
        }
        self.defined_at = Some(self.depth);
        if let Some(value) = value {
            self.given(value, true);
        }
    }

    fn given(&mut self, value: &mut GoExpression, alone: bool) {
        match given(value, self.local, self.just) {
            Given::Just => {
                self.justs_given += 1;
                self.justs_repeated |= self.defined_at.is_some_and(|defined| self.depth > defined);
                let GoExpression::Call { arguments, .. } = unattributed_mut(value) else {
                    unreachable!("invariant violated: a Just is a call")
                };
                self.uses_here(&mut arguments[0]);
            }
            Given::Nothing | Given::Itself => {}
            Given::Maybe => {
                self.refused |= !alone && !is_pure(value.unattributed());
                self.uses_here(value);
            }
        }
    }

    fn binds(&mut self, name: &str) {
        self.refused |= name == self.local;
    }

    fn looped(&mut self, body: &mut Vec<GoStatement>) {
        self.depth += 1;
        self.block(body);
        self.depth -= 1;
    }
}

impl Walk for Census<'_> {
    fn statement(&mut self, statement: &mut GoStatement) {
        match statement {
            GoStatement::Define { names, values }
                if names.iter().any(|name| name == self.local) =>
            {
                if names.len() != 1 || values.len() != 1 {
                    self.refused = true;
                    return;
                }
                self.defines(values.first_mut());
            }
            GoStatement::Variable { name, value, .. } if name == self.local => {
                self.defines(value.as_mut());
            }
            GoStatement::Assign { targets, values } => {
                let alone = targets.len() == 1;
                if targets.len() != values.len() {
                    self.refused |= targets.iter_mut().any(|target| mentions(target, self.local));
                    values.iter_mut().for_each(|value| self.uses_here(value));
                    return;
                }
                for (target, value) in targets.iter_mut().zip(values.iter_mut()) {
                    if is_named(target, self.local) {
                        self.given(value, alone);
                    } else {
                        self.refused |= mentions(target, self.local);
                        self.uses_here(value);
                    }
                }
            }
            GoStatement::Define { values, .. } => {
                values.iter_mut().for_each(|value| self.uses_here(value));
            }
            GoStatement::Variable { value: Some(value), .. } | GoStatement::Expression(value) => {
                self.uses_here(value);
            }
            GoStatement::Return(Some(value)) => self.uses(value, true),
            GoStatement::Defer(value) => self.refused |= mentions(value, self.local),
            GoStatement::If { condition, then, otherwise } => {
                self.uses_here(condition);
                self.block(then);
                self.block(otherwise);
            }
            GoStatement::Switch { value, cases, default } => {
                if let Some(value) = value {
                    self.uses_here(value);
                }
                for case in cases {
                    case.values.iter_mut().for_each(|value| self.uses(value, false));
                    self.block(&mut case.body);
                }
                if let Some(default) = default {
                    default.covers.iter_mut().for_each(|value| self.uses(value, false));
                    self.block(&mut default.body);
                }
            }
            GoStatement::IfAssert { name, value, then, .. } => {
                self.binds(&name.clone());
                self.uses_here(value);
                self.block(then);
            }
            GoStatement::Range { index, element, iterable, body } => {
                index.clone().iter().for_each(|index| self.binds(index));
                self.binds(&element.clone());
                self.uses_here(iterable);
                self.looped(body);
            }
            GoStatement::Counting { variable, start, end, body } => {
                self.binds(&variable.clone());
                self.uses_here(start);
                self.uses(end, false);
                self.looped(body);
            }
            GoStatement::CountingDown { variable, start, body } => {
                self.binds(&variable.clone());
                self.uses_here(start);
                self.looped(body);
            }
            GoStatement::Loop(body) | GoStatement::LabeledLoop { body, .. } => self.looped(body),
            GoStatement::Variable { value: None, .. }
            | GoStatement::Return(None)
            | GoStatement::Continue
            | GoStatement::Break
            | GoStatement::BreakTo(_)
            | GoStatement::Line(_) => {}
        }
    }
}

/// The uses of a local in an expression: tests for `nil` and reads of what it points to are
/// fine, a use of it whole is counted, and anything else refuses it.
struct Uses<'a> {
    local: &'a str,
    wholes: usize,
    refused: bool,
}

impl Walk for Uses<'_> {
    fn expression(&mut self, value: &mut GoExpression) {
        match value {
            GoExpression::Binary { operator, left, right }
                if is_named(left, self.local) || is_named(right, self.local) =>
            {
                let tested =
                    matches!(operator, GoBinaryOperator::Equal | GoBinaryOperator::NotEqual)
                        && (left.unattributed().is_nil() || right.unattributed().is_nil());
                self.refused |= !tested;
            }
            GoExpression::Unary { operator: GoUnaryOperator::Dereference, operand }
                if is_named(operand, self.local) => {}
            GoExpression::Field { value, .. } if is_named(value, self.local) => {}
            GoExpression::Identifier(name) if name == self.local => self.wholes += 1,
            GoExpression::Address(_) | GoExpression::Function { .. } => {
                self.refused |= mentions(value, self.local);
            }
            _ => go_traversal::expression(self, value),
        }
    }
}

impl Carried {
    fn apply(&self, body: &mut Vec<GoStatement>, names: &mut FxHashSet<String>) {
        let found = fresh(&self.local, "Found", names);
        let value = fresh(&self.local, "Value", names);
        let mut rewrite = Rewrite { carried: self, found, value, names, built: None };
        rewrite.block(body);
        if self.parameter {
            let prelude = rewrite.unpacked(identifier(&self.local), true);
            body.splice(0..0, prelude);
        }
    }
}

struct Rewrite<'a> {
    carried: &'a Carried,
    found: String,
    value: String,
    names: &'a mut FxHashSet<String>,
    /// The cell built from the two locals before the statement being rewritten, once one is.
    built: Option<String>,
}

impl Rewrite<'_> {
    fn block(&mut self, block: &mut Vec<GoStatement>) {
        for statement in std::mem::take(block) {
            let outer = self.built.take();
            let rewritten = self.statement(statement);
            self.built = outer;
            block.extend(rewritten);
        }
    }

    fn statement(&mut self, statement: GoStatement) -> Vec<GoStatement> {
        let mut before = vec![];
        let mut after = vec![];
        let local = self.carried.local.clone();
        let rewritten = match statement {
            GoStatement::Define { names, mut values } if names == [local.clone()] => {
                let value = values.pop().expect("one value");
                let definition = self.definition(Some(value), &mut before);
                before.extend(definition);
                return before;
            }
            GoStatement::Variable { name, value, .. } if name == local => {
                let definition = self.definition(value, &mut before);
                before.extend(definition);
                return before;
            }
            GoStatement::Assign { targets, values }
                if targets.len() == values.len()
                    && targets.iter().any(|target| is_named(target, &local)) =>
            {
                match self.assignment(targets, values, &mut before, &mut after) {
                    Some(assignment) => assignment,
                    None => {
                        before.extend(after);
                        return before;
                    }
                }
            }
            GoStatement::If { mut condition, mut then, mut otherwise } => {
                self.reads(&mut condition, &mut before);
                self.block(&mut then);
                self.block(&mut otherwise);
                GoStatement::If { condition, then, otherwise }
            }
            GoStatement::Switch { mut value, mut cases, mut default } => {
                if let Some(value) = &mut value {
                    self.reads(value, &mut before);
                }
                for case in &mut cases {
                    case.values.iter_mut().for_each(|value| self.reads(value, &mut before));
                    self.block(&mut case.body);
                }
                if let Some(default) = &mut default {
                    default.covers.iter_mut().for_each(|value| self.reads(value, &mut before));
                    self.block(&mut default.body);
                }
                GoStatement::Switch { value, cases, default }
            }
            GoStatement::IfAssert { name, mut value, type_, mut then } => {
                self.reads(&mut value, &mut before);
                self.block(&mut then);
                GoStatement::IfAssert { name, value, type_, then }
            }
            GoStatement::Range { index, element, mut iterable, mut body } => {
                self.reads(&mut iterable, &mut before);
                self.block(&mut body);
                GoStatement::Range { index, element, iterable, body }
            }
            GoStatement::Counting { variable, mut start, mut end, mut body } => {
                self.reads(&mut start, &mut before);
                self.reads(&mut end, &mut before);
                self.block(&mut body);
                GoStatement::Counting { variable, start, end, body }
            }
            GoStatement::CountingDown { variable, mut start, mut body } => {
                self.reads(&mut start, &mut before);
                self.block(&mut body);
                GoStatement::CountingDown { variable, start, body }
            }
            GoStatement::Loop(mut body) => {
                self.block(&mut body);
                GoStatement::Loop(body)
            }
            GoStatement::LabeledLoop { label, mut body, once } => {
                self.block(&mut body);
                GoStatement::LabeledLoop { label, body, once }
            }
            mut statement => {
                go_traversal::statement(&mut Reads::new(self, &mut before), &mut statement);
                statement
            }
        };
        before.push(rewritten);
        before.extend(after);
        before
    }

    /// The two locals' definitions for the local's definition by `value`.
    fn definition(
        &mut self,
        value: Option<GoExpression>,
        before: &mut Vec<GoStatement>,
    ) -> Vec<GoStatement> {
        let carried = self.carried;
        let Some(mut value) = value else { return self.undefined() };
        match given(&value, &carried.local, &carried.just) {
            Given::Nothing => self.undefined(),
            Given::Just => {
                let mut payload = just_argument(value);
                self.reads(&mut payload, before);
                let defined = match payload.unattributed() {
                    GoExpression::Composite { type_, .. } if *type_ == carried.payload => {
                        GoStatement::Define {
                            names: vec![self.value.clone()],
                            values: vec![payload],
                        }
                    }
                    GoExpression::Identifier(name) if !name.starts_with(char::is_uppercase) => {
                        GoStatement::Define {
                            names: vec![self.value.clone()],
                            values: vec![payload],
                        }
                    }
                    _ => GoStatement::Variable {
                        name: self.value.clone(),
                        type_: carried.payload.clone(),
                        value: Some(payload),
                    },
                };
                let found = GoStatement::Define {
                    names: vec![self.found.clone()],
                    values: vec![GoExpression::Boolean(true)],
                };
                vec![found, defined]
            }
            Given::Itself | Given::Maybe => {
                self.reads(&mut value, before);
                let maybe = self.held(value, before);
                self.unpacked(maybe, true)
            }
        }
    }

    fn undefined(&self) -> Vec<GoStatement> {
        vec![
            GoStatement::Variable { name: self.found.clone(), type_: GoType::Bool, value: None },
            GoStatement::Variable {
                name: self.value.clone(),
                type_: self.carried.payload.clone(),
                value: None,
            },
        ]
    }

    /// The assignment of the two locals for an assignment of the local, or `None` when nothing
    /// is left to assign together.
    fn assignment(
        &mut self,
        targets: Vec<GoExpression>,
        values: Vec<GoExpression>,
        before: &mut Vec<GoStatement>,
        after: &mut Vec<GoStatement>,
    ) -> Option<GoStatement> {
        let alone = targets.len() == 1;
        let mut kept_targets = vec![];
        let mut kept_values = vec![];
        let mut found = None;
        for (target, mut value) in targets.into_iter().zip(values) {
            if !is_named(&target, &self.carried.local) {
                self.reads(&mut value, before);
                kept_targets.push(target);
                kept_values.push(value);
                continue;
            }
            match given(&value, &self.carried.local, &self.carried.just) {
                Given::Just => {
                    let mut payload = just_argument(value);
                    self.reads(&mut payload, before);
                    kept_targets.push(identifier(&self.value));
                    kept_values.push(payload);
                    found = Some(GoExpression::Boolean(true));
                }
                Given::Nothing => found = Some(GoExpression::Boolean(false)),
                Given::Itself => {}
                Given::Maybe if alone => {
                    self.reads(&mut value, before);
                    let maybe = self.held(value, before);
                    after.extend(self.unpacked(maybe, false));
                }
                Given::Maybe => {
                    self.reads(&mut value, before);
                    let (given_found, given_value) = self.unpacked_before(value, before);
                    kept_targets.push(identifier(&self.value));
                    kept_values.push(given_value);
                    found = Some(given_found);
                }
            }
        }
        if let Some(found) = found {
            kept_targets.push(identifier(&self.found));
            kept_values.push(found);
        }
        (!kept_targets.is_empty())
            .then_some(GoStatement::Assign { targets: kept_targets, values: kept_values })
    }

    /// A name holding the Maybe `value` until it is unpacked: the value itself when it is a
    /// local, or a new one defined before.
    fn held(&mut self, value: GoExpression, before: &mut Vec<GoStatement>) -> GoExpression {
        if matches!(value.unattributed(), GoExpression::Identifier(_)) {
            return value;
        }
        let held = fresh(&self.carried.local, "Given", self.names);
        before.push(GoStatement::Define { names: vec![held.clone()], values: vec![value] });
        identifier(&held)
    }

    /// The two locals given what the Maybe `maybe` holds, defined or assigned.
    fn unpacked(&self, maybe: GoExpression, define: bool) -> Vec<GoStatement> {
        let (found, value) = (&self.found, &self.value);
        unpacked(maybe, (found, value), &self.carried.payload, define)
    }

    /// What the pure Maybe `maybe` holds, unpacked before an assignment of several locals into
    /// two new ones that it then assigns from.
    fn unpacked_before(
        &mut self,
        maybe: GoExpression,
        before: &mut Vec<GoStatement>,
    ) -> (GoExpression, GoExpression) {
        let found = fresh(&self.carried.local, "GivenFound", self.names);
        let value = fresh(&self.carried.local, "GivenValue", self.names);
        before.extend(unpacked(maybe, (&found, &value), &self.carried.payload, true));
        (identifier(&found), identifier(&value))
    }

    fn reads(&mut self, value: &mut GoExpression, before: &mut Vec<GoStatement>) {
        Reads::new(self, before).expression(value);
    }
}

/// `found := maybe != nil` and `value`, given `*maybe` when it is found; assigned rather than
/// defined unless `define`.
fn unpacked(
    maybe: GoExpression,
    (found, value): (&str, &str),
    payload: &GoType,
    define: bool,
) -> Vec<GoStatement> {
    let found_value = binary(GoBinaryOperator::NotEqual, maybe.clone(), GoExpression::nil());
    let read =
        GoStatement::Assign { targets: vec![identifier(value)], values: vec![dereference(maybe)] };
    let mut statements = vec![];
    if define {
        statements.push(GoStatement::Define {
            names: vec![found.to_string()],
            values: vec![found_value],
        });
        statements.push(GoStatement::Variable {
            name: value.to_string(),
            type_: payload.clone(),
            value: None,
        });
    } else {
        statements.push(GoStatement::Assign {
            targets: vec![identifier(found)],
            values: vec![found_value],
        });
    }
    statements.push(GoStatement::If {
        condition: identifier(found),
        then: vec![read],
        otherwise: vec![],
    });
    statements
}

/// Reads of the local in one statement become reads of the two locals, and a use of it whole
/// reads the cell built from them before the statement.
struct Reads<'r, 'a> {
    rewrite: &'r mut Rewrite<'a>,
    before: &'r mut Vec<GoStatement>,
}

impl<'r, 'a> Reads<'r, 'a> {
    fn new(rewrite: &'r mut Rewrite<'a>, before: &'r mut Vec<GoStatement>) -> Reads<'r, 'a> {
        Reads { rewrite, before }
    }

    /// The cell built for the statement, built before it the first time it is asked for.
    fn built(&mut self) -> String {
        if let Some(built) = &self.rewrite.built {
            return built.clone();
        }
        let carried = self.rewrite.carried;
        let built = fresh(&carried.local, "Built", self.rewrite.names);
        self.before.push(GoStatement::Variable {
            name: built.clone(),
            type_: pointer_to(&carried.payload),
            value: None,
        });
        let just = GoExpression::Call {
            function: Box::new(identifier(&carried.just)),
            arguments: vec![identifier(&self.rewrite.value)],
        };
        self.before.push(GoStatement::If {
            condition: identifier(&self.rewrite.found),
            then: vec![GoStatement::Assign {
                targets: vec![identifier(&built)],
                values: vec![just],
            }],
            otherwise: vec![],
        });
        self.rewrite.built = Some(built.clone());
        built
    }
}

impl Walk for Reads<'_, '_> {
    fn expression(&mut self, value: &mut GoExpression) {
        let local = self.rewrite.carried.local.as_str();
        match value {
            GoExpression::Binary { operator, left, right }
                if is_named(left, local) || is_named(right, local) =>
            {
                let found = identifier(&self.rewrite.found);
                *value = match operator {
                    GoBinaryOperator::NotEqual => found,
                    _ => GoExpression::Unary {
                        operator: GoUnaryOperator::Not,
                        operand: Box::new(found),
                    },
                };
            }
            GoExpression::Unary { operator: GoUnaryOperator::Dereference, operand }
                if is_named(operand, local) =>
            {
                *value = identifier(&self.rewrite.value);
            }
            GoExpression::Field { value: base, .. } if is_named(base, local) => {
                **base = identifier(&self.rewrite.value);
            }
            GoExpression::Identifier(name) if name == local => {
                *value = identifier(&self.built());
            }
            _ => go_traversal::expression(self, value),
        }
    }
}

fn just_argument(value: GoExpression) -> GoExpression {
    match value {
        GoExpression::Attributed { line, value } => {
            GoExpression::Attributed { line, value: Box::new(just_argument(*value)) }
        }
        GoExpression::Call { mut arguments, .. } => arguments.pop().expect("one argument"),
        _ => unreachable!("invariant violated: a Just is a call"),
    }
}

fn unattributed_mut(value: &mut GoExpression) -> &mut GoExpression {
    match value {
        GoExpression::Attributed { value, .. } => unattributed_mut(value),
        value => value,
    }
}

fn mentions(value: &mut GoExpression, name: &str) -> bool {
    struct Mentions<'a> {
        name: &'a str,
        found: bool,
    }

    impl Walk for Mentions<'_> {
        fn expression(&mut self, value: &mut GoExpression) {
            match value {
                GoExpression::Identifier(name) if name == self.name => self.found = true,
                _ => go_traversal::expression(self, value),
            }
        }
    }

    let mut mentions = Mentions { name, found: false };
    mentions.expression(value);
    mentions.found
}

fn is_named(value: &GoExpression, name: &str) -> bool {
    matches!(value.unattributed(), GoExpression::Identifier(identifier) if identifier == name)
}

fn identifier(name: &str) -> GoExpression {
    GoExpression::Identifier(name.to_string())
}

fn pointer_to(payload: &GoType) -> GoType {
    GoType::Pointer(Box::new(payload.clone()))
}

fn binary(operator: GoBinaryOperator, left: GoExpression, right: GoExpression) -> GoExpression {
    GoExpression::Binary { operator, left: Box::new(left), right: Box::new(right) }
}

fn dereference(value: GoExpression) -> GoExpression {
    GoExpression::Unary { operator: GoUnaryOperator::Dereference, operand: Box::new(value) }
}
