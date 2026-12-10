//! Drops the definitions that emission left without a reference.
//!
//! A local is defined when the program reads it, but a read whose result is Unit emits as
//! `struct{}{}` without the value it was read from, and the code after a diverging statement is
//! cut. A record or loop element whose every read was such a field, or a local read only after a
//! `panic`, is then defined and never used, which Go rejects. A definition whose value has no
//! effect and cannot fail is dropped; one whose value is a call keeps the call.

use std::collections::VecDeque;

use rustc_hash::{FxHashMap, FxHashSet};

use super::discarded;
use crate::go_traversal::{self, Walk, each_block_in_declaration};
use crate::syntax::{GoBuiltin, GoDeclaration, GoExpression, GoStatement, GoUnaryOperator};

pub(super) fn drop_unreferenced_definitions(declarations: &mut [GoDeclaration]) {
    for declaration in declarations {
        // Dropping a definition can leave the definitions its value read without a reference.
        while drop_unreferenced(declaration) {}
    }
}

fn drop_unreferenced(declaration: &mut GoDeclaration) -> bool {
    let read = read_names(declaration);
    let unread = |name: &String| name != "_" && !read.contains(name);
    let unread_target =
        |target: &GoExpression| matches!(target, GoExpression::Identifier(name) if unread(name));
    let mut dropped = false;
    each_block_in_declaration(declaration, |block| {
        let mentioned_last = last_mentions(block, true);
        let read_last = last_mentions(block, false);
        let mut pending: VecDeque<GoStatement> = std::mem::take(block).into();
        // Positions past an assignment taken out no longer match the mentions counted: the
        // rest of the block waits for the next round.
        let mut shifted = false;
        let mut position = 0;
        while let Some(statement) = pending.pop_front() {
            position += 1;
            let position = position - 1;
            // A name the rest of its block never mentions is unread there, whatever a variable of
            // the same name elsewhere in the function is: a `value` read inside a closure does
            // not keep an unused `value` of the enclosing block alive.
            let defined_unread = |name: &String| {
                unread(name)
                    || (!shifted
                        && name != "_"
                        && mentioned_last.get(name).is_none_or(|last| *last <= position))
            };
            // A local the rest of its block only assigns is unread too: it goes, and so do the
            // assignments, which keep only the work their values do.
            let written_only = |name: &String| {
                !shifted && name != "_" && read_last.get(name).is_none_or(|last| *last <= position)
            };
            if let GoStatement::Variable { name, .. } = &statement
                && !defined_unread(name)
                && written_only(name)
            {
                let name = name.clone();
                if let GoStatement::Variable { value: Some(value), .. } = statement {
                    effects(value, block);
                }
                let mut rest: Vec<GoStatement> = pending.drain(..).collect();
                unassign(&name, &mut rest);
                pending.extend(rest);
                shifted = true;
                dropped = true;
                continue;
            }
            match statement {
                // `_, _ :=` defines nothing, which Go rejects.
                GoStatement::Define { names, values }
                    if names.iter().all(|name| name == "_" || defined_unread(name)) =>
                {
                    values.into_iter().for_each(|value| effects(value, block));
                    dropped = true;
                }
                GoStatement::Define { mut names, values } if names.iter().any(defined_unread) => {
                    for name in names.iter_mut().filter(|name| defined_unread(name)) {
                        *name = "_".into();
                    }
                    block.push(GoStatement::Define { names, values });
                    dropped = true;
                }
                GoStatement::Variable { name, value, .. } if defined_unread(&name) => {
                    value.into_iter().for_each(|value| effects(value, block));
                    dropped = true;
                }
                GoStatement::Assign { targets, values } if targets.iter().all(unread_target) => {
                    values.into_iter().for_each(|value| effects(value, block));
                    dropped = true;
                }
                // `table, err = table, EFailure{}`, as returning failures apart leaves a `Right`
                // of the value already in place, assigns the value to itself, which vet rejects.
                GoStatement::Assign { targets, values }
                    if targets.len() == values.len()
                        && targets
                            .iter()
                            .zip(&values)
                            .any(|(target, value)| is_self_assignment(target, value)) =>
                {
                    let (targets, values): (Vec<_>, Vec<_>) = targets
                        .into_iter()
                        .zip(values)
                        .filter(|(target, value)| !is_self_assignment(target, value))
                        .unzip();
                    if !targets.is_empty() {
                        block.push(GoStatement::Assign { targets, values });
                    }
                    dropped = true;
                }
                GoStatement::Assign { mut targets, values }
                    if targets.iter().any(unread_target) =>
                {
                    for target in targets.iter_mut().filter(|target| unread_target(target)) {
                        *target = GoExpression::Identifier("_".into());
                    }
                    block.push(GoStatement::Assign { targets, values });
                    dropped = true;
                }
                GoStatement::Range { index, element, iterable, mut body } => {
                    // A loop variable is read only in the body, which a variable of the same name
                    // elsewhere in the function does not reach.
                    let mentioned = last_mentions(&mut body, true);
                    let loop_unread = |name: &String| {
                        unread(name) || (name != "_" && !mentioned.contains_key(name))
                    };
                    if index.as_ref().is_some_and(loop_unread) || loop_unread(&element) {
                        let index = index.filter(|index| !loop_unread(index));
                        let element = if loop_unread(&element) { "_".into() } else { element };
                        block.push(GoStatement::Range { index, element, iterable, body });
                        dropped = true;
                    } else {
                        block.push(GoStatement::Range { index, element, iterable, body });
                    }
                }
                GoStatement::IfAssert { name, value, type_, then } if unread(&name) => {
                    block.push(GoStatement::IfAssert { name: "_".into(), value, type_, then });
                    dropped = true;
                }
                GoStatement::If { condition, then, otherwise }
                    if then.is_empty() && otherwise.is_empty() && is_inert(&condition) =>
                {
                    dropped = true;
                }
                GoStatement::Switch { value, cases, default }
                    if value.as_ref().is_none_or(is_inert)
                        && cases.iter().all(|case| {
                            case.body.is_empty() && case.values.iter().all(is_inert)
                        })
                        && default.as_ref().is_none_or(|default| default.body.is_empty()) =>
                {
                    dropped = true;
                }
                statement => block.push(statement),
            }
        }
    });
    dropped
}

fn read_names(declaration: &mut GoDeclaration) -> FxHashSet<String> {
    struct Reads(FxHashSet<String>);

    impl Walk for Reads {
        fn statement(&mut self, statement: &mut GoStatement) {
            if let GoStatement::Assign { targets, values } = statement {
                for target in targets.iter_mut() {
                    if !matches!(target, GoExpression::Identifier(_)) {
                        self.expression(target);
                    }
                }
                values.iter_mut().for_each(|value| self.expression(value));
                return;
            }
            go_traversal::statement(self, statement);
        }

        fn expression(&mut self, expression: &mut GoExpression) {
            if let GoExpression::Identifier(name) = expression {
                self.0.insert(name.clone());
            }
            go_traversal::expression(self, expression);
        }
    }

    let mut reads = Reads(FxHashSet::default());
    go_traversal::declaration(&mut reads, declaration);
    reads.0
}

fn effects(value: GoExpression, out: &mut Vec<GoStatement>) {
    match value {
        GoExpression::Call { function, arguments } if is_value_only_builtin(&function) => {
            arguments.into_iter().for_each(|argument| effects(argument, out));
        }
        call @ GoExpression::Call { .. } => out.push(discarded(call)),
        GoExpression::Conversion { value, .. }
        | GoExpression::Field { value, .. }
        | GoExpression::Address(value)
        | GoExpression::Unary { operand: value, .. }
        | GoExpression::TypeAssertion { value, .. }
        | GoExpression::Spread(value)
        | GoExpression::Instantiation { function: value, .. }
        | GoExpression::Attributed { value, .. } => effects(*value, out),
        GoExpression::Composite { fields, .. } => {
            fields.into_iter().for_each(|(_, field)| effects(field, out));
        }
        GoExpression::Results(values) => values.into_iter().for_each(|value| effects(value, out)),
        GoExpression::Binary { left, right, .. } => {
            effects(*left, out);
            effects(*right, out);
        }
        GoExpression::Index { value, index } => {
            effects(*value, out);
            effects(*index, out);
        }
        GoExpression::Slice { value, low, high } => {
            effects(*value, out);
            low.into_iter().chain(high).for_each(|bound| effects(*bound, out));
        }
        GoExpression::Identifier(_)
        | GoExpression::Qualified { .. }
        | GoExpression::Integer(_)
        | GoExpression::Float(_)
        | GoExpression::String(_)
        | GoExpression::Utf16(_)
        | GoExpression::Rune(_)
        | GoExpression::Boolean(_)
        | GoExpression::Function { .. }
        | GoExpression::Type(_) => {}
    }
}

fn is_value_only_builtin(function: &GoExpression) -> bool {
    function.is_one_of(&[
        GoBuiltin::Append,
        GoBuiltin::Cap,
        GoBuiltin::Complex,
        GoBuiltin::Imag,
        GoBuiltin::Len,
        GoBuiltin::Make,
        GoBuiltin::Max,
        GoBuiltin::Min,
        GoBuiltin::New,
        GoBuiltin::Real,
    ])
}

/// Whether evaluating the value has no effect and cannot panic.
fn is_inert(value: &GoExpression) -> bool {
    match value {
        GoExpression::Identifier(_)
        | GoExpression::Qualified { .. }
        | GoExpression::Integer(_)
        | GoExpression::Float(_)
        | GoExpression::String(_)
        | GoExpression::Utf16(_)
        | GoExpression::Rune(_)
        | GoExpression::Boolean(_)
        | GoExpression::Function { .. } => true,
        GoExpression::Field { value, .. }
        | GoExpression::Address(value)
        | GoExpression::Conversion { value, .. }
        | GoExpression::Attributed { value, .. } => is_inert(value),
        GoExpression::Composite { fields, .. } => fields.iter().all(|(_, value)| is_inert(value)),
        GoExpression::Results(values) => values.iter().all(is_inert),
        // Integer division by zero panics, and so does dereferencing nil.
        GoExpression::Binary { operator, left, right } => {
            !operator.is_division() && is_inert(left) && is_inert(right)
        }
        GoExpression::Unary { operator, operand } => {
            *operator != GoUnaryOperator::Dereference && is_inert(operand)
        }
        GoExpression::Call { .. }
        | GoExpression::Index { .. }
        | GoExpression::Slice { .. }
        | GoExpression::TypeAssertion { .. }
        | GoExpression::Type(_)
        | GoExpression::Spread(_)
        | GoExpression::Instantiation { .. } => false,
    }
}

/// `x = x`, which has no effect.
fn is_self_assignment(target: &GoExpression, value: &GoExpression) -> bool {
    match (target.unattributed(), value.unattributed()) {
        (GoExpression::Identifier(target), GoExpression::Identifier(value)) => {
            target == value && target != "_"
        }
        _ => false,
    }
}

/// The position of the last statement of the block that mentions each name of the block's scope:
/// reads it, writes it or defines it again, in the statement itself or in a block or a function
/// literal inside it, unless a definition or a parameter there of the same name hides it.
fn last_mentions(block: &mut [GoStatement], writes: bool) -> FxHashMap<String, usize> {
    let mut mentions = Mentions { last: FxHashMap::default(), position: 0, hidden: vec![], writes };
    for (position, statement) in block.iter_mut().enumerate() {
        mentions.position = position;
        mentions.statement(statement);
    }
    mentions.last
}

struct Mentions {
    last: FxHashMap<String, usize>,
    position: usize,
    /// The names defined in each block or function literal entered inside the statement.
    hidden: Vec<FxHashSet<String>>,
    /// Whether assigning a name or defining it again mentions it, or only reading it does.
    writes: bool,
}

impl Mentions {
    fn mention(&mut self, name: &str) {
        if !self.hidden.iter().any(|names| names.contains(name)) {
            self.last.insert(name.to_string(), self.position);
        }
    }

    /// A name a statement defines: in the block's own scope a mention of it, inside a nested
    /// block one that hides it for the rest of that block.
    fn define(&mut self, name: &str) {
        match self.hidden.last_mut() {
            Some(names) => {
                names.insert(name.to_string());
            }
            None if self.writes => self.mention(name),
            None => {}
        }
    }

    fn scoped(&mut self, names: impl IntoIterator<Item = String>, walk: impl FnOnce(&mut Self)) {
        self.hidden.push(names.into_iter().collect());
        walk(self);
        self.hidden.pop();
    }
}

impl Walk for Mentions {
    fn block(&mut self, body: &mut Vec<GoStatement>) {
        self.scoped([], |mentions| {
            body.iter_mut().for_each(|statement| mentions.statement(statement))
        });
    }

    fn statement(&mut self, statement: &mut GoStatement) {
        match statement {
            GoStatement::Range { index, element, iterable, body } => {
                self.expression(iterable);
                let names = index.iter().cloned().chain([element.clone()]);
                self.scoped(names, |mentions| mentions.block(body));
            }
            GoStatement::Counting { variable, start, end, body } => {
                self.expression(start);
                self.expression(end);
                self.scoped([variable.clone()], |mentions| mentions.block(body));
            }
            GoStatement::IfAssert { name, value, then, .. } => {
                self.expression(value);
                self.scoped([name.clone()], |mentions| mentions.block(then));
            }
            GoStatement::Define { names, .. } => {
                let names = names.clone();
                go_traversal::statement(self, statement);
                names.iter().for_each(|name| self.define(name));
            }
            GoStatement::Variable { name, .. } => {
                let name = name.clone();
                go_traversal::statement(self, statement);
                self.define(&name);
            }
            GoStatement::Assign { targets, values } if !self.writes => {
                for target in targets.iter_mut() {
                    if !matches!(target, GoExpression::Identifier(_)) {
                        self.expression(target);
                    }
                }
                values.iter_mut().for_each(|value| self.expression(value));
            }
            _ => go_traversal::statement(self, statement),
        }
    }

    fn expression(&mut self, expression: &mut GoExpression) {
        match expression {
            GoExpression::Identifier(name) => self.mention(&name.clone()),
            GoExpression::Function { parameters, body, .. } => {
                let names = parameters.iter().map(|(name, _)| name.clone()).collect::<Vec<_>>();
                self.scoped(names, |mentions| mentions.block(body));
            }
            _ => go_traversal::expression(self, expression),
        }
    }
}

/// Takes the assignments of `name` out of the statements, down to where a definition or a
/// parameter of the same name hides it: a whole assignment keeps the work its value does, and an
/// assignment of several targets assigns `_` instead.
fn unassign(name: &str, statements: &mut Vec<GoStatement>) {
    Unassigned { name, hidden: 0 }.block(statements);
}

struct Unassigned<'a> {
    name: &'a str,
    /// How many enclosing blocks or literals hide the name; 0 while it is the local's.
    hidden: usize,
}

impl Unassigned<'_> {
    fn hiding(&mut self, names: impl IntoIterator<Item = String>, walk: impl FnOnce(&mut Self)) {
        let hides = names.into_iter().any(|name| name == self.name);
        self.hidden += usize::from(hides);
        walk(self);
        self.hidden -= usize::from(hides);
    }
}

impl Walk for Unassigned<'_> {
    fn block(&mut self, body: &mut Vec<GoStatement>) {
        let outer = self.hidden;
        for statement in std::mem::take(body) {
            match statement {
                GoStatement::Assign { mut targets, values } if self.hidden == 0 => {
                    let named = |target: &GoExpression| matches!(target, GoExpression::Identifier(target) if target == self.name);
                    if let [target] = targets.as_slice()
                        && named(target)
                    {
                        values.into_iter().for_each(|value| effects(value, body));
                        continue;
                    }
                    for target in targets.iter_mut().filter(|target| named(target)) {
                        *target = GoExpression::Identifier("_".into());
                    }
                    let mut statement = GoStatement::Assign { targets, values };
                    go_traversal::statement(self, &mut statement);
                    body.push(statement);
                }
                mut statement => {
                    self.statement(&mut statement);
                    let defines = match &statement {
                        GoStatement::Define { names, .. } => {
                            names.iter().any(|name| name == self.name)
                        }
                        GoStatement::Variable { name, .. } => name == self.name,
                        _ => false,
                    };
                    self.hidden += usize::from(defines);
                    body.push(statement);
                }
            }
        }
        self.hidden = outer;
    }

    fn statement(&mut self, statement: &mut GoStatement) {
        match statement {
            GoStatement::Range { index, element, iterable, body } => {
                self.expression(iterable);
                let names = index.iter().cloned().chain([element.clone()]);
                self.hiding(names, |unassigned| unassigned.block(body));
            }
            GoStatement::Counting { variable, start, end, body } => {
                self.expression(start);
                self.expression(end);
                self.hiding([variable.clone()], |unassigned| unassigned.block(body));
            }
            GoStatement::IfAssert { name, value, then, .. } => {
                self.expression(value);
                self.hiding([name.clone()], |unassigned| unassigned.block(then));
            }
            _ => go_traversal::statement(self, statement),
        }
    }

    fn expression(&mut self, expression: &mut GoExpression) {
        match expression {
            GoExpression::Function { parameters, body, .. } => {
                let names = parameters.iter().map(|(name, _)| name.clone()).collect::<Vec<_>>();
                self.hiding(names, |unassigned| unassigned.block(body));
            }
            _ => go_traversal::expression(self, expression),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::syntax::{GoPackage, GoType};

    fn identifier(name: &str) -> GoExpression {
        GoExpression::Identifier(name.into())
    }

    fn looked_up() -> GoExpression {
        let function = GoExpression::qualified(GoPackage::Prim, "Lookup");
        GoExpression::Call { function: Box::new(function), arguments: vec![] }
    }

    fn printed(value: GoExpression) -> GoStatement {
        let function = GoExpression::qualified(GoPackage::Console, "Print");
        GoStatement::Expression(GoExpression::Call {
            function: Box::new(function),
            arguments: vec![value],
        })
    }

    /// `func f() { value, _ := prim.Lookup(); <rest> }`
    fn function_with(rest: Vec<GoStatement>) -> String {
        let defined = GoStatement::Define {
            names: vec!["value".into(), "_".into()],
            values: vec![looked_up()],
        };
        let mut declarations = vec![GoDeclaration::Function {
            name: "f".into(),
            parameters: vec![],
            result: None,
            body: std::iter::once(defined).chain(rest).collect(),
        }];
        drop_unreferenced_definitions(&mut declarations);
        declarations[0].render()
    }

    #[test]
    fn a_local_only_a_closure_parameter_of_the_same_name_reads_is_dropped() {
        let closure = GoExpression::Function {
            parameters: vec![("value".into(), GoType::Int)],
            result: None,
            body: vec![printed(identifier("value"))],
        };
        let rendered = function_with(vec![printed(closure)]);
        assert!(!rendered.contains("value, _ :="), "{rendered}");
        assert!(rendered.contains("prim.Lookup()"), "{rendered}");
    }

    #[test]
    fn a_local_a_nested_block_defines_again_before_reading_is_dropped() {
        let inner = vec![
            GoStatement::Define {
                names: vec!["value".into()],
                values: vec![GoExpression::Integer(1)],
            },
            printed(identifier("value")),
        ];
        let rendered = function_with(vec![GoStatement::Loop(inner)]);
        assert!(!rendered.contains("value, _ :="), "{rendered}");
    }

    #[test]
    fn a_local_a_nested_block_reads_before_defining_again_stays() {
        let inner = vec![
            printed(identifier("value")),
            GoStatement::Define {
                names: vec!["value".into()],
                values: vec![GoExpression::Integer(1)],
            },
            printed(identifier("value")),
        ];
        let rendered = function_with(vec![GoStatement::Loop(inner)]);
        assert!(rendered.contains("value, _ := prim.Lookup()"), "{rendered}");
    }

    #[test]
    fn a_loop_value_only_a_closure_parameter_of_the_same_name_reads_is_left_out() {
        let closure = GoExpression::Function {
            parameters: vec![("value".into(), GoType::Int)],
            result: None,
            body: vec![printed(identifier("value"))],
        };
        let looped = GoStatement::Range {
            index: Some("key".into()),
            element: "value".into(),
            iterable: identifier("table"),
            body: vec![printed(identifier("key"))],
        };
        let rendered = function_with(vec![printed(identifier("value")), looped, printed(closure)]);
        assert!(rendered.contains("for key := range table"), "{rendered}");
    }

    #[test]
    fn a_variable_its_block_only_assigns_goes_with_its_assignments() {
        let closure = GoExpression::Function {
            parameters: vec![("value".into(), GoType::Int)],
            result: None,
            body: vec![printed(identifier("value"))],
        };
        let declared =
            GoStatement::Variable { name: "value".into(), type_: GoType::Int, value: None };
        let assigned =
            GoStatement::Assign { targets: vec![identifier("value")], values: vec![looked_up()] };
        let nested = GoStatement::Loop(vec![assigned.clone(), GoStatement::Break]);
        let rendered = function_with(vec![declared, assigned, nested, printed(closure)]);
        assert!(!rendered.contains("var value"), "{rendered}");
        assert!(!rendered.contains("value = "), "{rendered}");
        assert_eq!(rendered.matches("prim.Lookup()").count(), 3, "{rendered}");
    }

    #[test]
    fn a_variable_read_after_its_assignments_stays() {
        let declared =
            GoStatement::Variable { name: "other".into(), type_: GoType::Int, value: None };
        let assigned =
            GoStatement::Assign { targets: vec![identifier("other")], values: vec![looked_up()] };
        let rendered = function_with(vec![declared, assigned, printed(identifier("other"))]);
        assert!(rendered.contains("other = prim.Lookup()"), "{rendered}");
    }

    #[test]
    fn a_local_a_closure_reads_stays() {
        let closure = GoExpression::Function {
            parameters: vec![("other".into(), GoType::Int)],
            result: None,
            body: vec![printed(identifier("value"))],
        };
        let rendered = function_with(vec![printed(closure)]);
        assert!(rendered.contains("value, _ := prim.Lookup()"), "{rendered}");
    }
}
