//! String lengths, which a Go string has to count.
//!
//! A JavaScript string knows its length; a Go string has to be walked to count
//! its UTF-16 code units or its code points. Two kinds of use make that walk
//! quadratic, and both are rewritten here.
//!
//! `Data.String.CodePoints.uncons` asks for the length only to tell 0, 1 and
//! more apart, so a parser that unconses its input character by character
//! would walk the rest of the input at every step. Where a length is only
//! compared with integer literals, counting up to one past the largest of them
//! gives every comparison the same answer, and `prim.CodeUnitLengthUpTo` and
//! `direct.CodePointLengthUpTo` stop there.
//!
//! A loop that indexes a string until it reaches the string's length asks for
//! the length on every iteration. Where the loop never changes the string,
//! the length is counted once, before the loop.
//!
//! `stripSuffix` splits a string before its last few code units, counting all of them first; the
//! split is made from the end instead.

use rustc_hash::FxHashSet;

use crate::naming::numbered;
use crate::syntax::{
    DeclarationNames, GoBinaryOperator, GoBuiltin, GoDeclaration, GoExpression, GoPackage,
    GoStatement, GoUnaryOperator, Name, statements_names,
};

use super::views::{carried_unchanged, view_invariant_strings};
use crate::go_traversal::{
    self, Walk, each_expression_in_declaration, each_expression_in_statement,
};

pub fn count_lengths_up_to_comparisons(declarations: &mut [GoDeclaration]) {
    for declaration in declarations {
        go_traversal::declaration(&mut Capped, declaration);
    }
}

/// Rewrites a block, and every block and expression inside it, once each.
struct Capped;

impl Walk for Capped {
    fn expression(&mut self, value: &mut GoExpression) {
        go_traversal::expression(self, value);
        counted_code_points(value);
        ascii_length(value);
        literal_length(value);
        equal_lengths(value);
        compared_length(value);
        split_before_last(value);
    }

    fn statement(&mut self, statement: &mut GoStatement) {
        go_traversal::statement(self, statement);
        if let GoStatement::Switch { value: Some(value), cases, .. } = statement
            && let Some(largest) = largest_literal(cases.iter().flat_map(|case| &case.values))
        {
            cap(value, largest);
        }
    }

    fn block(&mut self, body: &mut Vec<GoStatement>) {
        body.iter_mut().for_each(|statement| self.statement(statement));
        switched_lengths(body);
    }
}

/// `len(direct.ToCodePointArray(nil, nil, s))`, the code point length as
/// `Data.String.CodePoints.length` defines it, counts the code points without
/// building the array.
fn counted_code_points(value: &mut GoExpression) {
    let GoExpression::Call { function, arguments } = value else { return };
    if !function.is_builtin(GoBuiltin::Len) {
        return;
    }
    let [argument] = arguments.as_mut_slice() else { return };
    let GoExpression::Call { function: converted, arguments: converted_arguments } = argument
    else {
        return;
    };
    if !converted.is_qualified(GoPackage::Direct, "ToCodePointArray") {
        return;
    }
    let Some(string) = converted_arguments.pop() else { return };
    let mut counted = GoExpression::Call {
        function: Box::new(GoExpression::qualified(GoPackage::Direct, "CodePointLength")),
        arguments: vec![string],
    };
    literal_length(&mut counted);
    *value = counted;
}

fn ascii_length(value: &mut GoExpression) {
    let GoExpression::Call { function, arguments } = value else { return };
    if !function.is_qualified(GoPackage::Prim, "CodeUnitLength") {
        return;
    }
    let [GoExpression::Call { function: shown, arguments: shown_arguments }] =
        arguments.as_mut_slice()
    else {
        return;
    };
    let measured = if shown.is_qualified(GoPackage::Prim, "ShowNumber") {
        "ShowNumberLength"
    } else if shown.is_qualified(GoPackage::Prim, "ShowInt")
        || shown.is_qualified(GoPackage::Strconv, "Itoa")
    {
        "ShowIntLength"
    } else {
        return;
    };
    *value = GoExpression::Call {
        function: Box::new(GoExpression::qualified(GoPackage::Prim, measured)),
        arguments: std::mem::take(shown_arguments),
    };
}

/// `direct.SplitAt(prim.CodeUnitLength(s) - n, s)`, the split before the last `n` code units that
/// `stripSuffix` makes, is `direct.SplitAtLast(n, s)`, which reads only the end of `s` when
/// those code units are ASCII bytes, instead of counting every code unit of `s` and walking
/// them again to the split.
fn split_before_last(value: &mut GoExpression) {
    let GoExpression::Call { function, arguments } = value else { return };
    if !function.is_qualified(GoPackage::Direct, "SplitAt") {
        return;
    }
    let [position, GoExpression::Identifier(text)] = arguments.as_slice() else { return };
    let GoExpression::Binary { operator: GoBinaryOperator::Subtract, left, right } =
        position.unattributed()
    else {
        return;
    };
    let GoExpression::Integer(count) = right.unattributed() else { return };
    let GoExpression::Call { function: measured, arguments: measured_arguments } =
        left.unattributed()
    else {
        return;
    };
    let measures_text = matches!(measured_arguments.as_slice(),
        [GoExpression::Identifier(name)] if name == text);
    if !measured.is_qualified(GoPackage::Prim, "CodeUnitLength") || !measures_text || *count < 0 {
        return;
    }
    *value = GoExpression::Call {
        function: Box::new(GoExpression::qualified(GoPackage::Direct, "SplitAtLast")),
        arguments: vec![GoExpression::Integer(*count), GoExpression::Identifier(text.clone())],
    };
}

fn literal_length(value: &mut GoExpression) {
    let GoExpression::Call { function, arguments } = value else { return };
    let [literal] = arguments.as_slice() else { return };
    let counts_code_units = function.is_qualified(GoPackage::Prim, "CodeUnitLength");
    let counts_code_points = function.is_qualified(GoPackage::Direct, "CodePointLength");
    let length = match literal {
        GoExpression::String(text) if counts_code_units => text.encode_utf16().count(),
        GoExpression::Utf16(units) if counts_code_units => units.len(),
        GoExpression::String(text) if counts_code_points => text.chars().count(),
        GoExpression::Utf16(units) if counts_code_points => {
            char::decode_utf16(units.iter().copied()).count()
        }
        _ => return,
    };
    let Ok(length) = i64::try_from(length) else { return };
    *value = GoExpression::Integer(length);
}

/// `length(s) op literal` or `literal op length(s)`, the length possibly
/// under a conversion.
fn compared_length(value: &mut GoExpression) {
    let GoExpression::Binary { operator, left, right } = value else { return };
    if !operator.is_comparison() {
        return;
    }
    let (length, literal) = match (&**left, &**right) {
        (_, GoExpression::Integer(literal)) => (&mut **left, *literal),
        (GoExpression::Integer(literal), _) => (&mut **right, *literal),
        _ => return,
    };
    cap(length, literal);
}

/// `prim.CodeUnitLength(a) == prim.CodeUnitLength(b)`, which a parser asks to tell whether a step
/// consumed any of its input, compares the two as `prim.CodeUnitLengthsEqual`, which needs no
/// counting when one string is the other cut short.
fn equal_lengths(value: &mut GoExpression) {
    let GoExpression::Binary { operator, left, right } = value else { return };
    if !matches!(operator, GoBinaryOperator::Equal | GoBinaryOperator::NotEqual) {
        return;
    }
    let (Some(left), Some(right)) = (code_unit_length_of(left), code_unit_length_of(right)) else {
        return;
    };
    let compared = GoExpression::Call {
        function: Box::new(GoExpression::qualified(GoPackage::Prim, "CodeUnitLengthsEqual")),
        arguments: vec![left, right],
    };
    *value = match operator {
        GoBinaryOperator::Equal => compared,
        _ => GoExpression::Unary { operator: GoUnaryOperator::Not, operand: Box::new(compared) },
    };
}

/// The string `prim.CodeUnitLength(s)` measures.
fn code_unit_length_of(length: &GoExpression) -> Option<GoExpression> {
    let GoExpression::Call { function, arguments } = length else { return None };
    match arguments.as_slice() {
        [string] if function.is_qualified(GoPackage::Prim, "CodeUnitLength") => {
            Some(string.clone())
        }
        _ => None,
    }
}

/// `scrutinee := length(s)` followed, past declarations of the variables the
/// cases assign, by `switch scrutinee` over integer literals, with
/// `scrutinee` used nowhere else.
fn switched_lengths(body: &mut [GoStatement]) {
    for at in 0..body.len().saturating_sub(1) {
        let (head, rest) = body.split_at_mut(at + 1);
        let GoStatement::Define { names, values } = &mut head[at] else { continue };
        let [name] = names.as_slice() else { continue };
        let declared = rest
            .iter()
            .take_while(|statement| matches!(statement, GoStatement::Variable { value: None, .. }))
            .count();
        let Some(GoStatement::Switch {
            value: Some(GoExpression::Identifier(switched)),
            cases,
            ..
        }) = rest.get(declared)
        else {
            continue;
        };
        if switched != name {
            continue;
        }
        let Some(largest) = largest_literal(cases.iter().flat_map(|case| &case.values)) else {
            continue;
        };
        let mut uses = 0;
        for statement in rest.iter_mut() {
            each_expression_in_statement(statement, |expression| {
                if matches!(expression, GoExpression::Identifier(used) if used == name) {
                    uses += 1;
                }
            });
        }
        if uses == 1 {
            cap(&mut values[0], largest);
        }
    }
}

/// The largest of the values when all of them are integer literals.
fn largest_literal<'a>(values: impl Iterator<Item = &'a GoExpression>) -> Option<i64> {
    let mut largest = None;
    for value in values {
        let GoExpression::Integer(literal) = value else { return None };
        largest = Some(largest.map_or(*literal, |so_far: i64| so_far.max(*literal)));
    }
    largest
}

/// Turns a length, possibly under a conversion, into its count up to
/// `literal + 1`.
fn cap(length: &mut GoExpression, literal: i64) {
    let call = match length {
        GoExpression::Conversion { value, .. } => &mut **value,
        call => call,
    };
    let GoExpression::Call { function, arguments } = call else { return };
    let Some(capped) = counted_up_to(function) else { return };
    if arguments.len() != 1 || literal < 0 {
        return;
    }
    let GoExpression::Qualified { name, .. } = &mut **function else { return };
    *name = capped.into();
    arguments.insert(0, GoExpression::Integer(literal + 1));
}

/// The function that counts what the length function `package.name` counts,
/// stopping at a limit.
fn counted_up_to(function: &GoExpression) -> Option<&'static str> {
    match () {
        _ if function.is_qualified(GoPackage::Prim, "CodeUnitLength") => Some("CodeUnitLengthUpTo"),
        _ if function.is_qualified(GoPackage::Direct, "CodePointLength") => {
            Some("CodePointLengthUpTo")
        }
        _ => None,
    }
}

/// Views, once before each loop, the strings the loop indexes without
/// changing them, and counts the lengths of strings the loop never changes.
/// `taken` tells which names a new local must not shadow.
pub fn hoist_loop_invariant_lengths(
    declarations: &mut [GoDeclaration],
    names: &mut [DeclarationNames],
    taken: &dyn Fn(&str) -> bool,
) {
    for (declaration, names) in declarations.iter_mut().zip(names) {
        let written_by_literals = written_by_literals(declaration);
        let DeclarationNames { names, locals, .. } = names;
        let mut function = Function { names, locals, written_by_literals, taken };
        function.declaration(declaration);
    }
}

struct Function<'a> {
    /// Every name the declaration uses, so that a hoisted length shadows none.
    names: &'a mut FxHashSet<String>,
    /// The variables the declaration binds, which no other code can change.
    locals: &'a FxHashSet<String>,
    /// The variables that a function literal writes, which a loop calling it
    /// changes without writing them itself.
    written_by_literals: FxHashSet<String>,
    taken: &'a dyn Fn(&str) -> bool,
}

impl Walk for Function<'_> {
    /// The loops in a block, outside function literals, outermost first. A labeled block that
    /// runs once is no loop: viewing a string there costs a walk that no repeated index repays.
    fn block(&mut self, body: &mut Vec<GoStatement>) {
        let mut at = 0;
        while at < body.len() {
            let changed = match &body[at] {
                GoStatement::Loop(_)
                | GoStatement::LabeledLoop { once: false, .. }
                | GoStatement::Range { .. }
                | GoStatement::Counting { .. }
                | GoStatement::CountingDown { .. } => self.changed(&mut body[at]),
                _ => FxHashSet::default(),
            };
            let lengths = match &mut body[at] {
                GoStatement::Loop(looped)
                | GoStatement::LabeledLoop { body: looped, once: false, .. } => {
                    let mut hoisted = self.views(looped, &changed);
                    let changed = self.changed(&mut body[at]);
                    let looped = match &mut body[at] {
                        GoStatement::Loop(looped)
                        | GoStatement::LabeledLoop { body: looped, .. } => looped,
                        _ => unreachable!("invariant violated: a loop stopped being one"),
                    };
                    hoisted.extend(self.invariant_lengths(looped, &changed));
                    hoisted
                }
                GoStatement::Range { body: looped, .. }
                | GoStatement::Counting { body: looped, .. }
                | GoStatement::CountingDown { body: looped, .. } => self.views(looped, &changed),
                _ => vec![],
            };
            let hoisted = lengths.len();
            let defined_at = self.count_with_views(&mut body[..at], &lengths);
            for (local, length) in lengths.into_iter().rev() {
                let definition = GoStatement::Define { names: vec![local], values: vec![length] };
                body.insert(defined_at, definition);
            }
            at += hoisted;
            self.statement(&mut body[at]);
            at += 1;
        }
    }

    fn expression(&mut self, _: &mut GoExpression) {}
}

impl Function<'_> {
    fn count_with_views(
        &self,
        before: &mut [GoStatement],
        hoisted: &[(String, GoExpression)],
    ) -> usize {
        let at = before.len();
        let mut read: FxHashSet<String> = FxHashSet::default();
        for (_, value) in hoisted {
            let mut statement = GoStatement::Expression(value.clone());
            each_expression_in_statement(&mut statement, |part| {
                if let GoExpression::Identifier(name) = part {
                    read.insert(name.clone());
                }
            });
        }
        if read.iter().any(|name| self.written_by_literals.contains(name)) {
            return at;
        }
        let views = hoisted.iter().filter_map(|(local, value)| viewed_length(local, value));
        let views: Vec<(&str, &str, &str)> = views.collect();
        let mut earliest = at;
        for position in (0..at).rev() {
            let mut changes = false;
            statements_names(std::slice::from_mut(&mut before[position]), &mut |name| {
                if let Name::Written(name) | Name::Binder(name) = name {
                    changes |= read.contains(name.as_str());
                }
            });
            if changes {
                break;
            }
            let mut counted = false;
            each_expression_in_statement(&mut before[position], |value| {
                counted |= views.iter().any(|view| counts_viewed(value, view));
            });
            if counted {
                earliest = position;
            }
        }
        for statement in &mut before[earliest..] {
            each_expression_in_statement(statement, |value| {
                if let Some((_, _, local)) = views.iter().find(|view| counts_viewed(value, view)) {
                    let length = GoExpression::Field {
                        value: Box::new(GoExpression::Identifier(local.to_string())),
                        name: "Length".into(),
                    };
                    *value = GoExpression::Call { function: Box::new(length), arguments: vec![] };
                }
            });
        }
        earliest
    }

    /// The loops of the declaration's body and of every function literal in it.
    fn declaration(&mut self, declaration: &mut GoDeclaration) {
        if let GoDeclaration::Function { body, .. } = declaration {
            self.block(body);
        }
        each_expression_in_declaration(declaration, |value| {
            if let GoExpression::Function { body, .. } = value {
                self.block(body);
            }
        });
    }

    /// Replaces each length of a string the loop never changes with a new
    /// local, and returns the locals with the lengths they hold.
    fn invariant_lengths(
        &mut self,
        looped: &mut [GoStatement],
        changed: &FxHashSet<String>,
    ) -> Vec<(String, GoExpression)> {
        let mut hoisted: Vec<(String, GoExpression)> = vec![];
        let mut locals: Vec<((&'static str, String), String)> = vec![];
        for statement in looped.iter_mut() {
            each_expression_in_statement(statement, |value| {
                let Some(counted) = length_of_variable(value) else { return };
                if changed.contains(&counted.1) {
                    return;
                }
                let local = match locals.iter().find(|(length, _)| *length == counted) {
                    Some((_, local)) => local.clone(),
                    None => {
                        let local = self.fresh(format!("{}Length", counted.1));
                        locals.push((counted, local.clone()));
                        hoisted.push((local.clone(), value.clone()));
                        local
                    }
                };
                *value = GoExpression::Identifier(local);
            });
        }
        hoisted
    }

    fn views(
        &mut self,
        looped: &mut Vec<GoStatement>,
        changed: &FxHashSet<String>,
    ) -> Vec<(String, GoExpression)> {
        let locals = self.locals;
        view_invariant_strings(looped, changed, locals, &mut |base| self.fresh(base))
    }

    /// The variables a loop, its binders included, may change.
    fn changed(&self, looped: &mut GoStatement) -> FxHashSet<String> {
        let mut changed = self.written_by_literals.clone();
        let looped = std::slice::from_mut(looped);
        statements_names(looped, &mut |name| {
            if let Name::Written(name) | Name::Binder(name) = name {
                changed.insert(name.clone());
            }
        });
        if let [GoStatement::Loop(body) | GoStatement::LabeledLoop { body, .. }] = looped {
            for carried in carried_unchanged(body, &self.written_by_literals) {
                changed.remove(&carried);
            }
        }
        changed
    }

    fn fresh(&mut self, base: String) -> String {
        let candidate = numbered(&base, |name| self.names.contains(name) || (self.taken)(name));
        self.names.insert(candidate.clone());
        candidate
    }
}

/// The variables written inside the declaration's function literals.
pub(super) fn written_by_literals(declaration: &mut GoDeclaration) -> FxHashSet<String> {
    let mut written = FxHashSet::default();
    each_expression_in_declaration(declaration, |value| {
        let GoExpression::Function { body, .. } = value else { return };
        statements_names(body, &mut |name| {
            if let Name::Written(name) = name {
                written.insert(name.clone());
            }
        });
    });
    written
}

/// When `value` counts a variable's length in full, the variable and what
/// the count is, named by the function that counts it up to a limit.
fn length_of_variable(value: &GoExpression) -> Option<(&'static str, String)> {
    let GoExpression::Call { function, arguments } = value else { return None };
    let [GoExpression::Identifier(string)] = arguments.as_slice() else { return None };
    Some((counted_up_to(function)?, string.clone()))
}

fn viewed_length<'h>(
    local: &'h str,
    value: &'h GoExpression,
) -> Option<(&'h str, &'h str, &'h str)> {
    let GoExpression::Call { function, arguments } = value else { return None };
    // `prim.UTF16WithASCII(textASCII, text)` views the text it is given last.
    let Some(GoExpression::Identifier(string)) = arguments.last() else { return None };
    let counted = match () {
        _ if function.is_qualified(GoPackage::Prim, "UTF16") => "CodeUnitLength",
        _ if function.is_qualified(GoPackage::Prim, "UTF16WithASCII") => "CodeUnitLength",
        _ if function.is_qualified(GoPackage::Direct, "CodePoints") => "CodePointLength",
        _ => return None,
    };
    Some((counted, string, local))
}

fn counts_viewed(value: &GoExpression, (counted, string, _): &(&str, &str, &str)) -> bool {
    let GoExpression::Call { function, arguments } = value else { return false };
    let [GoExpression::Identifier(argument)] = arguments.as_slice() else { return false };
    let counts = function.is_qualified(GoPackage::Prim, counted)
        || function.is_qualified(GoPackage::Direct, counted);
    counts && argument == string
}
