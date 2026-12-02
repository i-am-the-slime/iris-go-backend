//! A string that a branch picks only to be appended to a byte buffer is appended in each branch,
//! so that a branch that joins it, such as a field quoted when it holds a comma, appends the parts
//! instead of building the joined string first:
//!
//! ```go
//! var field string
//! if prim.CodeUnitContains(",", name) {
//!     field = "\"" + name + "\""
//! } else {
//!     field = name
//! }
//! buffer = append(prim.AppendString(append(buffer, id...), field), ',')
//! ```
//!
//! becomes
//!
//! ```go
//! buffer = append(buffer, id...)
//! if prim.CodeUnitContains(",", name) {
//!     buffer = prim.AppendString(append(buffer, '"'), name)
//!     buffer = append(buffer, '"')
//! } else {
//!     buffer = prim.AppendString(buffer, name)
//! }
//! buffer = append(buffer, ',')
//! ```
//!
//! The string is declared right before the branches, which end by setting it, and the append
//! that follows them is the only other place that mentions it. The appends before it in the
//! chain now run before the branches: they read only locals the branches leave alone, and do no
//! work that could fail or see memory the branches change.

use rustc_hash::FxHashSet;

use super::super::aliases::{mentions, writes};
use super::super::strings::{appended_to_buffer, flatten, only_writes_text};
use crate::go_traversal::{self, Walk, each_block_in_declaration};
use crate::syntax::{GoBuiltin, GoDeclaration, GoExpression, GoPackage, GoStatement, GoType};

/// Appends each string a branch picks only for an append to a buffer in the branch instead;
/// whether any was, which may need `prim` imported.
pub(in super::super) fn append_branch_values(declarations: &mut [GoDeclaration]) -> bool {
    let mut moved_any = false;
    for declaration in declarations {
        each_block_in_declaration(declaration, |block| {
            let mut position = 0;
            while position < block.len() {
                position = match Moved::at(block, position) {
                    Some(moved) => {
                        moved_any = true;
                        moved.replace(block, position)
                    }
                    None => position + 1,
                };
            }
        });
    }
    moved_any
}

/// The statements that replace a string's declaration, its branches and the append of it.
struct Moved {
    /// Where the string is declared.
    declared: usize,
    branches: GoStatement,
    before: Option<GoStatement>,
    after: Option<GoStatement>,
}

impl Moved {
    fn at(block: &mut [GoStatement], position: usize) -> Option<Moved> {
        let (buffer, steps) = append_chain(&block[position])?;
        let branched = previous(block, position)?;
        let declared = previous(block, branched)?;
        let GoStatement::Variable { name, type_: GoType::String, value: None } = &block[declared]
        else {
            return None;
        };
        let picked = name.clone();
        let step = steps.iter().position(|step| step.appends(&picked))?;
        let mentioned = |steps: &[Step]| steps.iter().filter(|step| step.mentions(&picked)).count();
        if mentioned(&steps) != 1
            || block[position + 1..].iter_mut().any(|statement| mentions(statement, &picked))
        {
            return None;
        }
        let mut branches = block[branched].clone();
        if mentions(&mut branches, &buffer) || takes_an_address(&mut branches) {
            return None;
        }
        let (earlier, later) = steps.split_at(step);
        if !earlier.iter().all(|step| step.reads_only_locals_left_alone(&mut branches)) {
            return None;
        }
        if !append_in_branches(&mut branches, &picked, &buffer) || mentions(&mut branches, &picked)
        {
            return None;
        }
        Some(Moved {
            declared,
            branches,
            before: appended(&buffer, earlier),
            after: appended(&buffer, &later[1..]),
        })
    }

    /// Puts the appends before the string, its branches and the appends after it where the
    /// declaration, the branches and the append at `position` were; the position to go on at: the
    /// appends before, which another string picked right before them may join, or past the rest.
    fn replace(self, block: &mut Vec<GoStatement>, position: usize) -> usize {
        let Moved { declared, branches, before, after } = self;
        let has_before = before.is_some();
        let replaced: Vec<GoStatement> =
            [before, Some(branches), after].into_iter().flatten().collect();
        let added = replaced.len();
        block.splice(declared..=position, replaced);
        match has_before {
            true => declared,
            false => declared + added,
        }
    }
}

/// The statement before `position`, past `//line` directives.
fn previous(block: &[GoStatement], position: usize) -> Option<usize> {
    (0..position).rev().find(|&before| !matches!(block[before], GoStatement::Line(_)))
}

/// One call of an append chain: the function and the arguments after the buffer.
#[derive(Clone)]
struct Step {
    function: GoExpression,
    arguments: Vec<GoExpression>,
}

impl Step {
    /// Whether the step appends the whole string `name`: `append(buffer, name...)` or
    /// `prim.AppendString(buffer, name)`.
    fn appends(&self, name: &str) -> bool {
        let named = |value: &GoExpression| is_named(value, name);
        match self.arguments.as_slice() {
            [GoExpression::Spread(value)] => {
                self.function.is_builtin(GoBuiltin::Append) && named(value)
            }
            [value] => self.function.is_qualified(GoPackage::Prim, "AppendString") && named(value),
            _ => false,
        }
    }

    fn mentions(&self, name: &str) -> bool {
        let mut found = Found { name, found: false };
        self.arguments.iter().cloned().for_each(|mut argument| found.expression(&mut argument));
        found.found
    }

    /// Whether the step only appends, reading nothing but locals the branches do not write
    /// through work that cannot fail, so that it may run before them.
    fn reads_only_locals_left_alone(&self, branches: &mut GoStatement) -> bool {
        let mut read = Read { names: FxHashSet::default(), plain: only_appends(&self.function) };
        self.arguments.iter().cloned().for_each(|mut argument| read.expression(&mut argument));
        read.plain && read.names.iter().all(|name| !writes(branches, name))
    }

    fn applied(&self, buffer: GoExpression) -> GoExpression {
        let arguments = std::iter::once(buffer).chain(self.arguments.iter().cloned()).collect();
        GoExpression::Call { function: Box::new(self.function.clone()), arguments }
    }
}

/// Whether a call of the function only appends to the buffer it is given: Go's `append`, or one of
/// the appends of `prim` and `strconv`.
fn only_appends(function: &GoExpression) -> bool {
    function.is_builtin(GoBuiltin::Append)
        || matches!(function.name_in(GoPackage::Prim), Some("AppendString" | "AppendRune"))
        || function.name_in(GoPackage::Strconv).is_some_and(|name| name.starts_with("Append"))
}

fn is_named(value: &GoExpression, name: &str) -> bool {
    matches!(value.unattributed(), GoExpression::Identifier(found) if found == name)
}

/// `buffer = f(g(buffer, a), b)`: the buffer and the steps in the order they append.
fn append_chain(statement: &GoStatement) -> Option<(String, Vec<Step>)> {
    let GoStatement::Assign { targets, values } = statement else { return None };
    let ([target], [value]) = (targets.as_slice(), values.as_slice()) else { return None };
    let GoExpression::Identifier(buffer) = target.unattributed() else { return None };
    let mut steps = vec![];
    let mut chained = value.unattributed();
    while let GoExpression::Call { function, arguments } = chained {
        let (first, rest) = arguments.split_first()?;
        steps.push(Step { function: function.as_ref().clone(), arguments: rest.to_vec() });
        chained = first.unattributed();
    }
    let rooted = matches!(chained, GoExpression::Identifier(name) if name == buffer);
    if !rooted || steps.is_empty() {
        return None;
    }
    steps.reverse();
    Some((buffer.clone(), steps))
}

fn appended(buffer: &str, steps: &[Step]) -> Option<GoStatement> {
    if steps.is_empty() {
        return None;
    }
    let buffer_expression = || GoExpression::Identifier(buffer.to_string());
    let value = steps.iter().fold(buffer_expression(), |chain, step| step.applied(chain));
    Some(GoStatement::Assign { targets: vec![buffer_expression()], values: vec![value] })
}

/// Turns the assignment of `picked` that ends each branch into appends of what it assigns;
/// whether every branch ends in one.
fn append_in_branches(statement: &mut GoStatement, picked: &str, buffer: &str) -> bool {
    let GoStatement::If { then, otherwise, .. } = statement else { return false };
    append_at_end(then, picked, buffer) && append_at_end(otherwise, picked, buffer)
}

fn append_at_end(branch: &mut [GoStatement], picked: &str, buffer: &str) -> bool {
    let Some(last) = branch.last_mut() else { return false };
    if let GoStatement::If { .. } = last {
        return append_in_branches(last, picked, buffer);
    }
    let GoStatement::Assign { targets, values } = last else { return false };
    let ([target], [value]) = (targets.as_slice(), values.as_slice()) else { return false };
    if !matches!(target.unattributed(), GoExpression::Identifier(name) if name == picked) {
        return false;
    }
    let mut parts = vec![];
    flatten(value.unattributed().clone(), &mut parts);
    let buffer_expression = || GoExpression::Identifier(buffer.to_string());
    let value = parts.into_iter().fold(buffer_expression(), appended_to_buffer);
    *last = GoStatement::Assign { targets: vec![buffer_expression()], values: vec![value] };
    true
}

fn takes_an_address(statement: &mut GoStatement) -> bool {
    let mut taken = false;
    go_traversal::each_expression_in_statement(statement, |expression| {
        taken |= matches!(expression, GoExpression::Address(_) | GoExpression::Function { .. });
    });
    taken
}

struct Found<'n> {
    name: &'n str,
    found: bool,
}

impl Walk for Found<'_> {
    fn expression(&mut self, value: &mut GoExpression) {
        if matches!(value, GoExpression::Identifier(name) if name == self.name) {
            self.found = true;
        }
        go_traversal::expression(self, value);
    }
}

/// The locals an expression reads, and whether it reads nothing else: no field, element or
/// pointer, and calls only of functions that show or join text.
struct Read {
    names: FxHashSet<String>,
    plain: bool,
}

impl Walk for Read {
    fn expression(&mut self, value: &mut GoExpression) {
        match value {
            GoExpression::Identifier(name) => {
                self.names.insert(name.clone());
            }
            GoExpression::String(_)
            | GoExpression::Integer(_)
            | GoExpression::Rune(_)
            | GoExpression::Boolean(_) => {}
            GoExpression::Binary { .. }
            | GoExpression::Spread(_)
            | GoExpression::Conversion { .. }
            | GoExpression::Attributed { .. } => go_traversal::expression(self, value),
            GoExpression::Call { function, arguments } if only_writes_text(function) => {
                arguments.iter_mut().for_each(|argument| self.expression(argument));
            }
            _ => self.plain = false,
        }
    }
}
