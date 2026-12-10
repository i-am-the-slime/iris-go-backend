use super::aliases::{Guarded, is_named, mentions};
use crate::go_traversal::{self, Walk};
use crate::syntax::{GoDeclaration, GoExpression, GoStatement};
use rayon::prelude::*;

pub(super) fn update_in_place(declarations: &mut [GoDeclaration]) {
    declarations.par_iter_mut().for_each(|declaration| {
        let guarded = Guarded::of(declaration);
        go_traversal::each_block_in_declaration(declaration, |block| {
            let mut position = 0;
            while position < block.len() {
                if !update_at(block, position, &guarded) && !take_over_at(block, position, &guarded)
                {
                    position += 1;
                }
            }
        });
    });
}

fn update_at(block: &mut Vec<GoStatement>, position: usize, guarded: &Guarded) -> bool {
    let Some((copy, source)) = defined_copy(&block[position]) else { return false };
    if guarded.mentioned_in_literal(&copy) || guarded.mentioned_in_literal(&source) {
        return false;
    }
    if !guarded.is_local(&source) {
        return false;
    }
    let mut written: Vec<String> = vec![];
    let mut end = position + 1;
    while let Some((field, value)) =
        block.get(end).and_then(|statement| assigned_field(statement, &copy))
    {
        let reads = SourceReads::of(value, &source);
        if reads.copy || reads.whole || reads.fields.iter().any(|read| written.contains(read)) {
            return false;
        }
        written.push(field.to_string());
        end += 1;
    }
    let closes = |statement: &GoStatement| assigns_back(statement, &source, &copy);
    if written.is_empty() || !block.get(end).is_some_and(closes) {
        return false;
    }
    if block[end + 1..].iter_mut().any(|statement| mentions(statement, &copy)) {
        return false;
    }
    block.remove(end);
    block.remove(position);
    for statement in &mut block[position..end - 1] {
        retarget(statement, &source);
    }
    true
}

/// `copy := source`, where `source` is a local of the same block that is not
/// read again but by the copy's field updates, each before its field is
/// written, makes `source` itself the copy: updates of the copy write into the
/// local nobody reads again.
fn take_over_at(block: &mut Vec<GoStatement>, position: usize, guarded: &Guarded) -> bool {
    let Some((copy, source)) = defined_copy(&block[position]) else { return false };
    if guarded.mentioned_in_literal(&copy) || guarded.mentioned_in_literal(&source) {
        return false;
    }
    let defines_source = |statement: &GoStatement| match statement {
        GoStatement::Define { names, .. } => names.contains(&source),
        GoStatement::Variable { name, .. } => *name == source,
        _ => false,
    };
    if !block[..position].iter().any(defines_source) {
        return false;
    }
    let mut written: Vec<String> = vec![];
    let mut end = position + 1;
    while let Some((field, value)) =
        block.get(end).and_then(|statement| assigned_field(statement, &copy))
    {
        let reads = SourceReads::of(value, &source);
        if reads.whole || reads.fields.iter().any(|read| written.contains(read)) {
            return false;
        }
        written.push(field.to_string());
        end += 1;
    }
    if block[end..].iter_mut().any(|statement| mentions(statement, &source)) {
        return false;
    }
    block.remove(position);
    let mut renamed = Renamed { from: &copy, to: &source, hidden: 0 };
    for statement in &mut block[position..] {
        renamed.statement(statement);
    }
    true
}

/// Renames the copy to its source where the name still means the copy: not inside a function
/// literal, where no copy is free (`Guarded`) and the name is its own parameter or local, and not
/// past a definition of the same name in a nested block.
struct Renamed<'n> {
    from: &'n str,
    to: &'n str,
    /// How many enclosing scopes define the name again; 0 while it is the copy.
    hidden: usize,
}

impl Renamed<'_> {
    fn hiding(&mut self, names: &[String], walk: impl FnOnce(&mut Self)) {
        let hides = names.iter().any(|name| name == self.from);
        self.hidden += usize::from(hides);
        walk(self);
        self.hidden -= usize::from(hides);
    }
}

impl Walk for Renamed<'_> {
    fn block(&mut self, body: &mut Vec<GoStatement>) {
        let outer = self.hidden;
        for statement in body.iter_mut() {
            self.statement(statement);
            let defines = match statement {
                GoStatement::Define { names, .. } => names.iter().any(|name| name == self.from),
                GoStatement::Variable { name, .. } => name == self.from,
                _ => false,
            };
            self.hidden += usize::from(defines);
        }
        self.hidden = outer;
    }

    fn statement(&mut self, statement: &mut GoStatement) {
        match statement {
            GoStatement::Range { index, element, iterable, body } => {
                self.expression(iterable);
                let names: Vec<String> = index.iter().chain([&*element]).cloned().collect();
                self.hiding(&names, |renamed| renamed.block(body));
            }
            GoStatement::Counting { variable, start, end, body } => {
                self.expression(start);
                self.expression(end);
                let variable = variable.clone();
                self.hiding(&[variable], |renamed| renamed.block(body));
            }
            GoStatement::CountingDown { variable, start, body } => {
                self.expression(start);
                let variable = variable.clone();
                self.hiding(&[variable], |renamed| renamed.block(body));
            }
            GoStatement::IfAssert { name, value, then, .. } => {
                self.expression(value);
                let name = name.clone();
                self.hiding(&[name], |renamed| renamed.block(then));
            }
            _ => go_traversal::statement(self, statement),
        }
    }

    fn expression(&mut self, expression: &mut GoExpression) {
        match expression {
            GoExpression::Function { .. } => {}
            _ if self.hidden == 0 && is_named(expression, self.from) => {
                *expression = GoExpression::Identifier(self.to.to_string());
            }
            _ => go_traversal::expression(self, expression),
        }
    }
}

fn defined_copy(statement: &GoStatement) -> Option<(String, String)> {
    let GoStatement::Define { names, values } = statement else { return None };
    let ([copy], [GoExpression::Identifier(source)]) = (names.as_slice(), values.as_slice()) else {
        return None;
    };
    (copy != source && source != "nil").then(|| (copy.clone(), source.clone()))
}

fn assigned_field<'s>(
    statement: &'s GoStatement,
    copy: &str,
) -> Option<(&'s str, &'s GoExpression)> {
    let GoStatement::Assign { targets, values } = statement else { return None };
    let [GoExpression::Field { value, name }] = targets.as_slice() else { return None };
    let [assigned] = values.as_slice() else { return None };
    is_named(value, copy).then_some((name.as_str(), assigned))
}

fn assigns_back(statement: &GoStatement, source: &str, copy: &str) -> bool {
    let GoStatement::Assign { targets, values } = statement else { return false };
    let ([target], [value]) = (targets.as_slice(), values.as_slice()) else { return false };
    is_named(target, source) && is_named(value, copy)
}

fn retarget(statement: &mut GoStatement, source: &str) {
    let GoStatement::Assign { targets, .. } = statement else { unreachable!("a field update") };
    let [GoExpression::Field { value, .. }] = targets.as_mut_slice() else {
        unreachable!("invariant violated: an update assigns one field")
    };
    **value = GoExpression::Identifier(source.to_string());
}

struct SourceReads<'a> {
    source: &'a str,
    copy: bool,
    whole: bool,
    fields: Vec<String>,
}

impl<'a> SourceReads<'a> {
    fn of(value: &GoExpression, source: &'a str) -> SourceReads<'a> {
        let mut reads = SourceReads { source, copy: false, whole: false, fields: vec![] };
        let mut value = value.clone();
        reads.expression(&mut value);
        reads
    }
}

impl Walk for SourceReads<'_> {
    fn expression(&mut self, value: &mut GoExpression) {
        match value {
            GoExpression::Field { value: inner, name } if is_named(inner, self.source) => {
                self.fields.push(name.clone());
            }
            GoExpression::Identifier(name) if name == self.source => self.whole = true,
            _ => go_traversal::expression(self, value),
        }
    }
}
