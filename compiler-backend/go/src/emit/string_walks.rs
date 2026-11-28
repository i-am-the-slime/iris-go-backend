use rustc_hash::FxHashSet;

use super::builders::Worker;
use super::{binary, builtin_call, call, identifier_expression};
use crate::go_traversal::{self, Walk, each_expression_in_statement};
use crate::naming::numbered;
use crate::syntax::{
    DeclarationNames, GoBinaryOperator, GoBuiltin, GoCase, GoDeclaration, GoExpression, GoPackage,
    GoStatement, GoType, Name, statements_names,
};

pub fn walk_strings_by_offset(
    declarations: &mut Vec<GoDeclaration>,
    names: &mut Vec<DeclarationNames>,
    taken: &dyn Fn(&str) -> bool,
) -> Vec<Worker> {
    let mut workers = vec![];
    let mut added: FxHashSet<String> = FxHashSet::default();
    let mut index = 0;
    while index < declarations.len() {
        let local = &names[index].names;
        let fresh = |base: &str| {
            numbered(base, |name| taken(name) || added.contains(name) || local.contains(name))
        };
        let Some(split) = Split::of(&mut declarations[index], &names[index], &fresh) else {
            index += 1;
            continue;
        };
        let Split { entry, walker, wide } = split;
        declarations[index] = entry;
        names[index] = declarations[index].declared_names();
        let builder = declarations[index].name().unwrap_or_default().to_string();
        let mut position = index + 1;
        for mut declaration in [Some(walker), wide].into_iter().flatten() {
            let name = declaration.name().unwrap_or_default().to_string();
            added.insert(name.clone());
            workers.push(Worker { name, builder: builder.clone() });
            names.insert(position, declaration.declared_names());
            declarations.insert(position, declaration);
            position += 1;
        }
        index = position;
    }
    workers
}

struct Split {
    entry: GoDeclaration,
    walker: GoDeclaration,
    wide: Option<GoDeclaration>,
}

impl Split {
    fn of(
        declaration: &mut GoDeclaration,
        names: &DeclarationNames,
        fresh: &dyn Fn(&str) -> String,
    ) -> Option<Split> {
        let GoDeclaration::Function { name, parameters, result, body } = declaration else {
            return None;
        };
        let strings = parameters.iter().enumerate();
        let strings = strings.filter(|(_, (_, type_))| *type_ == GoType::String);
        let strings = strings.map(|(position, (text, _))| (position, text.clone()));
        let strings: Vec<(usize, String)> = strings.collect();
        for (position, text) in strings {
            let Some(looped) = walkable(body, &text) else { continue };
            let offset = numbered(&format!("{text}At"), |taken| names.names.contains(taken));
            let walked = Walked {
                function: name,
                parameters,
                position,
                text,
                offset,
                walker: fresh(&format!("{name}At")),
            };
            let mut walker_body = body.clone();
            let mut rewrite = Rewrite::new(&walked, looped, &mut walker_body);
            let top = top_block(&mut walker_body, looped);
            let Some(guarded) = walked.guarded_test(top) else { continue };
            rewrite.top_block(top, guarded);
            if rewrite.advances == 0 {
                continue;
            }
            rewrite.drop_unused_tails(&mut walker_body);
            let mut original_body = body.clone();
            walked.retarget_calls_to_walker(&mut original_body);
            let (entry_body, wide) = match looped {
                true => {
                    let wide = GoDeclaration::Function {
                        name: fresh(&format!("{name}Wide")),
                        parameters: parameters.clone(),
                        result: result.clone(),
                        body: original_body,
                    };
                    (walked.started_body(result), Some(wide))
                }
                false => (original_body, None),
            };
            let wide_name = wide.as_ref().and_then(GoDeclaration::name).unwrap_or(name);
            walked.hand_over(&mut top_block(&mut walker_body, looped)[guarded], wide_name, result);
            let mut walker_parameters = parameters.clone();
            walker_parameters.insert(position + 1, (walked.offset.clone(), GoType::Int));
            let walker = GoDeclaration::Function {
                name: walked.walker.clone(),
                parameters: walker_parameters,
                result: result.clone(),
                body: walker_body,
            };
            let entry = GoDeclaration::Function {
                name: name.clone(),
                parameters: parameters.clone(),
                result: result.clone(),
                body: entry_body,
            };
            return Some(Split { entry, walker, wide });
        }
        None
    }
}

struct Walked<'a> {
    function: &'a str,
    parameters: &'a [(String, GoType)],
    position: usize,
    text: String,
    offset: String,
    walker: String,
}

impl Walked<'_> {
    fn text(&self) -> GoExpression {
        identifier_expression(&self.text)
    }

    fn offset(&self) -> GoExpression {
        identifier_expression(&self.offset)
    }

    fn next_offset(&self) -> GoExpression {
        binary(GoBinaryOperator::Add, self.offset(), GoExpression::Integer(1))
    }

    fn rest_from(&self, offset: GoExpression) -> GoExpression {
        let low = Some(Box::new(offset));
        GoExpression::Slice { value: Box::new(self.text()), low, high: None }
    }

    fn unit_at_offset(&self) -> GoExpression {
        GoExpression::Index { value: Box::new(self.text()), index: Box::new(self.offset()) }
    }

    fn compared_with_end(&self, operator: GoBinaryOperator) -> GoExpression {
        let unsigned = |value| GoExpression::Conversion {
            type_: GoType::Named("uint".into()),
            value: Box::new(value),
        };
        let end = builtin_call(GoBuiltin::Len, vec![self.text()]);
        binary(operator, unsigned(self.offset()), unsigned(end))
    }

    fn calls_itself(&self, function: &GoExpression, arguments: &[GoExpression]) -> bool {
        matches!(function.unattributed(), GoExpression::Identifier(name) if name == self.function)
            && arguments.len() == self.parameters.len()
    }

    fn call_walker(
        &self,
        mut arguments: Vec<GoExpression>,
        text: GoExpression,
        offset: GoExpression,
    ) -> GoExpression {
        arguments[self.position] = text;
        arguments.insert(self.position + 1, offset);
        call(identifier_expression(&self.walker), arguments)
    }

    fn retarget_calls_to_walker(&self, body: &mut [GoStatement]) {
        for statement in body {
            each_expression_in_statement(statement, |value| {
                let GoExpression::Call { function, arguments } = value else { return };
                if !self.calls_itself(function, arguments) {
                    return;
                }
                let text = arguments[self.position].clone();
                let arguments = std::mem::take(arguments);
                *value = self.call_walker(arguments, text, GoExpression::Integer(0));
            });
        }
    }

    fn parameter_arguments(&self) -> Vec<GoExpression> {
        self.parameters.iter().map(|(name, _)| identifier_expression(name)).collect()
    }

    fn started_body(&self, result: &Option<GoType>) -> Vec<GoStatement> {
        let arguments = self.parameter_arguments();
        let started = self.call_walker(arguments, self.text(), GoExpression::Integer(0));
        match result {
            Some(_) => vec![GoStatement::Return(Some(started))],
            None => vec![GoStatement::Expression(started)],
        }
    }

    fn hand_over(&self, guarded: &mut GoStatement, callee: &str, result: &Option<GoType>) {
        let mut arguments = self.parameter_arguments();
        arguments[self.position] = self.rest_from(self.offset());
        let handed = call(identifier_expression(callee), arguments);
        let then = match result {
            Some(_) => vec![GoStatement::Return(Some(handed))],
            None => vec![GoStatement::Expression(handed), GoStatement::Return(None)],
        };
        let wide = binary(
            GoBinaryOperator::GreaterThanOrEqual,
            self.unit_at_offset(),
            GoExpression::Integer(0x80),
        );
        let ended = self.compared_with_end(GoBinaryOperator::GreaterThanOrEqual);
        let GoStatement::If { condition, then: within, otherwise } = guarded else {
            unreachable!("invariant violated: the guarded test of a walk is an if")
        };
        let nonempty = if *condition == ended { otherwise } else { within };
        nonempty.insert(0, GoStatement::If { condition: wide, then, otherwise: vec![] });
    }

    fn is_text(&self, value: &GoExpression) -> bool {
        matches!(value.unattributed(), GoExpression::Identifier(name) if *name == self.text)
    }

    fn emptiness(&self, condition: &GoExpression) -> Option<GoBinaryOperator> {
        let GoExpression::Binary { operator, left, right } = condition.unattributed() else {
            return None;
        };
        let empty = |side: &GoExpression| matches!(side.unattributed(), GoExpression::String(text) if text.is_empty());
        let compared = (self.is_text(left) && empty(right)) || (empty(left) && self.is_text(right));
        match operator {
            GoBinaryOperator::Equal if compared => Some(GoBinaryOperator::GreaterThanOrEqual),
            GoBinaryOperator::NotEqual if compared => Some(GoBinaryOperator::LessThan),
            _ => None,
        }
    }

    fn tests_emptiness(&self, statement: &GoStatement) -> bool {
        match statement {
            GoStatement::Switch { value: Some(value), cases, default: Some(_) } => {
                self.is_text(value) && is_empty_case(cases)
            }
            GoStatement::If { condition, .. } => self.emptiness(condition).is_some(),
            _ => false,
        }
    }

    fn guarded_test(&self, top: &[GoStatement]) -> Option<usize> {
        for (position, statement) in top.iter().enumerate() {
            match statement {
                statement if self.tests_emptiness(statement) => return Some(position),
                GoStatement::Line(_) | GoStatement::Variable { value: None, .. } => {}
                GoStatement::Define { values, .. } if values.iter().all(is_plain) => {}
                _ => return None,
            }
        }
        None
    }
}

fn is_plain(value: &GoExpression) -> bool {
    match value {
        GoExpression::Identifier(_)
        | GoExpression::Qualified { .. }
        | GoExpression::Integer(_)
        | GoExpression::Float(_)
        | GoExpression::String(_)
        | GoExpression::Rune(_)
        | GoExpression::Boolean(_) => true,
        GoExpression::Field { value, .. } | GoExpression::Attributed { value, .. } => {
            is_plain(value)
        }
        _ => false,
    }
}

fn looped_body(body: &mut [GoStatement]) -> Option<&mut Vec<GoStatement>> {
    let unlined = |statement: &&mut GoStatement| !matches!(statement, GoStatement::Line(_));
    let mut statements = body.iter_mut().filter(unlined);
    match (statements.next(), statements.next()) {
        (Some(GoStatement::Loop(inner)), None) => Some(inner),
        _ => None,
    }
}

fn top_block(body: &mut Vec<GoStatement>, looped: bool) -> &mut Vec<GoStatement> {
    if !looped {
        return body;
    }
    looped_body(body).unwrap_or_else(|| unreachable!("invariant violated: a looped walk loops"))
}

fn walkable(body: &mut [GoStatement], text: &str) -> Option<bool> {
    let mut bound = false;
    let mut written = 0;
    statements_names(body, &mut |name| match name {
        Name::Binder(name) => bound |= name == text,
        Name::Written(name) if name == text => written += 1,
        _ => {}
    });
    if bound {
        return None;
    }
    if written == 0 {
        return Some(false);
    }
    let inner = looped_body(body)?;
    (written == assignments_outside_nested_loops(inner, text)).then_some(true)
}

fn assignments_outside_nested_loops(body: &[GoStatement], text: &str) -> usize {
    let in_block = |block: &[GoStatement]| assignments_outside_nested_loops(block, text);
    let assigns_text = |target: &&GoExpression| assigns(target, text);
    let assignments = body.iter().map(|statement| match statement {
        GoStatement::Assign { targets, .. } => targets.iter().filter(assigns_text).count(),
        GoStatement::If { then, otherwise, .. } => in_block(then) + in_block(otherwise),
        GoStatement::Switch { cases, default, .. } => {
            let cases: usize = cases.iter().map(|case| in_block(&case.body)).sum();
            cases + default.as_ref().map_or(0, |default| in_block(&default.body))
        }
        _ => 0,
    });
    assignments.sum()
}

fn assigns(target: &GoExpression, text: &str) -> bool {
    matches!(target, GoExpression::Identifier(name) if name == text)
}

fn is_empty_case(cases: &[GoCase]) -> bool {
    matches!(cases, [case] if matches!(case.values.as_slice(),
        [GoExpression::String(empty)] if empty.is_empty()))
}

struct Rewrite<'w, 'a> {
    walked: &'w Walked<'a>,
    looped: bool,
    nonempty: bool,
    defined_once: FxHashSet<String>,
    tails: FxHashSet<String>,
    defined_tails: FxHashSet<String>,
    advances: usize,
}

impl<'w, 'a> Rewrite<'w, 'a> {
    fn new(walked: &'w Walked<'a>, looped: bool, body: &mut [GoStatement]) -> Rewrite<'w, 'a> {
        let mut defined: FxHashSet<String> = FxHashSet::default();
        let mut defined_again: FxHashSet<String> = FxHashSet::default();
        statements_names(body, &mut |name| {
            if let Name::Binder(name) = name
                && !defined.insert(name.clone())
            {
                defined_again.insert(name.clone());
            }
        });
        let defined_once = defined.difference(&defined_again).cloned().collect();
        Rewrite {
            walked,
            looped,
            nonempty: false,
            defined_once,
            tails: FxHashSet::default(),
            defined_tails: FxHashSet::default(),
            advances: 0,
        }
    }

    fn is_text(&self, value: &GoExpression) -> bool {
        self.walked.is_text(value)
    }

    fn emptiness(&self, condition: &GoExpression) -> Option<GoBinaryOperator> {
        self.walked.emptiness(condition)
    }

    fn first_unit_call(&self, value: &GoExpression, function: &str, count: i64) -> bool {
        let GoExpression::Call { function: called, arguments } = value.unattributed() else {
            return false;
        };
        called.is_qualified(GoPackage::Prim, function)
            && matches!(arguments.as_slice(), [GoExpression::Integer(at), text]
                if *at == count && self.is_text(text))
    }

    fn drops_first_unit(&self, value: &GoExpression) -> bool {
        self.first_unit_call(value, "CodeUnitDrop", 1)
    }

    fn reads_first_unit(&self, value: &GoExpression) -> bool {
        self.first_unit_call(value, "CharAt", 0)
    }

    fn advancing(&self, value: &GoExpression) -> bool {
        match value.unattributed() {
            GoExpression::Identifier(name) => self.tails.contains(name),
            value => self.nonempty && self.drops_first_unit(value),
        }
    }

    fn walked_text(&mut self, mut value: GoExpression) -> (GoExpression, GoExpression) {
        if self.advancing(&value) {
            self.advances += 1;
            return (self.walked.text(), self.walked.next_offset());
        }
        if self.is_text(&value) {
            return (self.walked.text(), self.walked.offset());
        }
        self.expression(&mut value);
        (value, GoExpression::Integer(0))
    }

    fn assign(&mut self, targets: &mut Vec<GoExpression>, values: &mut Vec<GoExpression>) {
        let pairs = std::mem::take(targets).into_iter().zip(std::mem::take(values));
        let pairs: Vec<(GoExpression, GoExpression)> = pairs.collect();
        for (mut target, mut value) in pairs {
            if !self.is_text(&target) {
                self.expression(&mut target);
                self.expression(&mut value);
                targets.push(target);
                values.push(value);
                continue;
            }
            let (text, offset) = self.walked_text(value);
            if !self.is_text(&text) {
                targets.push(target);
                values.push(text);
            }
            targets.push(self.walked.offset());
            values.push(offset);
        }
    }

    fn top_block(&mut self, top: &mut [GoStatement], guarded: usize) {
        for (position, statement) in top.iter_mut().enumerate() {
            match position == guarded {
                true => self.guarded_test(statement),
                false => self.statement(statement),
            }
        }
    }

    fn guarded_test(&mut self, statement: &mut GoStatement) {
        let (mut then, mut otherwise, then_empty) = match statement {
            GoStatement::Switch { cases, default: Some(default), .. } => {
                (std::mem::take(&mut cases[0].body), std::mem::take(&mut default.body), true)
            }
            GoStatement::If { condition, then, otherwise } => {
                let ended = Some(GoBinaryOperator::GreaterThanOrEqual);
                let then_empty = self.emptiness(condition) == ended;
                (std::mem::take(then), std::mem::take(otherwise), then_empty)
            }
            _ => unreachable!("invariant violated: a guarded test tests the walked text"),
        };
        let (empty, nonempty) = match then_empty {
            true => (&mut then, &mut otherwise),
            false => (&mut otherwise, &mut then),
        };
        self.block(empty);
        self.nonempty = true;
        self.block(nonempty);
        self.nonempty = false;
        let operator = match then_empty {
            true => GoBinaryOperator::GreaterThanOrEqual,
            false => GoBinaryOperator::LessThan,
        };
        let condition = self.walked.compared_with_end(operator);
        *statement = GoStatement::If { condition, then, otherwise };
    }

    fn drop_unused_tails(&self, body: &mut Vec<GoStatement>) {
        let mut referenced: FxHashSet<String> = FxHashSet::default();
        statements_names(body, &mut |name| {
            if let Name::Reference(name) | Name::Written(name) = name {
                referenced.insert(name.clone());
            }
        });
        let defined_tails = &self.defined_tails;
        let unused = |name: &String| defined_tails.contains(name) && !referenced.contains(name);
        let mut blocks = Blocks(|block: &mut Vec<GoStatement>| {
            block.retain(|statement| match statement {
                GoStatement::Define { names, .. } => {
                    !matches!(names.as_slice(), [name] if unused(name))
                }
                _ => true,
            });
        });
        blocks.block(body);
    }
}

struct Blocks<F>(F);

impl<F: FnMut(&mut Vec<GoStatement>)> Walk for Blocks<F> {
    fn block(&mut self, body: &mut Vec<GoStatement>) {
        (self.0)(body);
        body.iter_mut().for_each(|statement| self.statement(statement));
    }
}

impl Walk for Rewrite<'_, '_> {
    fn block(&mut self, body: &mut Vec<GoStatement>) {
        let outer = self.nonempty;
        for statement in body.iter_mut() {
            let mut writes = false;
            statements_names(std::slice::from_mut(statement), &mut |name| {
                writes |= matches!(name, Name::Written(name) if *name == self.walked.text);
            });
            self.statement(statement);
            if writes {
                self.nonempty = false;
                self.tails.clear();
            }
        }
        self.nonempty = outer;
    }

    fn statement(&mut self, statement: &mut GoStatement) {
        match statement {
            GoStatement::Switch { value: Some(value), cases, default: Some(default) }
                if self.is_text(value) && is_empty_case(cases) =>
            {
                let mut then = std::mem::take(&mut cases[0].body);
                let mut otherwise = std::mem::take(&mut default.body);
                self.block(&mut then);
                self.block(&mut otherwise);
                let condition = self.walked.compared_with_end(GoBinaryOperator::GreaterThanOrEqual);
                *statement = GoStatement::If { condition, then, otherwise };
            }
            GoStatement::If { condition, then, otherwise } => {
                self.expression(condition);
                self.block(then);
                self.block(otherwise);
            }
            GoStatement::Assign { targets, values }
                if targets.len() == values.len()
                    && targets.iter().any(|target| self.is_text(target)) =>
            {
                self.assign(targets, values);
            }
            GoStatement::Define { names, values }
                if self.nonempty
                    && matches!((names.as_slice(), values.as_slice()), ([name], [value])
                        if self.defined_once.contains(name) && self.drops_first_unit(value)) =>
            {
                self.tails.insert(names[0].clone());
                self.defined_tails.insert(names[0].clone());
                values[0] = self.walked.rest_from(self.walked.next_offset());
            }
            statement => go_traversal::statement(self, statement),
        }
    }

    fn expression(&mut self, value: &mut GoExpression) {
        if self.nonempty && self.reads_first_unit(value) {
            let unit = Box::new(self.walked.unit_at_offset());
            *value = GoExpression::Conversion { type_: GoType::Rune, value: unit };
            return;
        }
        if let Some(operator) = self.emptiness(value) {
            *value = self.walked.compared_with_end(operator);
            return;
        }
        match value {
            GoExpression::Identifier(name) if *name == self.walked.text => {
                *value = self.walked.rest_from(self.walked.offset());
            }
            GoExpression::Call { function, arguments }
                if self.walked.calls_itself(function, arguments) =>
            {
                let mut arguments = std::mem::take(arguments);
                let position = self.walked.position;
                let walked = std::mem::replace(&mut arguments[position], GoExpression::Integer(0));
                for (at, argument) in arguments.iter_mut().enumerate() {
                    if at != position {
                        self.expression(argument);
                    }
                }
                let (text, offset) = self.walked_text(walked);
                *value = self.walked.call_walker(arguments, text, offset);
            }
            GoExpression::Function { body, .. } => {
                let outer = self.nonempty;
                self.nonempty = outer && !self.looped;
                self.block(body);
                self.nonempty = outer;
            }
            value => go_traversal::expression(self, value),
        }
    }
}
