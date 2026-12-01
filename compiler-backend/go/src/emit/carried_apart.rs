use super::conditions::negated;
use super::ownership::Place;
use super::{Emitter, call, conjunction, field, identifier_expression};
use crate::error::GoResult;
use crate::go_traversal::{self, Walk};
use crate::monomorphic::{Pattern, PatternKind};
use crate::syntax::{GoBinaryOperator, GoBuiltin, GoExpression, GoStatement, GoType};

pub(super) struct CarriedLoop {
    pub statements: Vec<GoStatement>,
    pub allocates: bool,
}

impl CarriedLoop {
    fn unchanged(looped: GoStatement) -> CarriedLoop {
        CarriedLoop { statements: vec![looped], allocates: false }
    }
}

impl<'q, Q> Emitter<'_, '_, 'q, Q>
where
    Q: checking::ExternalQueries,
{
    pub(super) fn carried_apart(
        &mut self,
        looped: GoStatement,
        places: &[&Place],
        absorbing: Option<&Pattern>,
        (accumulator, initial): (&str, &GoExpression),
        appended: Option<&GoExpression>,
    ) -> GoResult<CarriedLoop> {
        let Some(absorbing) = absorbing else { return Ok(CarriedLoop::unchanged(looped)) };
        let kind = &absorbing.kind;
        let PatternKind::Constructor { data, constructor: absorbing_constructor, .. } = kind else {
            return Ok(CarriedLoop::unchanged(looped));
        };
        let layout = self.data_layout(data)?;
        if layout.boxed || layout.constructors.len() != 2 {
            return Ok(CarriedLoop::unchanged(looped));
        }
        let kept_constructor = 1 - absorbing_constructor;
        let (constructor, go_field) = match places {
            [Place::Constructor { constructor, index: 0, go_field }] => (constructor, go_field),
            [] => match layout.constructors[kept_constructor].fields.as_slice() {
                [(go_field, _)] => (&kept_constructor, go_field),
                _ => return Ok(CarriedLoop::unchanged(looped)),
            },
            _ => return Ok(CarriedLoop::unchanged(looped)),
        };
        if absorbing_constructor == constructor
            || layout.constructors[*constructor].fields.len() != 1
        {
            return Ok(CarriedLoop::unchanged(looped));
        }
        let mut tests = vec![];
        self.pattern_tests(absorbing, identifier_expression(accumulator), &mut tests, &mut vec![])?;
        let Some(absorbed) = conjunction(tests) else { return Ok(CarriedLoop::unchanged(looped)) };
        let scalar = self.temporary("carried");
        let kept = self.construct(data, *constructor, vec![identifier_expression(&scalar)])?;
        let absorbed_fields = layout.constructors[*absorbing_constructor].fields.len();
        let placeholders = vec![identifier_expression(&scalar); absorbed_fields];
        let absorbing_value = self.construct(data, *absorbing_constructor, placeholders)?;
        let mut apart = Apart {
            accumulator,
            copies: vec![],
            field: go_field,
            scalar: &scalar,
            kept: &kept,
            absorbing: &absorbing_value,
            intact: true,
            in_function: false,
        };
        let mut rewritten = looped.clone();
        apart.statement(&mut rewritten);
        if !apart.intact {
            return Ok(CarriedLoop::unchanged(looped));
        }
        let leaving = Leaving {
            accumulator,
            absorbed: &absorbed,
            value: &absorbing_value,
            placeholder: &scalar,
        };
        let started = kept_argument(&kept, initial, &scalar);
        let leaves = match loop_body(&mut rewritten) {
            Some(body) => leaving.leave_once_absorbed(body, started.is_some()),
            None => false,
        };
        let allocation = match (appended, &started) {
            (Some(count), Some(GoExpression::Composite { type_, fields }))
                if leaves && fields.is_empty() =>
            {
                indexed_appends(&mut rewritten, &scalar, &mut || self.temporary("index"))
                    .then(|| (type_.clone(), count.clone()))
            }
            _ => None,
        };
        let allocates = allocation.is_some();
        let carried = field(identifier_expression(accumulator), go_field);
        let written = GoStatement::Assign {
            targets: vec![carried.clone()],
            values: vec![identifier_expression(&scalar)],
        };
        let Some((slice, count)) = allocation else {
            let read = GoStatement::Define { names: vec![scalar.clone()], values: vec![carried] };
            let written = GoStatement::If {
                condition: negated(&absorbed),
                then: vec![written],
                otherwise: vec![],
            };
            return Ok(CarriedLoop { statements: vec![read, rewritten, written], allocates });
        };
        if !leaves_early(&rewritten) {
            let arguments = vec![GoExpression::Type(slice), count];
            let made = call(GoExpression::builtin(GoBuiltin::Make), arguments);
            let read = GoStatement::Define { names: vec![scalar.clone()], values: vec![made] };
            let written = GoStatement::If {
                condition: negated(&absorbed),
                then: vec![written],
                otherwise: vec![],
            };
            return Ok(CarriedLoop { statements: vec![read, rewritten, written], allocates });
        }
        // A traversal that can fail is given its array at the first element written, so that one
        // that fails before makes none; one that writes none, of nothing, makes its empty array at
        // the end. One that cannot fail is given it before the loop, which then proves its writes
        // are within it.
        let length = self.temporary("length");
        let measured = GoStatement::Define { names: vec![length.clone()], values: vec![count] };
        let made = make_unless_made(&scalar, &slice, &length);
        let declared = GoStatement::Variable { name: scalar.clone(), type_: slice, value: None };
        let mut statements = vec![measured, declared];
        let rest = self.temporary("rest");
        match peeled_at_first_write(&rewritten, &scalar, &made, &rest, &length) {
            Some(peeled) => statements.extend(peeled),
            None => {
                allocate_at_first_write(&mut rewritten, &scalar, &made);
                statements.push(rewritten);
            }
        }
        statements.push(GoStatement::If {
            condition: negated(&absorbed),
            then: vec![made, written],
            otherwise: vec![],
        });
        Ok(CarriedLoop { statements, allocates })
    }
}

/// `if scalar == nil { scalar = make(slice, length) }`.
fn make_unless_made(scalar: &str, slice: &GoType, length: &str) -> GoStatement {
    let arguments = vec![GoExpression::Type(slice.clone()), identifier_expression(length)];
    let allocation = call(GoExpression::builtin(GoBuiltin::Make), arguments);
    let unmade = GoExpression::Binary {
        operator: GoBinaryOperator::Equal,
        left: Box::new(identifier_expression(scalar)),
        right: Box::new(GoExpression::nil()),
    };
    GoStatement::If {
        condition: unmade,
        then: vec![GoStatement::Assign {
            targets: vec![identifier_expression(scalar)],
            values: vec![allocation],
        }],
        otherwise: vec![],
    }
}

/// Puts `made` in front of every write of an element of `scalar`.
fn allocate_at_first_write(looped: &mut GoStatement, scalar: &str, made: &GoStatement) {
    let writes = |statement: &GoStatement| writes_element(statement, scalar);
    let Some(body) = loop_body(looped) else { return };
    go_traversal::each_block(body, |block| {
        let mut index = 0;
        while index < block.len() {
            if writes(&block[index]) {
                block.insert(index, made.clone());
                index += 1;
            }
            index += 1;
        }
    });
}

fn indexed_appends(
    looped: &mut GoStatement,
    scalar: &str,
    fresh_index: &mut dyn FnMut() -> String,
) -> bool {
    let (index, position, body) = match looped {
        GoStatement::Range { index, body, .. } => {
            let position = index.clone().filter(|name| name != "_").unwrap_or_else(fresh_index);
            (Some(index), position, body)
        }
        GoStatement::Counting { variable, start: GoExpression::Integer(0), body, .. } => {
            (None, variable.clone(), body)
        }
        _ => return false,
    };
    let position_expression = identifier_expression(&position);
    let mut indexing = IndexedAppends { scalar, position: position_expression, intact: true };
    let mut indexed = body.clone();
    indexing.block(&mut indexed);
    if !indexing.intact {
        return false;
    }
    *body = indexed;
    if let Some(index) = index {
        *index = Some(position);
    }
    true
}

struct IndexedAppends<'a> {
    scalar: &'a str,
    position: GoExpression,
    intact: bool,
}

impl Walk for IndexedAppends<'_> {
    fn statement(&mut self, statement: &mut GoStatement) {
        let GoStatement::Assign { targets, values } = statement else {
            return go_traversal::statement(self, statement);
        };
        let ([GoExpression::Identifier(target)], [GoExpression::Call { function, arguments }]) =
            (targets.as_slice(), values.as_mut_slice())
        else {
            return go_traversal::statement(self, statement);
        };
        let appends = target == self.scalar
            && function.is_builtin(GoBuiltin::Append)
            && matches!(arguments.as_slice(), [GoExpression::Identifier(appended), _] if appended == self.scalar);
        if !appends {
            return go_traversal::statement(self, statement);
        }
        let mut value = arguments.pop().expect("an append has a value");
        self.expression(&mut value);
        let slot = GoExpression::Index {
            value: Box::new(identifier_expression(self.scalar)),
            index: Box::new(self.position.clone()),
        };
        *statement = GoStatement::Assign { targets: vec![slot], values: vec![value] };
    }

    fn expression(&mut self, value: &mut GoExpression) {
        match value {
            GoExpression::Identifier(name) if name == self.scalar => self.intact = false,
            _ => go_traversal::expression(self, value),
        }
    }
}

struct Apart<'a> {
    accumulator: &'a str,
    copies: Vec<String>,
    field: &'a str,
    scalar: &'a str,
    kept: &'a GoExpression,
    absorbing: &'a GoExpression,
    intact: bool,
    in_function: bool,
}

impl Apart<'_> {
    fn holds_accumulator(&self, name: &str) -> bool {
        name == self.accumulator || self.copies.iter().any(|copy| copy == name)
    }

    fn is_absorbing(&self, value: &GoExpression) -> bool {
        value == self.absorbing || kept_argument(self.absorbing, value, self.scalar).is_some()
    }
}

impl Walk for Apart<'_> {
    fn statement(&mut self, statement: &mut GoStatement) {
        match statement {
            GoStatement::Define { names, values }
                if !self.in_function
                    && matches!((names.as_slice(), values.as_slice()),
                        ([_], [GoExpression::Identifier(copied)]) if self.holds_accumulator(copied)) =>
            {
                self.copies.push(names[0].clone());
            }
            GoStatement::Assign { targets, values }
                if matches!(targets.as_slice(),
                    [GoExpression::Identifier(target)] if target == self.accumulator) =>
            {
                let [value] = values.as_mut_slice() else {
                    self.intact = false;
                    return;
                };
                if self.in_function {
                    self.intact = false;
                    return;
                }
                let Some(mut appended) = kept_argument(self.kept, value, self.scalar) else {
                    if !self.is_absorbing(value) {
                        self.intact = false;
                    }
                    return self.expression(value);
                };
                self.expression(&mut appended);
                *statement = GoStatement::Assign {
                    targets: vec![identifier_expression(self.scalar)],
                    values: vec![appended],
                };
            }
            _ => go_traversal::statement(self, statement),
        }
    }

    fn expression(&mut self, value: &mut GoExpression) {
        match value {
            GoExpression::Field { value: record, name } if matches!(record.as_ref(), GoExpression::Identifier(read) if self.holds_accumulator(read)) => {
                if self.in_function {
                    self.intact = false;
                } else if name == self.field {
                    *value = identifier_expression(self.scalar);
                }
            }
            GoExpression::Identifier(name) if self.holds_accumulator(name) => self.intact = false,
            GoExpression::Function { .. } => {
                let enclosing = std::mem::replace(&mut self.in_function, true);
                go_traversal::expression(self, value);
                self.in_function = enclosing;
            }
            _ => go_traversal::expression(self, value),
        }
    }
}

fn kept_argument(
    kept: &GoExpression,
    value: &GoExpression,
    placeholder: &str,
) -> Option<GoExpression> {
    let is_placeholder = |expression: &GoExpression| matches!(expression, GoExpression::Identifier(name) if name == placeholder);
    let argument = |expected: &[&GoExpression], given: &[&GoExpression]| {
        if expected.len() != given.len() {
            return None;
        }
        let mut argument = None;
        for (expected, given) in expected.iter().zip(given) {
            if is_placeholder(expected) {
                argument = Some((*given).clone());
            } else if expected != given {
                return None;
            }
        }
        argument
    };
    match (kept, value) {
        (_, GoExpression::Attributed { value, .. }) => kept_argument(kept, value, placeholder),
        (
            GoExpression::Call { function: expected, arguments: expected_arguments },
            GoExpression::Call { function: given, arguments: given_arguments },
        ) if expected == given => argument(
            &expected_arguments.iter().collect::<Vec<_>>(),
            &given_arguments.iter().collect::<Vec<_>>(),
        ),
        (
            GoExpression::Composite { type_: expected, fields: expected_fields },
            GoExpression::Composite { type_: given, fields: given_fields },
        ) if expected == given
            && expected_fields.len() == given_fields.len()
            && expected_fields.iter().zip(given_fields).all(|(left, right)| left.0 == right.0) =>
        {
            argument(
                &expected_fields.iter().map(|(_, value)| value).collect::<Vec<_>>(),
                &given_fields.iter().map(|(_, value)| value).collect::<Vec<_>>(),
            )
        }
        (GoExpression::Address(expected), GoExpression::Address(given)) => {
            kept_argument(expected, given, placeholder)
        }
        _ => None,
    }
}

fn loop_body(looped: &mut GoStatement) -> Option<&mut Vec<GoStatement>> {
    match looped {
        GoStatement::Range { body, .. }
        | GoStatement::Counting { body, .. }
        | GoStatement::CountingDown { body, .. }
        | GoStatement::Loop(body) => Some(body),
        _ => None,
    }
}

struct Leaving<'a> {
    accumulator: &'a str,
    absorbed: &'a GoExpression,
    value: &'a GoExpression,
    placeholder: &'a str,
}

impl Leaving<'_> {
    fn leave_once_absorbed(&self, body: &mut Vec<GoStatement>, starts_kept: bool) -> bool {
        let Some(check) = body.iter().position(|statement| self.is_check(statement)) else {
            return false;
        };
        let copies = copies_of(self.accumulator, &body[check + 1..]);
        let Some(switch) = (check + 1..body.len())
            .find(|&position| self.kept_branch(&body[position], &copies).is_some())
        else {
            return false;
        };
        if body[check + 1..switch].iter().any(|statement| self.assigns_accumulator(statement)) {
            return false;
        }
        let kept = self.kept_branch(&body[switch], &copies).cloned().unwrap_or_default();
        body.splice(switch..=switch, kept);
        let mut rest = body.split_off(switch);
        let leaves = self.break_after_absorbing(&mut rest);
        if leaves && starts_kept {
            body.remove(check);
        }
        body.extend(rest);
        leaves
    }

    fn is_check(&self, statement: &GoStatement) -> bool {
        matches!(statement, GoStatement::If { condition, then, otherwise }
            if condition == self.absorbed
                && matches!(then.as_slice(), [GoStatement::Break])
                && otherwise.is_empty())
    }

    fn kept_branch<'s>(
        &self,
        statement: &'s GoStatement,
        copies: &[String],
    ) -> Option<&'s Vec<GoStatement>> {
        let GoExpression::Binary {
            operator: GoBinaryOperator::Equal,
            left: tag,
            right: absorbed_tag,
        } = self.absorbed
        else {
            return None;
        };
        let GoStatement::Switch { value: Some(value), cases, default: Some(default) } = statement
        else {
            return None;
        };
        let [case] = cases.as_slice() else { return None };
        let reads_tag = match (value, tag.as_ref()) {
            (
                GoExpression::Field { value: read, name },
                GoExpression::Field { value: accumulator, name: tag_name },
            ) => {
                name == tag_name
                    && (read == accumulator
                        || matches!(read.as_ref(), GoExpression::Identifier(copy) if copies.contains(copy)))
            }
            _ => false,
        };
        if !reads_tag {
            return None;
        }
        match case.values.contains(absorbed_tag) {
            true => Some(&default.body),
            false => Some(&case.body),
        }
    }

    fn assigns_accumulator(&self, statement: &GoStatement) -> bool {
        let mut assigned = Assigned { accumulator: self.accumulator, found: false };
        assigned.statement(&mut statement.clone());
        assigned.found
    }

    fn is_absorbing(&self, value: &GoExpression) -> bool {
        value == self.value || kept_argument(self.value, value, self.placeholder).is_some()
    }

    fn break_after_absorbing(&self, block: &mut Vec<GoStatement>) -> bool {
        let mut position = 0;
        while position < block.len() {
            if self.assigns_accumulator(&block[position])
                && let Some(branches) = switch_as_branches(&block[position])
            {
                block[position] = branches;
            }
            match &mut block[position] {
                GoStatement::Assign { targets, values } if matches!(targets.as_slice(), [GoExpression::Identifier(target)] if target == self.accumulator) =>
                {
                    if !matches!(values.as_slice(), [value] if self.is_absorbing(value)) {
                        return false;
                    }
                    block.insert(position + 1, GoStatement::Break);
                    position += 2;
                    continue;
                }
                GoStatement::If { then, otherwise, .. } => {
                    if !self.break_after_absorbing(then) || !self.break_after_absorbing(otherwise) {
                        return false;
                    }
                }
                statement if self.assigns_accumulator(statement) => return false,
                _ => {}
            }
            position += 1;
        }
        true
    }
}

struct Assigned<'a> {
    accumulator: &'a str,
    found: bool,
}

impl Walk for Assigned<'_> {
    fn statement(&mut self, statement: &mut GoStatement) {
        if let GoStatement::Assign { targets, .. } = statement
            && targets.iter().any(|target| matches!(target, GoExpression::Identifier(name) if name == self.accumulator))
        {
            self.found = true;
        }
        go_traversal::statement(self, statement);
    }
}

fn copies_of(accumulator: &str, statements: &[GoStatement]) -> Vec<String> {
    let mut copies = vec![];
    for statement in statements {
        if let GoStatement::Define { names, values } = statement
            && let [copy] = names.as_slice()
            && let [GoExpression::Identifier(copied)] = values.as_slice()
            && (copied == accumulator || copies.contains(copied))
        {
            copies.push(copy.clone());
        }
    }
    copies
}

fn switch_as_branches(statement: &GoStatement) -> Option<GoStatement> {
    let GoStatement::Switch { value: Some(value), cases, default: Some(default) } = statement
    else {
        return None;
    };
    let [case] = cases.as_slice() else { return None };
    if !is_pure_read(value) || case.values.is_empty() {
        return None;
    }
    let tests = case.values.iter().map(|tested| GoExpression::Binary {
        operator: GoBinaryOperator::Equal,
        left: Box::new(value.clone()),
        right: Box::new(tested.clone()),
    });
    let condition = tests
        .reduce(|left, right| GoExpression::Binary {
            operator: GoBinaryOperator::LogicalOr,
            left: Box::new(left),
            right: Box::new(right),
        })
        .expect("a case tests a value");
    let lined = |line: &Option<crate::syntax::SourceLine>, body: &[GoStatement]| {
        line.iter().cloned().map(GoStatement::Line).chain(body.iter().cloned()).collect()
    };
    Some(GoStatement::If {
        condition,
        then: lined(&case.line, &case.body),
        otherwise: lined(&default.line, &default.body),
    })
}

fn is_pure_read(expression: &GoExpression) -> bool {
    match expression {
        GoExpression::Identifier(_) | GoExpression::Qualified { .. } | GoExpression::Integer(_) => {
            true
        }
        GoExpression::Field { value, .. } => is_pure_read(value),
        GoExpression::Index { value, index } => is_pure_read(value) && is_pure_read(index),
        _ => false,
    }
}

/// Whether the loop can leave before its last element: its body breaks or returns.
fn leaves_early(looped: &GoStatement) -> bool {
    let mut leaves = false;
    let mut looped = looped.clone();
    let Some(body) = loop_body(&mut looped) else { return true };
    go_traversal::each_block(body, |block| {
        leaves |= block.iter().any(|statement| {
            matches!(
                statement,
                GoStatement::Break | GoStatement::BreakTo(_) | GoStatement::Return(_)
            )
        });
    });
    leaves
}

/// The range loop split at its first write of `scalar`: a loop up to and including the element
/// that first writes it, which makes it there, and a loop over the rest, up to `length` elements,
/// that writes it without asking whether it is made. `None` where a write sits where a `break`
/// would not leave the loop.
fn peeled_at_first_write(
    looped: &GoStatement,
    scalar: &str,
    made: &GoStatement,
    rest: &str,
    length: &str,
) -> Option<Vec<GoStatement>> {
    let GoStatement::Range { index: Some(index), element, iterable, body } = looped else {
        return None;
    };
    let GoExpression::Identifier(_) = iterable else { return None };
    let mut first = body.clone();
    let following = vec![
        GoStatement::Assign {
            targets: vec![identifier_expression(rest)],
            values: vec![GoExpression::Binary {
                operator: GoBinaryOperator::Add,
                left: Box::new(identifier_expression(index)),
                right: Box::new(GoExpression::Integer(1)),
            }],
        },
        GoStatement::Break,
    ];
    if !break_after_writes(&mut first, scalar, made, &following) {
        return None;
    }
    let mut later = body.clone();
    if element != "_" {
        let read = GoExpression::Index {
            value: Box::new(iterable.clone()),
            index: Box::new(identifier_expression(index)),
        };
        later.insert(0, GoStatement::Define { names: vec![element.clone()], values: vec![read] });
    }
    let made_already = GoExpression::Binary {
        operator: GoBinaryOperator::NotEqual,
        left: Box::new(identifier_expression(scalar)),
        right: Box::new(GoExpression::nil()),
    };
    Some(vec![
        GoStatement::Define {
            names: vec![rest.to_string()],
            values: vec![GoExpression::Integer(0)],
        },
        GoStatement::Range {
            index: Some(index.clone()),
            element: element.clone(),
            iterable: iterable.clone(),
            body: first,
        },
        GoStatement::If {
            condition: made_already,
            then: vec![GoStatement::Counting {
                variable: index.clone(),
                start: identifier_expression(rest),
                end: identifier_expression(length),
                body: later,
            }],
            otherwise: vec![],
        },
    ])
}

/// Puts `made` before and `following` after each write of an element of `scalar` in the block
/// or the branches of its `if`s; false where a write is anywhere else.
fn break_after_writes(
    block: &mut Vec<GoStatement>,
    scalar: &str,
    made: &GoStatement,
    following: &[GoStatement],
) -> bool {
    let mut index = 0;
    while index < block.len() {
        match &mut block[index] {
            statement if writes_element(statement, scalar) => {
                block.insert(index, made.clone());
                index += 2;
                for (offset, statement) in following.iter().enumerate() {
                    block.insert(index + offset, statement.clone());
                }
                index += following.len();
                continue;
            }
            GoStatement::If { then, otherwise, .. } => {
                if !break_after_writes(then, scalar, made, following)
                    || !break_after_writes(otherwise, scalar, made, following)
                {
                    return false;
                }
            }
            statement if mentions_writes(statement, scalar) => return false,
            _ => {}
        }
        index += 1;
    }
    true
}

fn writes_element(statement: &GoStatement, scalar: &str) -> bool {
    matches!(statement, GoStatement::Assign { targets, .. }
        if matches!(targets.as_slice(), [GoExpression::Index { value, .. }]
            if matches!(value.as_ref(), GoExpression::Identifier(name) if name == scalar)))
}

/// Whether a write of an element of `scalar` is nested anywhere in the statement.
fn mentions_writes(statement: &GoStatement, scalar: &str) -> bool {
    let mut found = false;
    let mut statement = statement.clone();
    let mut body = vec![std::mem::replace(&mut statement, GoStatement::Break)];
    go_traversal::each_block(&mut body, |block| {
        found |= block.iter().any(|statement| writes_element(statement, scalar));
    });
    found
}
