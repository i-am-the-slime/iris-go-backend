//! A string that a loop carries from step to step in a local, or in a field of a struct local,
//! and only appends to or sets to a constant, is built in a `[]byte` local to the loop, as a
//! fold's string accumulator is: a fold over characters whose record accumulator collects the
//! current field, `state { current = state.current <> singleton c }`, otherwise copies the whole
//! field at every character.
//!
//! ```go
//! buffer := []byte(accumulator.Current)
//! for _, char := range array {
//!     if char == ',' {
//!         accumulator.Fields = append(accumulator.Fields, string(buffer))
//!         buffer = buffer[:0]
//!     } else {
//!         buffer = prim.AppendRune(buffer, char)
//!     }
//! }
//! accumulator.Current = prim.BufferString(buffer)
//! ```
//!
//! A read of the string inside the loop copies the buffer, `string(buffer)`, so that what it hands
//! out keeps its text however the buffer grows or is emptied and refilled afterwards. Copying
//! costs what one append of the string did, so a read is only allowed in a block that also writes
//! the string, or that returns: the read and reset where a field ends, a step that hands the text
//! out and then appends to it, or the read the loop returns. Once the loop ends or returns, the
//! buffer is never written again and becomes the string without a copy.
//!
//! Nothing but the loop may see the string while it lives in the buffer: it is a local that no
//! function literal mentions and whose address is never taken, or a field of a struct held by
//! value in such a local, which the loop reads field by field and writes field by field or whole
//! by a composite, whose field for the string becomes a write of the buffer.

use rustc_hash::FxHashSet;

use super::super::aliases::{Guarded, target_root};
use super::super::strings::{appended_to_buffer, flatten, has_whole_ends};
use super::super::{builtin_call, call, identifier_expression};
use super::{to_bytes, to_string};
use crate::go_traversal::{self, Walk};
use crate::naming::numbered;
use crate::syntax::{GoBuiltin, GoDeclaration, GoExpression, GoPackage, GoStatement, GoType};

/// Builds each string a loop carries and appends to in a buffer; whether any was, which needs
/// `prim` imported.
pub(in super::super) fn build_carried_strings_in_buffers(
    declarations: &mut [GoDeclaration],
    taken: &dyn Fn(&str) -> bool,
) -> bool {
    let mut built = false;
    for declaration in declarations {
        let guarded = Guarded::of(declaration);
        let locals = Locals::of(declaration);
        let mut names = declaration.all_names();
        go_traversal::each_block_in_declaration(declaration, |block| {
            let mut position = 0;
            while position < block.len() {
                let Some(place) = carried_string(&mut block[position], &guarded, &locals) else {
                    position += 1;
                    continue;
                };
                let buffer = numbered("buffer", |name| taken(name) || names.contains(name));
                names.insert(buffer.clone());
                build_in_buffer(block, position, &place, &buffer);
                built = true;
                // The loop, now one further on, may carry another string.
                position += 1;
            }
        });
    }
    built
}

/// Where a loop carries a string: a local, or a field of a struct local.
#[derive(Clone, PartialEq)]
enum Place {
    Local(String),
    Field { record: String, field: String },
}

impl Place {
    fn of(expression: &GoExpression) -> Option<Place> {
        match expression.unattributed() {
            GoExpression::Identifier(name) => Some(Place::Local(name.clone())),
            GoExpression::Field { value, name } => match value.unattributed() {
                GoExpression::Identifier(record) => {
                    Some(Place::Field { record: record.clone(), field: name.clone() })
                }
                _ => None,
            },
            _ => None,
        }
    }

    fn is(&self, expression: &GoExpression) -> bool {
        Place::of(expression).as_ref() == Some(self)
    }

    fn root(&self) -> &str {
        match self {
            Place::Local(name) | Place::Field { record: name, .. } => name,
        }
    }

    fn expression(&self) -> GoExpression {
        match self {
            Place::Local(name) => identifier_expression(name),
            Place::Field { record, field } => GoExpression::Field {
                value: Box::new(identifier_expression(record)),
                name: field.clone(),
            },
        }
    }

    /// A field of a struct held by value, or a local, which only the function that declares it
    /// sees.
    fn is_private(&self, guarded: &Guarded, locals: &Locals) -> bool {
        let root = self.root();
        let held = match self {
            Place::Local(_) => guarded.is_local(root),
            Place::Field { .. } => locals.structs.contains(root),
        };
        held && !guarded.mentioned_in_literal(root) && !locals.addressed.contains(root)
    }
}

/// What a function's locals are: the ones holding a struct by value, and the ones whose address
/// is taken.
struct Locals {
    structs: FxHashSet<String>,
    addressed: FxHashSet<String>,
}

impl Locals {
    fn of(declaration: &mut GoDeclaration) -> Locals {
        let mut locals = Locals { structs: FxHashSet::default(), addressed: FxHashSet::default() };
        go_traversal::declaration(&mut locals, declaration);
        locals
    }
}

impl Walk for Locals {
    fn statement(&mut self, statement: &mut GoStatement) {
        match statement {
            GoStatement::Define { names, values } if names.len() == values.len() => {
                for (name, value) in names.iter().zip(values.iter()) {
                    if matches!(value.unattributed(), GoExpression::Composite { type_, .. }
                        if is_struct(type_))
                    {
                        self.structs.insert(name.clone());
                    }
                }
            }
            GoStatement::Variable { name, type_, .. } if is_struct(type_) => {
                self.structs.insert(name.clone());
            }
            _ => {}
        }
        go_traversal::statement(self, statement);
    }

    fn expression(&mut self, value: &mut GoExpression) {
        if let GoExpression::Address(inner) = value
            && let Some(root) = target_root(inner.unattributed())
        {
            self.addressed.insert(root.to_string());
        }
        go_traversal::expression(self, value);
    }
}

fn is_struct(type_: &GoType) -> bool {
    matches!(type_, GoType::Named(_) | GoType::Struct(_) | GoType::Generic { .. })
}

fn is_loop(statement: &GoStatement) -> bool {
    match statement {
        GoStatement::Loop(_)
        | GoStatement::Range { .. }
        | GoStatement::Counting { .. }
        | GoStatement::CountingDown { .. } => true,
        GoStatement::LabeledLoop { once, .. } => !once,
        _ => false,
    }
}

/// The string a loop carries and appends to that it can build in a buffer.
fn carried_string(looped: &mut GoStatement, guarded: &Guarded, locals: &Locals) -> Option<Place> {
    if !is_loop(looped) {
        return None;
    }
    let mut appended = Appended { places: vec![] };
    appended.statement(looped);
    appended
        .places
        .into_iter()
        .find(|place| place.is_private(guarded, locals) && Uses::of(looped, place).buildable())
}

/// The places the assignments of a loop append to: `place = place <> …`, alone or among other
/// targets, or a field of a struct the loop writes whole, `record = T{field: record.field <> …}`.
struct Appended {
    places: Vec<Place>,
}

impl Appended {
    fn add(&mut self, place: Place, value: &GoExpression) {
        if appended_operands(&place, value).is_some() && !self.places.contains(&place) {
            self.places.push(place);
        }
    }
}

impl Walk for Appended {
    fn statement(&mut self, statement: &mut GoStatement) {
        if let GoStatement::Assign { targets, values } = statement
            && targets.len() == values.len()
        {
            for (target, value) in targets.iter().zip(values.iter()) {
                if let Some(place) = Place::of(target) {
                    self.add(place, value);
                }
                if let GoExpression::Identifier(record) = target.unattributed()
                    && let GoExpression::Composite { fields, .. } = value.unattributed()
                {
                    for (key, value) in fields {
                        let Some(field) = key else { continue };
                        let place = Place::Field { record: record.clone(), field: field.clone() };
                        self.add(place, value);
                    }
                }
            }
        }
        go_traversal::statement(self, statement);
    }

    fn expression(&mut self, _: &mut GoExpression) {}
}

/// What `place = place <> a <> b` appends, `[a, b]`.
fn appended_operands(place: &Place, value: &GoExpression) -> Option<Vec<GoExpression>> {
    let mut operands = vec![];
    flatten(value.unattributed().clone(), &mut operands);
    if operands.len() < 2 || !place.is(&operands[0]) {
        return None;
    }
    operands.remove(0);
    Some(operands)
}

/// A write of the place in a loop that its buffer can do.
enum Write {
    Append { operands: Vec<GoExpression>, textual: bool },
    Constant(String),
}

impl Write {
    fn of(place: &Place, value: &GoExpression) -> Option<Write> {
        if let GoExpression::String(text) = value.unattributed() {
            return Some(Write::Constant(text.clone()));
        }
        let operands = appended_operands(place, value)?;
        // A `+` of operands none of which is known to be text may add numbers.
        let textual = matches!(value.unattributed(), GoExpression::Call { .. })
            || operands.iter().any(has_whole_ends);
        Some(Write::Append { operands, textual })
    }

    fn operands(&mut self) -> &mut [GoExpression] {
        match self {
            Write::Append { operands, .. } => operands,
            Write::Constant(_) => &mut [],
        }
    }
}

/// An assignment that writes the place: what it writes there, and the assignment of whatever
/// else it assigns.
struct Writing {
    write: Write,
    rest: Option<GoStatement>,
    /// Whether the rest assigns the struct whose field the place is, by a composite that leaves
    /// the place out.
    whole: bool,
}

impl Writing {
    /// `None` when the statement does not write the place, `Some(None)` when it writes it in a
    /// way that a buffer cannot.
    fn of(place: &Place, statement: &GoStatement) -> Option<Option<Writing>> {
        let GoStatement::Assign { targets, values } = statement else { return None };
        match targets.iter().filter(|target| place.is(target)).count() {
            0 => Writing::of_whole(place, targets, values),
            1 if targets.len() == values.len() => {
                let position = targets.iter().position(|target| place.is(target))?;
                let Some(write) = Write::of(place, &values[position]) else { return Some(None) };
                let (mut targets, mut values) = (targets.clone(), values.clone());
                targets.remove(position);
                values.remove(position);
                let rest = (!targets.is_empty()).then_some(GoStatement::Assign { targets, values });
                Some(Some(Writing { write, rest, whole: false }))
            }
            _ => Some(None),
        }
    }

    /// `record = T{…, field: value}`, which writes the place `value`, or empties it when it leaves
    /// the field out.
    fn of_whole(
        place: &Place,
        targets: &[GoExpression],
        values: &[GoExpression],
    ) -> Option<Option<Writing>> {
        let (Place::Field { record, field }, [target], [value]) = (place, targets, values) else {
            return None;
        };
        if !matches!(target.unattributed(), GoExpression::Identifier(name) if name == record) {
            return None;
        }
        let GoExpression::Composite { type_, fields } = value.unattributed() else { return None };
        if fields.iter().any(|(key, _)| key.is_none()) {
            return None;
        }
        let is_field = |key: &Option<String>| key.as_deref() == Some(field.as_str());
        let write = match fields.iter().find(|(key, _)| is_field(key)) {
            Some((_, value)) => match Write::of(place, value) {
                Some(write) => write,
                None => return Some(None),
            },
            None => Write::Constant(String::new()),
        };
        let kept = fields.iter().filter(|(key, _)| !is_field(key)).cloned().collect();
        let composite = GoExpression::Composite { type_: type_.clone(), fields: kept };
        let rest = GoStatement::Assign { targets: vec![target.clone()], values: vec![composite] };
        Some(Some(Writing { write, rest: Some(rest), whole: true }))
    }

    /// Whether the rest is assigned before the buffer is written: when what the buffer appends
    /// reads nothing the rest assigns. Otherwise the buffer is written first, when the rest does
    /// not read the place; `None` when neither may go first.
    fn rest_first(&mut self, place: &Place) -> Option<bool> {
        let Some(GoStatement::Assign { targets, values }) = &mut self.rest else {
            return Some(true);
        };
        let assigned: Vec<&str> = targets.iter().filter_map(target_root).collect();
        let mut mentions = Mentions { names: &assigned, found: false };
        self.write.operands().iter_mut().for_each(|operand| mentions.expression(operand));
        if !mentions.found {
            return Some(true);
        }
        let mut reads = Uses::new(place);
        values.iter_mut().for_each(|value| reads.expression(value));
        (!reads.refused).then_some(false)
    }
}

struct Mentions<'n> {
    names: &'n [&'n str],
    found: bool,
}

impl Walk for Mentions<'_> {
    fn expression(&mut self, value: &mut GoExpression) {
        if let GoExpression::Identifier(name) = value
            && self.names.contains(&name.as_str())
        {
            self.found = true;
        }
        go_traversal::expression(self, value);
    }
}

/// How a loop uses the place it carries.
struct Uses<'p> {
    place: &'p Place,
    appends: bool,
    textual: bool,
    refused: bool,
    /// Whether the block being walked writes the place itself or leaves the function, so that a
    /// read in it may copy.
    written: bool,
    labels: Vec<String>,
    breaks: Vec<String>,
}

impl<'p> Uses<'p> {
    fn of(looped: &mut GoStatement, place: &'p Place) -> Uses<'p> {
        let mut uses = Uses::new(place);
        uses.statement(looped);
        uses
    }

    fn new(place: &'p Place) -> Uses<'p> {
        Uses {
            place,
            appends: false,
            textual: false,
            refused: false,
            written: false,
            labels: vec![],
            breaks: vec![],
        }
    }

    /// Whether the loop only appends to the place or sets it to a constant, reads it where it
    /// writes it, and leaves only by its own end.
    fn buildable(&self) -> bool {
        let leaves_early = self.breaks.iter().any(|label| !self.labels.contains(label));
        self.appends && self.textual && !self.refused && !leaves_early
    }

    fn writes(&self, statement: &GoStatement) -> bool {
        Writing::of(self.place, statement).is_some()
    }

    fn binds_root<'n>(&self, mut names: impl Iterator<Item = &'n String>) -> bool {
        names.any(|name| name == self.place.root())
    }

    fn written_place(&mut self, mut writing: Writing) {
        match &writing.write {
            Write::Append { textual, .. } => {
                self.appends = true;
                self.textual |= textual;
            }
            Write::Constant(_) => self.textual = true,
        }
        // An operand that reads the place would read the buffer it is appended to.
        let mut reads = Uses::new(self.place);
        writing.write.operands().iter_mut().for_each(|operand| reads.expression(operand));
        self.refused |= reads.refused || writing.rest_first(self.place).is_none();
        let Some(GoStatement::Assign { targets, values }) = &mut writing.rest else { return };
        if !writing.whole {
            targets.iter_mut().for_each(|target| self.expression(target));
        }
        values.iter_mut().for_each(|value| self.expression(value));
    }

    fn while_written(&mut self, written: bool, value: &mut GoExpression) {
        let enclosing = std::mem::replace(&mut self.written, written);
        self.expression(value);
        self.written = enclosing;
    }
}

impl Walk for Uses<'_> {
    fn block(&mut self, body: &mut Vec<GoStatement>) {
        let written = body.iter().any(|statement| self.writes(statement));
        let enclosing = std::mem::replace(&mut self.written, written);
        body.iter_mut().for_each(|statement| self.statement(statement));
        self.written = enclosing;
    }

    fn statement(&mut self, statement: &mut GoStatement) {
        if let Some(writing) = Writing::of(self.place, statement) {
            match writing {
                Some(writing) => self.written_place(writing),
                None => self.refused = true,
            }
            return;
        }
        match statement {
            GoStatement::Define { names, .. } if self.binds_root(names.iter()) => {
                self.refused = true;
            }
            GoStatement::Variable { name, .. } | GoStatement::IfAssert { name, .. }
                if self.binds_root([&*name].into_iter()) =>
            {
                self.refused = true;
            }
            GoStatement::Range { index, element, .. }
                if self.binds_root(index.iter().chain([&*element])) =>
            {
                self.refused = true;
            }
            GoStatement::Counting { variable, .. } | GoStatement::CountingDown { variable, .. }
                if self.binds_root([&*variable].into_iter()) =>
            {
                self.refused = true;
            }
            // The bound is tested before every round, where no write of the place is near.
            GoStatement::Counting { start, end, body, .. } => {
                self.expression(start);
                self.while_written(false, end);
                self.block(body);
            }
            // What a `return` reads is read once.
            GoStatement::Return(Some(value)) => self.while_written(true, value),
            GoStatement::LabeledLoop { label, body, .. } => {
                self.labels.push(label.clone());
                self.block(body);
            }
            GoStatement::BreakTo(label) => self.breaks.push(label.clone()),
            statement => go_traversal::statement(self, statement),
        }
    }

    fn expression(&mut self, value: &mut GoExpression) {
        if self.place.is(value) {
            self.refused |= !self.written;
            return;
        }
        if let Place::Field { record, .. } = self.place
            && let GoExpression::Field { value: read, .. } = value.unattributed()
            && matches!(read.unattributed(), GoExpression::Identifier(name) if name == record)
        {
            return;
        }
        match value.unattributed() {
            GoExpression::Identifier(name) if name == self.place.root() => self.refused = true,
            GoExpression::Address(inner)
                if target_root(inner.unattributed()) == Some(self.place.root()) =>
            {
                self.refused = true;
            }
            _ => go_traversal::expression(self, value),
        }
    }
}

/// Declares the buffer before the loop at `position`, writes and reads it in the loop in place
/// of the string, and makes it the string again once the loop ends, if it can end.
fn build_in_buffer(block: &mut Vec<GoStatement>, position: usize, place: &Place, buffer: &str) {
    Build { place, buffer, returning: false }.statement(&mut block[position]);
    let declared = GoStatement::Define {
        names: vec![buffer.to_string()],
        values: vec![to_bytes(place.expression())],
    };
    let finished = call(
        GoExpression::qualified(GoPackage::Prim, "BufferString"),
        vec![identifier_expression(buffer)],
    );
    let restored =
        GoStatement::Assign { targets: vec![place.expression()], values: vec![finished] };
    if ends(&block[position]) {
        block.insert(position + 1, restored);
    }
    block.insert(position, declared);
}

/// Whether a loop can end other than by leaving the function: it counts or ranges, or a `break`
/// leaves it.
fn ends(looped: &GoStatement) -> bool {
    match looped {
        GoStatement::Loop(body) => body.iter().any(|statement| breaks_out(statement, None)),
        GoStatement::LabeledLoop { label, body, .. } => {
            body.iter().any(|statement| breaks_out(statement, Some(label)))
        }
        _ => true,
    }
}

/// Whether the statement holds a `break` of the loop around it: an unlabelled one outside any
/// inner loop or switch, or one naming the loop's label.
fn breaks_out(statement: &GoStatement, label: Option<&str>) -> bool {
    let inside = |body: &[GoStatement]| body.iter().any(|statement| breaks_out(statement, label));
    match statement {
        GoStatement::Break => true,
        GoStatement::BreakTo(target) => label == Some(target.as_str()),
        GoStatement::If { then, otherwise, .. } => inside(then) || inside(otherwise),
        GoStatement::IfAssert { then, .. } => inside(then),
        // An unlabelled `break` in these leaves them, not the loop.
        GoStatement::Switch { cases, default, .. } => {
            label.is_some()
                && (cases.iter().any(|case| inside(&case.body))
                    || default.as_ref().is_some_and(|default| inside(&default.body)))
        }
        GoStatement::Loop(body)
        | GoStatement::LabeledLoop { body, .. }
        | GoStatement::Range { body, .. }
        | GoStatement::Counting { body, .. }
        | GoStatement::CountingDown { body, .. } => label.is_some() && inside(body),
        _ => false,
    }
}

struct Build<'p> {
    place: &'p Place,
    buffer: &'p str,
    /// Whether the statement being built returns, after which the buffer is never written
    /// again, so that a read of it need not copy.
    returning: bool,
}

impl Build<'_> {
    /// The statements of a writing: the buffer's write, and the rest in its turn.
    fn written(&mut self, mut writing: Writing) -> Vec<GoStatement> {
        let rest_first = writing.rest_first(self.place).expect(
            "invariant violated: a buffered string's writes can be ordered with what they assign",
        );
        let buffered = GoStatement::Assign {
            targets: vec![identifier_expression(self.buffer)],
            values: vec![self.write(writing.write)],
        };
        let Some(mut rest) = writing.rest else { return vec![buffered] };
        self.statement(&mut rest);
        match rest_first {
            true => vec![rest, buffered],
            false => vec![buffered, rest],
        }
    }

    fn write(&self, write: Write) -> GoExpression {
        let emptied = || GoExpression::Slice {
            value: Box::new(identifier_expression(self.buffer)),
            low: None,
            high: Some(Box::new(GoExpression::Integer(0))),
        };
        match write {
            Write::Append { operands, .. } => {
                operands.into_iter().fold(identifier_expression(self.buffer), appended_to_buffer)
            }
            Write::Constant(text) if text.is_empty() => emptied(),
            Write::Constant(text) => {
                let spread = GoExpression::Spread(Box::new(GoExpression::String(text)));
                builtin_call(GoBuiltin::Append, vec![emptied(), spread])
            }
        }
    }
}

impl Walk for Build<'_> {
    fn block(&mut self, body: &mut Vec<GoStatement>) {
        let mut built = Vec::with_capacity(body.len());
        for mut statement in body.drain(..) {
            match Writing::of(self.place, &statement) {
                Some(Some(writing)) => built.extend(self.written(writing)),
                _ => {
                    self.statement(&mut statement);
                    built.push(statement);
                }
            }
        }
        *body = built;
    }

    fn statement(&mut self, statement: &mut GoStatement) {
        self.returning = matches!(statement, GoStatement::Return(_));
        go_traversal::statement(self, statement);
        self.returning = false;
    }

    fn expression(&mut self, value: &mut GoExpression) {
        if self.place.is(value) {
            let buffer = identifier_expression(self.buffer);
            *value = match self.returning {
                true => {
                    call(GoExpression::qualified(GoPackage::Prim, "BufferString"), vec![buffer])
                }
                false => to_string(buffer),
            };
            return;
        }
        go_traversal::expression(self, value);
    }
}
