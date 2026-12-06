//! `//line` directives, so that Go's stack traces, debuggers and profiles name the PureScript a
//! piece of generated code comes from. The emitter puts a directive in front of the statements
//! each expression with a known position becomes, where they call a function or can fail: only
//! such code shows up in a trace or a profile, and the passes after emission see through fewer
//! directives. The printer leaves out the ones that repeat the line before and names the
//! enclosing line again after a nested block that named another. [`LineCoverage::Every`] names
//! every statement instead, for tools that map each Go line to its source.

use std::sync::Arc;

use files::FileId;
use indexing::{IndexedTermItemKind, IndexedTypeItemKind};
use std::collections::VecDeque;
use std::hash::{Hash, Hasher};

use rayon::prelude::*;
use rustc_hash::{FxHashMap, FxHashSet, FxHasher};

use super::Emitter;
use crate::error::GoResult;
use crate::foreign::LineCoverage;
use crate::go_traversal::{self, Walk};
use crate::monomorphic::SourcePosition;
use crate::monotype::{DataConstructor, DataType};
use crate::syntax::{GoDeclaration, GoExpression, GoStatement, SourceLine};

/// The sources positions are resolved in, by file: none for a file the program's messages do not
/// show, such as a built-in module's.
#[derive(Default)]
pub(super) struct SourceLines {
    files: FxHashMap<FileId, Option<SourceFile>>,
}

#[derive(Default)]
pub(super) struct Spans {
    enclosing: Option<SourceLine>,
    by_text: FxHashMap<String, Vec<Span>>,
    /// The [`shape`]s of the recorded expressions, which rule out most others without writing
    /// them out.
    shapes: FxHashSet<u64>,
}

struct Span {
    enclosing: SourceLine,
    line: SourceLine,
}

struct SourceFile {
    path: Arc<str>,
    content: Arc<str>,
    /// The offset each line starts at.
    line_starts: Vec<u32>,
}

impl<Q> Emitter<'_, '_, '_, Q>
where
    Q: checking::ExternalQueries,
{
    /// Attributes the statements `out` gained from `start` on to where `position` is written,
    /// unless they begin with a directive of their own; with [`LineCoverage::Every`], each of
    /// them and of the blocks in them that no more specific position names already.
    pub(super) fn attribute(
        &mut self,
        position: Option<SourcePosition>,
        start: usize,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<()> {
        let Some(directives) = &self.foreign_packages.line_directives else { return Ok(()) };
        let every = directives.coverage == LineCoverage::Every;
        let Some(position) = position else { return Ok(()) };
        if every {
            if let Some(line) = self.source_line(position)? {
                attribute_every(&line, &mut out[start..]);
                attribute_unnamed(&line, start, out);
            }
            return Ok(());
        }
        if out.get(start).is_none_or(|first| matches!(first, GoStatement::Line(_)))
            || !does_work(&mut out[start..])
        {
            return Ok(());
        }
        if let Some(line) = self.source_line(position)? {
            out.insert(start, GoStatement::Line(line));
        }
        Ok(())
    }

    pub(super) fn name_definition(
        &mut self,
        position: Option<SourcePosition>,
        body: &mut Vec<GoStatement>,
    ) -> GoResult<()> {
        let Some(directives) = &self.foreign_packages.line_directives else { return Ok(()) };
        if directives.coverage != LineCoverage::Every {
            return Ok(());
        }
        let Some(position) = position else { return Ok(()) };
        if let Some(line) = self.source_line(position)? {
            body.insert(0, GoStatement::Line(line));
        }
        Ok(())
    }

    pub(super) fn span_line(
        &mut self,
        position: Option<SourcePosition>,
    ) -> GoResult<Option<SourceLine>> {
        let Some(directives) = &self.foreign_packages.line_directives else { return Ok(None) };
        if directives.coverage != LineCoverage::Every {
            return Ok(None);
        }
        let Some(position) = position else { return Ok(None) };
        self.source_line(position)
    }

    pub(super) fn branch_line(
        &mut self,
        position: Option<SourcePosition>,
    ) -> GoResult<Option<SourceLine>> {
        let Some(line) = self.span_line(position)? else { return Ok(None) };
        let enclosing = match &self.spans.enclosing {
            Some(enclosing) => Some(enclosing.clone()),
            None => {
                let position = self.current.and_then(|id| {
                    let function = self.program.function(id);
                    function.body.position.or(function.position)
                });
                self.span_line(position)?
            }
        };
        Ok(enclosing.filter(|enclosing| enclosing.path == line.path).map(|_| line))
    }

    pub(super) fn data_line(&mut self, data: &DataType) -> GoResult<Option<SourceLine>> {
        let Some(directives) = &self.foreign_packages.line_directives else { return Ok(None) };
        if directives.coverage != LineCoverage::Every {
            return Ok(None);
        }
        let module = self.context.module(data.file_id)?;
        let pointer = match &module.indexed.items[data.item].kind {
            IndexedTypeItemKind::Data { equation: Some(equation), .. } => {
                module.stabilized.syntax_ptr(*equation)
            }
            IndexedTypeItemKind::Newtype { equation: Some(equation), .. } => {
                module.stabilized.syntax_ptr(*equation)
            }
            _ => None,
        };
        let Some(pointer) = pointer else { return Ok(None) };
        let offset = u32::from(pointer.text_range().start());
        self.source_line(SourcePosition { file: data.file_id, offset })
    }

    pub(super) fn nullary_line(
        &mut self,
        data: &DataType,
        constructor: usize,
    ) -> GoResult<Option<SourceLine>> {
        let Some(directives) = &self.foreign_packages.line_directives else { return Ok(None) };
        if directives.coverage != LineCoverage::Every {
            return Ok(None);
        }
        let name = self.data_layout(data)?.name;
        let constructors = self
            .monotypes
            .constructors(&mut self.context, data)
            .map_err(|failure| failure.at(&name))?;
        self.constructor_line(data, &constructors[constructor])
    }

    pub(super) fn constructor_line(
        &mut self,
        data: &DataType,
        constructor: &DataConstructor,
    ) -> GoResult<Option<SourceLine>> {
        let Some(directives) = &self.foreign_packages.line_directives else { return Ok(None) };
        if directives.coverage != LineCoverage::Every {
            return Ok(None);
        }
        let Some(term) = constructor.term else { return Ok(None) };
        let module = self.context.module(data.file_id)?;
        let IndexedTermItemKind::Constructor { id, .. } = module.indexed.items[term].kind else {
            return Ok(None);
        };
        let Some(pointer) = module.stabilized.syntax_ptr(id) else { return Ok(None) };
        let offset = u32::from(pointer.text_range().start());
        self.source_line(SourcePosition { file: data.file_id, offset })
    }

    fn source_line(&mut self, position: SourcePosition) -> GoResult<Option<SourceLine>> {
        if !self.source_lines.files.contains_key(&position.file) {
            let file = self.source_file(position.file)?;
            self.source_lines.files.insert(position.file, file);
        }
        let Some(Some(file)) = self.source_lines.files.get(&position.file) else { return Ok(None) };
        Ok(Some(file.line(position.offset)))
    }

    fn source_file(&mut self, file_id: FileId) -> GoResult<Option<SourceFile>> {
        let Some(directives) = &self.foreign_packages.line_directives else { return Ok(None) };
        let Some((_, path)) = directives.sources.iter().find(|(id, _)| *id == file_id) else {
            return Ok(None);
        };
        let path = Arc::from(path.as_str());
        let content = self.context.queries.content(file_id)?;
        let line_starts = std::iter::once(0)
            .chain(content.match_indices('\n').map(|(at, _)| at as u32 + 1))
            .collect();
        Ok(Some(SourceFile { path, content, line_starts }))
    }
}

impl SourceFile {
    /// The line and byte column, from 1, of the first character at or after `offset`: a syntax
    /// node starts at the whitespace in front of it.
    fn line(&self, offset: u32) -> SourceLine {
        let start = (offset as usize).min(self.content.len());
        let rest = &self.content[start..];
        let offset = (start + rest.len() - rest.trim_start().len()) as u32;
        let index = self.line_starts.partition_point(|&line_start| line_start <= offset) - 1;
        let column = offset - self.line_starts[index] + 1;
        SourceLine { path: Arc::clone(&self.path), line: index as u32 + 1, column }
    }
}

impl Spans {
    pub(super) fn enter(&mut self, line: Option<SourceLine>) -> Option<SourceLine> {
        match line {
            Some(line) => self.enclosing.replace(line),
            None => self.enclosing.clone(),
        }
    }

    pub(super) fn enclosing(&self) -> Option<&SourceLine> {
        self.enclosing.as_ref()
    }

    pub(super) fn leave(&mut self, enclosing: Option<SourceLine>) {
        self.enclosing = enclosing;
    }

    pub(super) fn record(&mut self, value: &GoExpression, line: SourceLine) {
        let Some(enclosing) = &self.enclosing else { return };
        if same_line(enclosing, &line) || contains_function(value) {
            return;
        }
        let span = Span { enclosing: enclosing.clone(), line };
        self.shapes.extend(shapes(value).first().copied().flatten());
        self.by_text.entry(format!("{value:?}")).or_default().push(span);
    }

    fn recorded(&self, text: &str, attribution: &SourceLine) -> usize {
        self.by_text.get(text).map_or(0, |spans| {
            spans.iter().filter(|span| same_line(&span.enclosing, attribution)).count()
        })
    }

    fn take_line(&mut self, text: &str, attribution: &SourceLine) -> Option<SourceLine> {
        let spans = self.by_text.get_mut(text)?;
        let index = spans.iter().position(|span| same_line(&span.enclosing, attribution))?;
        Some(spans.remove(index).line)
    }
}

type Occurrence = (String, Arc<str>, u32);

pub(super) fn attribute_spans(declarations: &mut [GoDeclaration], spans: Spans) {
    struct Attribute {
        spans: Spans,
        attribution: Option<SourceLine>,
        counting: bool,
        occurrences: FxHashMap<Occurrence, usize>,
        ambiguous: FxHashSet<Occurrence>,
        /// The [`shapes`] of the expression being walked, outermost first, and how many of them
        /// the walk has passed; none between expressions.
        shapes: Option<(Vec<Option<u64>>, usize)>,
    }
    impl Attribute {
        fn line_of(&mut self, value: &GoExpression, shape: Option<u64>) -> Option<SourceLine> {
            let attribution = self.attribution.as_ref()?;
            let shape = shape?;
            if !self.spans.shapes.contains(&shape) {
                return None;
            }
            let text = format!("{value:?}");
            if !self.spans.by_text.contains_key(&text) {
                return None;
            }
            let occurrence = (text, Arc::clone(&attribution.path), attribution.line);
            if self.counting {
                *self.occurrences.entry(occurrence).or_default() += 1;
                return None;
            }
            if self.ambiguous.contains(&occurrence) {
                return None;
            }
            self.spans.take_line(&occurrence.0, attribution)
        }

        fn settle_ambiguity(&mut self) {
            let occurrences = std::mem::take(&mut self.occurrences);
            for (occurrence, count) in occurrences {
                let (text, path, line) = &occurrence;
                let attribution = SourceLine { path: Arc::clone(path), line: *line, column: 0 };
                if count > self.spans.recorded(text, &attribution) {
                    self.ambiguous.insert(occurrence);
                }
            }
            self.counting = false;
        }
    }
    impl Walk for Attribute {
        fn block(&mut self, body: &mut Vec<GoStatement>) {
            let enclosing = self.attribution.clone();
            let outer = self.shapes.take();
            for statement in body.iter_mut() {
                match statement {
                    GoStatement::Line(line) => self.attribution = Some(line.clone()),
                    statement => self.statement(statement),
                }
            }
            self.shapes = outer;
            self.attribution = enclosing;
        }

        fn statement(&mut self, statement: &mut GoStatement) {
            match statement {
                GoStatement::Assign { values, .. } => {
                    values.iter_mut().for_each(|value| self.expression(value))
                }
                statement => go_traversal::statement(self, statement),
            }
        }

        fn expression(&mut self, value: &mut GoExpression) {
            let outermost = self.shapes.is_none();
            let (shapes, passed) = self.shapes.get_or_insert_with(|| (shapes(value), 0));
            let shape = shapes[*passed];
            *passed += 1;
            let line = self.line_of(value, shape);
            go_traversal::expression(self, value);
            if let Some(line) = line {
                let attributed = std::mem::replace(value, GoExpression::Boolean(false));
                *value = GoExpression::Attributed { line, value: Box::new(attributed) };
            }
            if outermost {
                self.shapes = None;
            }
        }
    }
    if spans.by_text.is_empty() {
        return;
    }
    let mut attribute = Attribute {
        spans,
        attribution: None,
        counting: true,
        occurrences: FxHashMap::default(),
        ambiguous: FxHashSet::default(),
        shapes: None,
    };
    for counting in [true, false] {
        if !counting {
            attribute.settle_ambiguity();
        }
        for declaration in declarations.iter_mut() {
            if let GoDeclaration::Function { body, .. } = declaration {
                attribute.block(body);
            }
        }
    }
}

fn same_line(left: &SourceLine, right: &SourceLine) -> bool {
    left.path == right.path && left.line == right.line
}

fn contains_function(value: &GoExpression) -> bool {
    go_traversal::contains(value, &|value| matches!(value, GoExpression::Function { .. }))
}

/// The shape of the expression and of each expression in it, in the order a walk meets them:
/// a hash two expressions that read the same as [`Debug`] writes them share, or none for one that
/// contains a function literal, whose expressions are not in the list.
fn shapes(value: &GoExpression) -> Vec<Option<u64>> {
    let mut shapes = vec![];
    shape(value, &mut shapes);
    return shapes;

    fn shape(value: &GoExpression, shapes: &mut Vec<Option<u64>>) -> Option<u64> {
        let at = shapes.len();
        shapes.push(None);
        if matches!(value, GoExpression::Function { .. }) {
            return None;
        }
        let mut hasher = FxHasher::default();
        own_parts(value, &mut hasher);
        let mut whole = true;
        stack::guarded(|| {
            go_traversal::each_child(value, |child| match shape(child, shapes) {
                Some(child) => hasher.write_u64(child),
                None => whole = false,
            })
        });
        shapes[at] = whole.then(|| hasher.finish());
        shapes[at]
    }

    /// What the expression's [`Debug`] text holds apart from its children's, in part: kind,
    /// names and literals.
    fn own_parts(value: &GoExpression, hasher: &mut FxHasher) {
        std::mem::discriminant(value).hash(hasher);
        match value {
            GoExpression::Identifier(name)
            | GoExpression::Qualified { name, .. }
            | GoExpression::Field { name, .. }
            | GoExpression::Float(name)
            | GoExpression::String(name) => name.hash(hasher),
            GoExpression::Integer(integer) => integer.hash(hasher),
            GoExpression::Utf16(units) => units.hash(hasher),
            GoExpression::Rune(rune) => rune.hash(hasher),
            GoExpression::Boolean(boolean) => boolean.hash(hasher),
            GoExpression::Composite { fields, .. } => {
                fields.iter().for_each(|(name, _)| name.hash(hasher))
            }
            GoExpression::Attributed { line, .. } => {
                (&line.path, line.line, line.column).hash(hasher)
            }
            _ => {}
        }
    }
}

/// Whether running the statements calls a function or indexes, which can fail; the bodies of
/// function literals do not run where the literal is written.
fn does_work(statements: &mut [GoStatement]) -> bool {
    struct Work(bool);
    impl Walk for Work {
        fn expression(&mut self, value: &mut GoExpression) {
            match value {
                GoExpression::Function { .. } => {}
                GoExpression::Call { .. }
                | GoExpression::Index { .. }
                | GoExpression::TypeAssertion { .. } => self.0 = true,
                _ => go_traversal::expression(self, value),
            }
        }
    }
    let mut work = Work(false);
    statements.iter_mut().for_each(|statement| work.statement(statement));
    work.0
}

/// Names `line` in front of each statement in `statements` that no directive names, the
/// statements of the blocks nested in them and of function literals included: what the
/// expressions written inside an expression become names their own lines first, so the rest
/// comes from the expression itself.
fn attribute_every(line: &SourceLine, statements: &mut [GoStatement]) {
    struct Blocks<'a>(&'a SourceLine);
    impl Walk for Blocks<'_> {
        fn block(&mut self, body: &mut Vec<GoStatement>) {
            body.iter_mut().for_each(|statement| self.statement(statement));
            attribute_unnamed(self.0, 0, body);
        }
    }
    let mut blocks = Blocks(line);
    statements.iter_mut().for_each(|statement| blocks.statement(statement));
}

pub(super) fn attribute_branch(
    line: Option<&SourceLine>,
    start: usize,
    out: &mut Vec<GoStatement>,
) {
    let Some(line) = line else { return };
    attribute_every(line, &mut out[start..]);
    attribute_unnamed(line, start, out);
}

fn open_at(line: Option<SourceLine>, block: &mut Vec<GoStatement>) {
    let Some(line) = line else { return };
    if let Some(GoStatement::Line(first)) = block.first()
        && same_line(first, &line)
    {
        return;
    }
    block.insert(0, GoStatement::Line(line));
}

pub(super) fn open_otherwise_at(line: Option<SourceLine>, otherwise: &mut Vec<GoStatement>) {
    let statements = otherwise.iter();
    let mut statements = statements.filter(|statement| !matches!(statement, GoStatement::Line(_)));
    match (statements.next(), statements.next()) {
        (None, _) | (Some(GoStatement::If { .. }), None) => {}
        _ => open_at(line, otherwise),
    }
}

pub(super) fn push_at(
    line: Option<SourceLine>,
    statement: GoStatement,
    out: &mut Vec<GoStatement>,
) {
    out.extend(line.map(GoStatement::Line));
    out.push(statement);
}

/// Puts a directive naming `line` in front of each statement of `body` from `start` on that does
/// not follow one.
fn attribute_unnamed(line: &SourceLine, start: usize, body: &mut Vec<GoStatement>) {
    let mut at = start;
    let mut named = false;
    while at < body.len() {
        let is_line = matches!(body[at], GoStatement::Line(_));
        if !is_line && !named {
            body.insert(at, GoStatement::Line(line.clone()));
            at += 1;
        }
        named = is_line;
        at += 1;
    }
}

/// The directives [`LineCoverage::Every`] puts in front of each statement, set aside while the
/// passes after emission rewrite the Go, so that they see the same statements as without
/// directives.
#[derive(Default)]
pub(super) struct SetAside {
    /// Each function's statements in order, outer ones before the blocks in them, each by what
    /// it is apart from those blocks and with the line it named.
    statements: FxHashMap<String, Vec<(String, Vec<SourceLine>)>>,
    definitions: FxHashMap<String, SourceLine>,
}

/// Takes the directives out of the declarations.
impl SetAside {
    pub(super) fn share(&mut self, from: &str, to: &str) {
        if let Some(statements) = self.statements.get(from).cloned() {
            self.statements.insert(to.to_string(), statements);
        }
        if let Some(definition) = self.definitions.get(from).cloned() {
            self.definitions.insert(to.to_string(), definition);
        }
    }
}

pub(super) fn set_aside(declarations: &mut [GoDeclaration]) -> SetAside {
    struct Record(Vec<(String, Vec<SourceLine>)>);
    impl Walk for Record {
        fn block(&mut self, body: &mut Vec<GoStatement>) {
            let mut named = vec![];
            for statement in body.iter_mut() {
                match statement {
                    GoStatement::Line(line) => named.push(line.clone()),
                    statement => {
                        self.0.push((head(statement), std::mem::take(&mut named)));
                        go_traversal::statement(self, statement);
                    }
                }
            }
            body.retain(|statement| !matches!(statement, GoStatement::Line(_)));
        }
    }
    let mut aside = SetAside::default();
    for declaration in declarations.iter_mut() {
        let Some(name) = declaration.name().map(str::to_string) else { continue };
        if let GoDeclaration::Function { body, .. } = declaration
            && let [GoStatement::Line(definition), GoStatement::Line(_), ..] = body.as_slice()
        {
            aside.definitions.insert(name.clone(), definition.clone());
            body.remove(0);
        }
        let mut record = Record(vec![]);
        go_traversal::declaration(&mut record, declaration);
        aside.statements.insert(name, record.0);
    }
    aside
}

/// Puts the directives set aside back in front of the statements the passes kept, and in front
/// of the statements a pass made in place of others the lines of those, in order; any other
/// statement a pass made names no line, so it shows the one before it.
pub(super) fn restore(declarations: &mut [GoDeclaration], mut aside: SetAside) {
    struct Heads(Vec<String>);
    impl Walk for Heads {
        fn block(&mut self, body: &mut Vec<GoStatement>) {
            for statement in body.iter_mut() {
                self.0.push(head(statement));
                go_traversal::statement(self, statement);
            }
        }
    }
    struct Insert(std::vec::IntoIter<Vec<SourceLine>>);
    impl Walk for Insert {
        fn block(&mut self, body: &mut Vec<GoStatement>) {
            let statements = std::mem::take(body);
            for mut statement in statements {
                let lines = self.0.next().unwrap_or_default();
                go_traversal::statement(self, &mut statement);
                body.extend(lines.into_iter().map(GoStatement::Line));
                body.push(statement);
            }
        }
    }
    let remaining: FxHashSet<String> = declarations
        .iter()
        .filter_map(|declaration| declaration.name().map(str::to_string))
        .collect();
    let inlined: Vec<(String, Vec<SourceLine>)> = aside
        .statements
        .iter()
        .filter(|(name, _)| !remaining.contains(name.as_str()))
        .flat_map(|(_, statements)| statements.iter())
        .map(|(head, lines)| (without_fresh_suffixes(head), lines.clone()))
        .collect();
    let restored = declarations.iter_mut().filter_map(|declaration| {
        let before = declaration.name().and_then(|name| aside.statements.remove(name))?;
        let definition = match &*declaration {
            GoDeclaration::Function { name, .. } => aside.definitions.remove(name.as_str()),
            _ => None,
        };
        Some((declaration, before, definition))
    });
    let restored: Vec<_> = restored.collect();
    restored.into_par_iter().for_each(|(declaration, before, definition)| {
        let mut heads = Heads(vec![]);
        go_traversal::declaration(&mut heads, declaration);
        let lines = align(&before, &heads.0, &inlined);
        go_traversal::declaration(&mut Insert(lines.into_iter()), declaration);
        if let GoDeclaration::Function { body, .. } = declaration
            && let Some(definition) = definition
        {
            body.insert(0, GoStatement::Line(definition));
        }
    });
}

/// The line for each statement of `after`: the line of the same statement in `before`, matched
/// in order, or of the statement a pass moved it from, in `before` or in a function `inlined`
/// into it, and between two matched statements the line of an unmatched one in `before` of the
/// same kind, or of the first one.
fn align(
    before: &[(String, Vec<SourceLine>)],
    after: &[String],
    inlined: &[(String, Vec<SourceLine>)],
) -> Vec<Vec<SourceLine>> {
    let before_heads: Vec<&str> = before.iter().map(|(head, _)| head.as_str()).collect();
    let matched = if before.len() * after.len() <= LARGEST_ALIGNMENT {
        most_matches_in_order(&before_heads, after)
    } else {
        first_matches_in_order(&before_heads, after)
    };
    let mut used: FxHashSet<usize> = matched.iter().flatten().copied().collect();
    let mut inlined_used: FxHashSet<usize> = FxHashSet::default();
    let moved = after.iter().zip(&matched).map(|(head, found)| match found {
        Some(_) => None,
        None => moved_from(head, before, &mut used).map(|origin| &before[origin].1).or_else(|| {
            let head = without_fresh_suffixes(head);
            let origin = (0..inlined.len())
                .find(|at| !inlined_used.contains(at) && inlined[*at].0 == head)?;
            inlined_used.insert(origin);
            Some(&inlined[origin].1)
        }),
    });
    let moved: Vec<Option<&Vec<SourceLine>>> = moved.collect();
    let locals = locals_of(
        before.iter().map(|(head, _)| head.as_str()).chain(after.iter().map(String::as_str)),
    );
    let mut lines = Vec::with_capacity(after.len());
    let mut gap_start = 0;
    let mut at = 0;
    while at < after.len() {
        if let Some(found) = matched[at] {
            lines.push(before[found].1.clone());
            gap_start = found + 1;
            at += 1;
            continue;
        }
        if let Some(origin) = moved[at] {
            lines.push(origin.clone());
            at += 1;
            continue;
        }
        let end = (at..after.len())
            .find(|&index| matched[index].is_some() || moved[index].is_some())
            .unwrap_or(after.len());
        let gap_end = matched[end..].iter().flatten().next().copied().unwrap_or(before.len());
        lines.extend(rewritten_lines(&before[gap_start..gap_end], &after[at..end], &locals));
        at = end;
    }
    lines
}

/// The line for each statement of `after`, which a pass made in place of the statements
/// `replaced`, in order. A statement a pass only renamed has the shape of the one it was. One a
/// pass split into several, or made from others, still writes or reads their locals: the most
/// telling is the one it shares the most locals with, a local fewer of them name counting for
/// more and one both write for twice as much, then one of the same kind, then the one sharing
/// the most other names, such as the functions both call. Failing all of these, the next one
/// of the same kind; and a statement nothing tells apart names the line of the one before it
/// when that was split, else of the next one.
fn rewritten_lines(
    replaced: &[(String, Vec<SourceLine>)],
    after: &[String],
    locals: &FxHashSet<&str>,
) -> Vec<Vec<SourceLine>> {
    let candidates: Vec<Rewritten> =
        replaced.iter().map(|(head, _)| Rewritten::of(head, locals)).collect();
    let mut naming: FxHashMap<&str, usize> = FxHashMap::default();
    for candidate in &candidates {
        for name in candidate.locals.iter().chain(&candidate.others) {
            *naming.entry(name).or_default() += 1;
        }
    }
    let mut last: Option<usize> = None;
    let mut untold = 0;
    let mut lines = Vec::with_capacity(after.len());
    for head in after {
        let statement = Rewritten::of(head, locals);
        let next = last.map_or(0, |last| last + 1);
        let same_kind = |at: &usize| kind(&replaced[*at].0) == kind(head);
        let same_shape = (next..replaced.len()).find(|&at| candidates[at].shape == statement.shape);
        // Ties go to the earliest after the last taken, which is taken again only for more.
        let most_shared = (next..replaced.len())
            .chain(last)
            .map(|at| (at, statement.likeness(&candidates[at], &naming, same_kind(&at))))
            .filter(|(_, likeness)| likeness.0 > 0.0)
            .fold(None, |best: Option<(usize, Likeness)>, (at, likeness)| match best {
                Some((_, most)) if most >= likeness => best,
                _ => Some((at, likeness)),
            })
            .map(|(at, _)| at);
        let taken = match (same_shape, most_shared) {
            (Some(at), _) => {
                untold = at + 1;
                Some(at)
            }
            (None, Some(at)) => {
                untold = at;
                Some(at)
            }
            (None, None) => (next..replaced.len()).find(same_kind).inspect(|at| untold = at + 1),
        };
        last = taken.or(last);
        let line = taken.unwrap_or_else(|| untold.min(replaced.len().saturating_sub(1)));
        lines.push(replaced.get(line).map(|(_, lines)| lines.clone()).unwrap_or_default());
    }
    lines
}

/// How much a statement shares with one a pass may have made it from: the locals, whether it is
/// of the same kind, the other names.
type Likeness = (f64, bool, f64);

/// What tells which statement a pass made a statement from: its [`head`] with the names taken
/// out, the locals it writes, the ones it writes or reads, and the other names in it.
struct Rewritten<'a> {
    shape: String,
    writes: FxHashSet<&'a str>,
    locals: FxHashSet<&'a str>,
    others: FxHashSet<&'a str>,
}

impl<'a> Rewritten<'a> {
    fn of(head: &'a str, locals: &FxHashSet<&str>) -> Rewritten<'a> {
        let shape = head.split('"').step_by(2).collect::<Vec<_>>().join("\"\"");
        let writes = written_names(head).into_iter().collect();
        let (local, others) = quoted(head).map(local_name).partition(|name| locals.contains(name));
        Rewritten { shape, writes, locals: local, others }
    }

    fn likeness(
        &self,
        candidate: &Rewritten,
        naming: &FxHashMap<&str, usize>,
        same_kind: bool,
    ) -> Likeness {
        let rarity = |name: &&str| 1.0 / naming[name] as f64;
        let both_write =
            |name: &&str| self.writes.contains(name) && candidate.writes.contains(name);
        let shared_locals = self.locals.iter().filter(|name| candidate.locals.contains(*name));
        let shared_others = self.others.iter().filter(|name| candidate.others.contains(*name));
        let locals =
            shared_locals.map(|name| rarity(name) * if both_write(name) { 2.0 } else { 1.0 });
        (locals.sum(), same_kind, shared_others.map(rarity).sum())
    }
}

/// The locals the statements of `heads` define or assign.
fn locals_of<'a>(heads: impl Iterator<Item = &'a str>) -> FxHashSet<&'a str> {
    heads.flat_map(written_names).collect()
}

/// The locals a [`head`] defines or assigns, each as [`local_name`] names it.
fn written_names(head: &str) -> Vec<&str> {
    let written: Vec<&str> = match kind(head) {
        "Define" => section(head, "names: [", "]").map_or(vec![], |names| quoted(names).collect()),
        "Variable" | "IfAssert" => first_quoted(section(head, "name: ", "")).into_iter().collect(),
        "Counting" | "CountingDown" => {
            first_quoted(section(head, "variable: ", "")).into_iter().collect()
        }
        "Range" => {
            section(head, "Range {", ", iterable: ").map_or(vec![], |loop_| quoted(loop_).collect())
        }
        "Assign" => section(head, "targets: [", "], values: [").map_or(vec![], assigned),
        _ => vec![],
    };
    written.into_iter().map(local_name).filter(|name| !name.is_empty() && *name != "_").collect()
}

/// The locals the targets of an assignment write: the identifiers in them that are not called.
fn assigned(targets: &str) -> Vec<&str> {
    let pieces = targets.split("Identifier(").collect::<Vec<_>>();
    let pieces = pieces.windows(2).filter(|pair| !pair[0].ends_with("function: "));
    pieces.filter_map(|pair| quoted(pair[1]).next()).collect()
}

/// The text of `head` between the first `from` and the first `to` after it, or its end.
fn section<'a>(head: &'a str, from: &str, to: &str) -> Option<&'a str> {
    let (_, rest) = head.split_once(from)?;
    if to.is_empty() {
        return Some(rest);
    }
    Some(rest.split_once(to)?.0)
}

fn first_quoted(text: Option<&str>) -> Option<&str> {
    quoted(text?).next()
}

fn quoted(text: &str) -> impl Iterator<Item = &str> {
    text.split('"').skip(1).step_by(2)
}

/// A local's name, the loop over indices of elements named after them included: `xIndex` is `x`.
fn local_name(name: &str) -> &str {
    name.strip_suffix("Index").unwrap_or(name)
}

/// The statement of `before` that a statement a pass moved out of order was: a loop or a
/// definition that is the same apart from what it iterates, or for a definition of what a loop
/// iterated, that loop.
fn moved_from(
    head: &str,
    before: &[(String, Vec<SourceLine>)],
    used: &mut FxHashSet<usize>,
) -> Option<usize> {
    if !MOVABLE_KINDS.contains(&kind(head)) {
        return None;
    }
    let loose = without_iterable(head);
    let same = (0..before.len()).find(|at| {
        !used.contains(at) && (before[*at].0 == head || without_iterable(&before[*at].0) == loose)
    });
    if let Some(at) = same {
        used.insert(at);
        return Some(at);
    }
    let value = defined_value(head)?;
    (0..before.len()).find(|&at| iterable(&before[at].0) == Some(value))
}

const LARGEST_ALIGNMENT: usize = 4_000_000;

/// The statement of `before` each statement of `after` is, in increasing order, as many of them
/// as there can be: a statement an inlined body repeats does not take the place of the caller's.
fn most_matches_in_order(before: &[&str], after: &[String]) -> Vec<Option<usize>> {
    let mut ids: FxHashMap<&str, usize> = FxHashMap::default();
    for head in before.iter().copied().chain(after.iter().map(String::as_str)) {
        let next = ids.len();
        ids.entry(head).or_insert(next);
    }
    let before: Vec<usize> = before.iter().map(|head| ids[head]).collect();
    let after: Vec<usize> = after.iter().map(|head| ids[head.as_str()]).collect();
    let width = before.len() + 1;
    let mut longest = vec![0u32; (after.len() + 1) * width];
    for row in (0..after.len()).rev() {
        for column in (0..before.len()).rev() {
            longest[row * width + column] = if after[row] == before[column] {
                longest[(row + 1) * width + column + 1] + 1
            } else {
                longest[(row + 1) * width + column].max(longest[row * width + column + 1])
            };
        }
    }
    let mut matched = vec![None; after.len()];
    let (mut row, mut column) = (0, 0);
    while row < after.len() && column < before.len() {
        let here = longest[row * width + column];
        if after[row] == before[column] && here == longest[(row + 1) * width + column + 1] + 1 {
            matched[row] = Some(column);
            row += 1;
            column += 1;
        } else if longest[(row + 1) * width + column] >= longest[row * width + column + 1] {
            row += 1;
        } else {
            column += 1;
        }
    }
    matched
}

/// The statement of `before` each statement of `after` is, in increasing order, taking the
/// first that fits.
fn first_matches_in_order(before: &[&str], after: &[String]) -> Vec<Option<usize>> {
    let mut positions: FxHashMap<&str, VecDeque<usize>> = FxHashMap::default();
    for (at, head) in before.iter().enumerate() {
        positions.entry(head).or_default().push_back(at);
    }
    let mut matched: Vec<Option<usize>> = Vec::with_capacity(after.len());
    let mut next = 0;
    for head in after {
        let found = positions.get_mut(head.as_str()).and_then(|queue| {
            while queue.front().is_some_and(|&at| at < next) {
                queue.pop_front();
            }
            queue.pop_front()
        });
        if let Some(at) = found {
            next = at + 1;
        }
        matched.push(found);
    }
    matched
}

/// The statement without the numbers that keep the names an inlined body binds apart from the
/// caller's: `itemǂ2` is `item`.
fn without_fresh_suffixes(head: &str) -> String {
    let mut plain = String::with_capacity(head.len());
    let mut characters = head.chars().peekable();
    while let Some(character) = characters.next() {
        if character != 'ǂ' {
            plain.push(character);
            continue;
        }
        while characters.next_if(char::is_ascii_digit).is_some() {}
    }
    plain
}

const MOVABLE_KINDS: &[&str] = &["Define", "Counting", "CountingDown", "Range", "Loop"];

fn iterable_span(head: &str) -> Option<(usize, usize)> {
    head.strip_prefix("Range {")?;
    let start = head.find(", iterable: ")?;
    let end = head.rfind(", body: ")?;
    (start < end).then_some((start, end))
}

fn iterable(head: &str) -> Option<&str> {
    let (start, end) = iterable_span(head)?;
    Some(&head[start + ", iterable: ".len()..end])
}

fn without_iterable(head: &str) -> String {
    match iterable_span(head) {
        Some((start, end)) => format!("{}{}", &head[..start], &head[end..]),
        None => head.to_string(),
    }
}

fn defined_value(head: &str) -> Option<&str> {
    let values = head.strip_prefix("Define { names: ")?.split_once(", values: [")?.1;
    values.strip_suffix("] }")
}

/// The kind of statement a [`head`] is: `If`, `Assign`, `Define` and so on.
fn kind(head: &str) -> &str {
    head.split(|character: char| !character.is_alphanumeric()).next().unwrap_or(head)
}

/// The statement apart from the blocks in it, function literals' bodies included: the blocks are
/// taken out while it is written and put back after.
fn head(statement: &mut GoStatement) -> String {
    struct Take(Vec<Vec<GoStatement>>);
    impl Walk for Take {
        fn block(&mut self, body: &mut Vec<GoStatement>) {
            self.0.push(std::mem::take(body));
        }
    }
    struct Restore(std::vec::IntoIter<Vec<GoStatement>>);
    impl Walk for Restore {
        fn block(&mut self, body: &mut Vec<GoStatement>) {
            *body = self.0.next().unwrap_or_default();
        }
    }
    let mut blocks = Take(vec![]);
    blocks.statement(statement);
    let head = format!("{statement:?}");
    Restore(blocks.0.into_iter()).statement(statement);
    head
}
