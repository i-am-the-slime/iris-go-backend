//! Recursive functions whose cells point only at memory of the same call.
//!
//! A rewrite of a syntax tree such as
//!
//! ```go
//! func rewrite(value *Expr) *Expr {
//!     switch value.Tag {
//!     case ExprLit:
//!         return &Expr{Tag: ExprLit, FieldA0: value.FieldA0}
//!     case ExprNeg:
//!         scrutinee := rewrite(value.FieldB0)
//!         if scrutinee.Tag == ExprNeg {
//!             return scrutinee.FieldB0
//!         }
//!         return &Expr{Tag: ExprNeg, FieldB0: scrutinee}
//!     ...
//! ```
//!
//! takes a tree and builds a new one that shares no part of the old. Every
//! cell such a function builds may come from one `alloc.Cells` chunk per
//! outermost call ([`super::builders`]), because no cell of the chunk points at
//! memory older than the call. A cell the call dropped, kept alive by a
//! neighbour in its chunk, then keeps nothing alive but more of what the call
//! allocated, never the earlier versions of a structure that a loop keeps
//! updating. A function that shares what it takes, as an insertion into a
//! tree shares the subtrees beside its path, is no such function.
//!
//! The check follows every pointer through the function's body as two facts:
//! whether it may point at older memory (a parameter, or what another function
//! answers), and whether it may point at young memory, which the call
//! allocated (a struct it built, what a call of itself answers, or again a
//! parameter, since the calls of itself are handed their own cells). An older
//! pointer is never returned or written into young memory, and a young pointer
//! is never handed to another function, which might write an older one into
//! it.

use rustc_hash::{FxHashMap, FxHashSet};

use super::scalars::{Structs, structs_of};
use crate::syntax::{GoBuiltin, GoDeclaration, GoExpression, GoStatement, GoType, GoUnaryOperator};

/// The predeclared types that hold no pointer.
const SCALARS: &[&str] = &[
    "bool", "byte", "float32", "float64", "int", "int8", "int16", "int32", "int64", "rune",
    "string", "uint", "uint8", "uint16", "uint32", "uint64", "uintptr",
];

/// What a module declares that the check reads: its structs, the other types it names, its
/// package-level variables and its functions' results.
pub(super) struct Module {
    structs: Structs,
    named: FxHashMap<String, GoType>,
    globals: FxHashSet<String>,
    functions: FxHashMap<String, Option<GoType>>,
}

impl Module {
    /// The module of the functions in `declarations` and the types in `type_declarations`.
    pub(super) fn of(
        declarations: &[GoDeclaration],
        type_declarations: &[GoDeclaration],
    ) -> Module {
        let all = || declarations.iter().chain(type_declarations);
        let mut named = FxHashMap::default();
        let mut globals = FxHashSet::default();
        let mut functions = FxHashMap::default();
        for declaration in all() {
            match declaration {
                GoDeclaration::Type { name, type_, .. }
                | GoDeclaration::Alias { name, type_, .. } => {
                    named.insert(name.clone(), type_.clone());
                }
                GoDeclaration::Variable { name, .. } | GoDeclaration::Constant { name, .. } => {
                    globals.insert(name.clone());
                }
                GoDeclaration::Constants { names, .. } => globals.extend(names.iter().cloned()),
                GoDeclaration::Function { name, result, .. } => {
                    functions.insert(name.clone(), result.clone());
                }
                _ => {}
            }
        }
        let structs = structs_of(&all().cloned().collect::<Vec<_>>());
        Module { structs, named, globals, functions }
    }

    /// Whether a value of `type_` may hold a pointer. A type of another package might.
    fn holds_pointers(&self, type_: &GoType) -> bool {
        self.holds_pointers_within(type_, 0)
    }

    fn holds_pointers_within(&self, type_: &GoType, depth: usize) -> bool {
        match type_ {
            GoType::Int
            | GoType::Float64
            | GoType::Bool
            | GoType::Rune
            | GoType::String
            | GoType::EmptyStruct => false,
            GoType::Named(name) if SCALARS.contains(&name.as_str()) => false,
            GoType::Named(name) => match (self.named.get(name), depth < 8) {
                (Some(type_), true) => self.holds_pointers_within(type_, depth + 1),
                _ => true,
            },
            GoType::Array(_, element) => self.holds_pointers_within(element, depth),
            GoType::Struct(fields) => {
                fields.iter().any(|field| self.holds_pointers_within(&field.type_, depth))
            }
            _ => true,
        }
    }

    fn field_type(&self, type_: Option<&GoType>, field: &str) -> Option<GoType> {
        let Some(GoType::Pointer(pointee)) = type_ else { return None };
        let GoType::Named(name) = pointee.as_ref() else { return None };
        let fields = self.structs.get(name)?;
        let (_, type_) = fields.iter().find(|(name, _)| name == field)?;
        Some(type_.clone())
    }
}

/// Whether every cell `name` builds points only at cells of the same call ([module docs](self)).
pub(super) fn builds_self_contained_cells(
    module: &Module,
    name: &str,
    parameters: &[(String, GoType)],
    body: &[GoStatement],
) -> bool {
    let mut check = Check { module, name, parameters, locals: FxHashMap::default(), holds: true };
    loop {
        let before = check.locals.clone();
        check.block(body, false);
        if check.locals == before || !check.holds {
            break;
        }
    }
    check.block(body, true);
    check.holds
}

/// Where a value may point.
#[derive(Clone, PartialEq, Default)]
struct Pointer {
    /// At memory the call did not allocate.
    older: bool,
    /// At memory the call allocated: a cell of its chunk, or another struct it built.
    young: bool,
    type_: Option<GoType>,
}

impl Pointer {
    fn scalar(type_: Option<GoType>) -> Pointer {
        Pointer { older: false, young: false, type_ }
    }

    fn anything() -> Pointer {
        Pointer { older: true, young: true, type_: None }
    }

    fn join(&self, other: &Pointer) -> Pointer {
        Pointer {
            older: self.older || other.older,
            young: self.young || other.young,
            type_: (self.type_ == other.type_).then(|| self.type_.clone()).flatten(),
        }
    }
}

struct Check<'a> {
    module: &'a Module,
    name: &'a str,
    parameters: &'a [(String, GoType)],
    locals: FxHashMap<String, Pointer>,
    holds: bool,
}

impl Check<'_> {
    /// Learns what the block's locals hold, and once they are known (`judging`), whether the
    /// block keeps to the rules.
    fn block(&mut self, body: &[GoStatement], judging: bool) {
        for statement in body {
            self.statement(statement, judging);
        }
    }

    fn statement(&mut self, statement: &GoStatement, judging: bool) {
        match statement {
            GoStatement::Define { names, values } if names.len() == values.len() => {
                for (name, value) in names.iter().zip(values) {
                    let pointer = self.pointer(value, judging);
                    self.bind(name, pointer);
                }
            }
            GoStatement::Define { names, values } => {
                values.iter().for_each(|value| self.calls_in(value, judging));
                names.iter().for_each(|name| self.bind(name, Pointer::anything()));
            }
            GoStatement::Variable { name, type_, value } => {
                let pointer = match value {
                    Some(value) => self.pointer(value, judging),
                    None => Pointer::scalar(Some(type_.clone())),
                };
                self.bind(name, pointer);
            }
            GoStatement::Assign { targets, values } if targets.len() == values.len() => {
                for (target, value) in targets.iter().zip(values) {
                    let pointer = self.pointer(value, judging);
                    self.assign(target, pointer, judging);
                }
            }
            GoStatement::Assign { targets, values } => {
                values.iter().for_each(|value| self.calls_in(value, judging));
                for target in targets {
                    self.assign(target, Pointer::anything(), judging);
                }
            }
            GoStatement::Return(Some(value)) => {
                let pointer = self.pointer(value, judging);
                if judging && (pointer.older || matches!(value, GoExpression::Results(_))) {
                    self.holds = false;
                }
            }
            GoStatement::Expression(value) | GoStatement::Defer(value) => {
                self.calls_in(value, judging)
            }
            GoStatement::If { condition, then, otherwise } => {
                self.calls_in(condition, judging);
                self.block(then, judging);
                self.block(otherwise, judging);
            }
            GoStatement::Switch { value, cases, default } => {
                if let Some(value) = value {
                    self.calls_in(value, judging);
                }
                for case in cases {
                    case.values.iter().for_each(|value| self.calls_in(value, judging));
                    self.block(&case.body, judging);
                }
                if let Some(default) = default {
                    self.block(&default.body, judging);
                }
            }
            GoStatement::IfAssert { name, value, then, .. } => {
                let pointer = self.pointer(value, judging);
                self.bind(name, Pointer { type_: None, ..pointer });
                self.block(then, judging);
            }
            GoStatement::Range { index, element, iterable, body } => {
                let pointer = self.pointer(iterable, judging);
                if let Some(index) = index {
                    self.bind(index, Pointer::scalar(Some(GoType::Int)));
                }
                self.bind(element, Pointer { type_: None, ..pointer });
                self.block(body, judging);
            }
            GoStatement::Counting { variable, start, end, body } => {
                self.calls_in(start, judging);
                self.calls_in(end, judging);
                self.bind(variable, Pointer::scalar(Some(GoType::Int)));
                self.block(body, judging);
            }
            GoStatement::CountingDown { variable, start, body } => {
                self.calls_in(start, judging);
                self.bind(variable, Pointer::scalar(Some(GoType::Int)));
                self.block(body, judging);
            }
            GoStatement::Loop(body) | GoStatement::LabeledLoop { body, .. } => {
                self.block(body, judging)
            }
            GoStatement::Return(None)
            | GoStatement::Continue
            | GoStatement::Break
            | GoStatement::BreakTo(_)
            | GoStatement::Line(_) => {}
        }
    }

    fn bind(&mut self, name: &str, pointer: Pointer) {
        if self.is_parameter(name) {
            return;
        }
        let joined = match self.locals.get(name) {
            Some(known) => known.join(&pointer),
            None => pointer,
        };
        self.locals.insert(name.to_string(), joined);
    }

    /// An assignment: a local, or an element of a local array, learns what it may hold.
    fn assign(&mut self, target: &GoExpression, pointer: Pointer, judging: bool) {
        match target.unattributed() {
            GoExpression::Identifier(name) => self.bind(name, pointer),
            GoExpression::Field { value, name } => {
                let base = self.pointer(value, judging);
                let field = self.module.field_type(base.type_.as_ref(), name);
                if field.is_none_or(|field| self.module.holds_pointers(&field)) {
                    self.write(&base, &pointer, judging);
                }
            }
            GoExpression::Index { value, index } => {
                self.calls_in(index, judging);
                let base = self.pointer(value, judging);
                match value.unattributed() {
                    GoExpression::Identifier(array)
                        if matches!(base.type_, Some(GoType::Array(..)))
                            && self.locals.contains_key(array) =>
                    {
                        self.bind(array, Pointer { type_: base.type_.clone(), ..pointer })
                    }
                    _ => self.write(&base, &pointer, judging),
                }
            }
            GoExpression::Unary { operator: GoUnaryOperator::Dereference, operand } => {
                let base = self.pointer(operand, judging);
                self.write(&base, &pointer, judging);
            }
            _ => {
                if judging {
                    self.holds = false;
                }
            }
        }
    }

    /// A write through `base`: a pointer goes only into memory of the call, and never one
    /// older than the call, so that what a pointer read back may point at stays known.
    fn write(&mut self, base: &Pointer, pointer: &Pointer, judging: bool) {
        let points = pointer.older || pointer.young;
        let into_the_call = base.young && !base.older && !pointer.older;
        if judging && points && !into_the_call {
            self.holds = false;
        }
    }

    fn is_parameter(&self, name: &str) -> bool {
        self.parameters.iter().any(|(parameter, _)| parameter == name)
    }

    /// Checks the calls in an expression whose value goes nowhere.
    fn calls_in(&mut self, value: &GoExpression, judging: bool) {
        self.pointer(value, judging);
    }

    /// Where a value may point, checking the calls in it on the way.
    fn pointer(&mut self, value: &GoExpression, judging: bool) -> Pointer {
        match value {
            GoExpression::Attributed { value, .. } => self.pointer(value, judging),
            GoExpression::Identifier(name) => self.identifier(name, judging),
            GoExpression::Qualified { .. } => Pointer::scalar(None),
            GoExpression::Integer(_) => Pointer::scalar(Some(GoType::Int)),
            GoExpression::Float(_) => Pointer::scalar(Some(GoType::Float64)),
            GoExpression::String(_) | GoExpression::Utf16(_) => {
                Pointer::scalar(Some(GoType::String))
            }
            GoExpression::Rune(_) => Pointer::scalar(Some(GoType::Rune)),
            GoExpression::Boolean(_) => Pointer::scalar(Some(GoType::Bool)),
            GoExpression::Binary { left, right, .. } => {
                self.pointer(left, judging);
                self.pointer(right, judging);
                Pointer::scalar(None)
            }
            GoExpression::Unary { operator: GoUnaryOperator::Dereference, operand } => {
                Pointer { type_: None, ..self.pointer(operand, judging) }
            }
            GoExpression::Unary { operand, .. } => {
                self.pointer(operand, judging);
                Pointer::scalar(None)
            }
            GoExpression::Field { value, name } => {
                let base = self.pointer(value, judging);
                match self.module.field_type(base.type_.as_ref(), name) {
                    Some(field) if !self.module.holds_pointers(&field) => {
                        Pointer::scalar(Some(field))
                    }
                    field => Pointer { type_: field, ..base },
                }
            }
            GoExpression::Index { value, index } => {
                self.pointer(index, judging);
                Pointer { type_: None, ..self.pointer(value, judging) }
            }
            GoExpression::Slice { value, low, high } => {
                low.iter().chain(high.iter()).for_each(|bound| self.calls_in(bound, judging));
                self.pointer(value, judging)
            }
            GoExpression::Conversion { type_, value } => {
                let pointer = self.pointer(value, judging);
                match self.module.holds_pointers(type_) {
                    true => Pointer { type_: Some(type_.clone()), ..pointer },
                    false => Pointer::scalar(Some(type_.clone())),
                }
            }
            GoExpression::TypeAssertion { value, type_ } => {
                Pointer { type_: Some(type_.clone()), ..self.pointer(value, judging) }
            }
            GoExpression::Address(composite) => match composite.as_ref() {
                GoExpression::Composite { type_, fields } => {
                    let held = self.held(type_, fields, judging);
                    let type_ = Some(GoType::Pointer(Box::new(type_.clone())));
                    Pointer { young: true, type_, ..held }
                }
                _ => {
                    self.pointer(composite, judging);
                    Pointer::anything()
                }
            },
            GoExpression::Composite { type_, fields } => {
                Pointer { type_: Some(type_.clone()), ..self.held(type_, fields, judging) }
            }
            GoExpression::Call { function, arguments } => self.call(function, arguments, judging),
            GoExpression::Function { .. }
            | GoExpression::Spread(_)
            | GoExpression::Instantiation { .. }
            | GoExpression::Type(_)
            | GoExpression::Results(_) => {
                if judging {
                    self.holds = false;
                }
                Pointer::anything()
            }
        }
    }

    fn identifier(&self, name: &str, judging: bool) -> Pointer {
        if let Some((_, type_)) = self.parameters.iter().find(|(parameter, _)| parameter == name) {
            return match self.module.holds_pointers(type_) {
                true => Pointer { type_: Some(type_.clone()), ..Pointer::anything() },
                false => Pointer::scalar(Some(type_.clone())),
            };
        }
        if let Some(local) = self.locals.get(name) {
            return local.clone();
        }
        let lasting = name == "nil"
            || self.module.globals.contains(name)
            || self.module.functions.contains_key(name);
        match (lasting, judging) {
            (true, _) => Pointer::scalar(None),
            (false, true) => Pointer::anything(),
            (false, false) => Pointer::default(),
        }
    }

    /// Where the pointers in a struct's fields may point.
    fn held(
        &mut self,
        type_: &GoType,
        fields: &[(Option<String>, GoExpression)],
        judging: bool,
    ) -> Pointer {
        let declared = match type_ {
            GoType::Named(name) => self.module.structs.get(name).cloned(),
            _ => None,
        };
        let mut held = Pointer::scalar(None);
        for (position, (field, value)) in fields.iter().enumerate() {
            let pointer = self.pointer(value, judging);
            let field_type = declared.as_ref().and_then(|declared| match field {
                Some(field) => declared.iter().find(|(name, _)| name == field),
                None => declared.get(position),
            });
            if field_type.is_none_or(|(_, type_)| self.module.holds_pointers(type_)) {
                held = held.join(&pointer);
            }
        }
        held
    }

    fn call(
        &mut self,
        function: &GoExpression,
        arguments: &[GoExpression],
        judging: bool,
    ) -> Pointer {
        let passed: Vec<Pointer> =
            arguments.iter().map(|argument| self.pointer(argument, judging)).collect();
        let GoExpression::Identifier(name) = function.unattributed() else {
            let callee = self.pointer(function, judging);
            if judging && (callee.young || passed.iter().any(|pointer| pointer.young)) {
                self.holds = false;
            }
            return Pointer { older: true, young: false, type_: None };
        };
        if self.is_parameter(name) || self.locals.contains_key(name) {
            if judging && passed.iter().any(|pointer| pointer.young) {
                self.holds = false;
            }
            return Pointer { older: true, young: false, type_: None };
        }
        if name == self.name {
            let result = self.module.functions.get(name).cloned().flatten();
            return Pointer { older: false, young: true, type_: result };
        }
        let reads_only = function.is_one_of(&[GoBuiltin::Len, GoBuiltin::Cap]);
        if judging && !reads_only && passed.iter().any(|pointer| pointer.young) {
            self.holds = false;
        }
        match self.module.functions.get(name).cloned().flatten() {
            Some(result) if !self.module.holds_pointers(&result) => Pointer::scalar(Some(result)),
            result => Pointer { older: true, young: false, type_: result },
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::syntax::StructField;

    /// `type Tree struct { Left *Tree; Right *Tree; Key int }`.
    fn tree_type() -> GoDeclaration {
        let field =
            |name: &str, type_: GoType| StructField { name: name.into(), type_, label: None };
        let tree = || GoType::Pointer(Box::new(GoType::Named("Tree".into())));
        GoDeclaration::Type {
            name: "Tree".into(),
            type_: GoType::Struct(vec![
                field("Left", tree()),
                field("Right", tree()),
                field("Key", GoType::Int),
            ]),
            line: None,
            member_lines: vec![],
        }
    }

    fn identifier(name: &str) -> GoExpression {
        GoExpression::Identifier(name.into())
    }

    fn field(value: &str, name: &str) -> GoExpression {
        GoExpression::Field { value: Box::new(identifier(value)), name: name.into() }
    }

    fn call(function: &str, arguments: Vec<GoExpression>) -> GoExpression {
        GoExpression::Call { function: Box::new(identifier(function)), arguments }
    }

    /// `&Tree{Left: left, Right: right, Key: tree.Key}`.
    fn node(left: GoExpression, right: GoExpression) -> GoExpression {
        GoExpression::Address(Box::new(GoExpression::Composite {
            type_: GoType::Named("Tree".into()),
            fields: vec![
                (Some("Left".into()), left),
                (Some("Right".into()), right),
                (Some("Key".into()), field("tree", "Key")),
            ],
        }))
    }

    /// `func mirror(tree *Tree) *Tree { left := mirror(tree.Left); …; return result }`.
    fn self_contained(result: GoExpression, before: Vec<GoStatement>) -> bool {
        let tree = GoType::Pointer(Box::new(GoType::Named("Tree".into())));
        let mut body = vec![GoStatement::Define {
            names: vec!["left".into()],
            values: vec![call("mirror", vec![field("tree", "Left")])],
        }];
        body.extend(before);
        body.push(GoStatement::Return(Some(result)));
        let function = GoDeclaration::Function {
            name: "mirror".into(),
            parameters: vec![("tree".into(), tree.clone())],
            result: Some(tree.clone()),
            body: body.clone(),
        };
        let module = Module::of(&[function], &[tree_type()]);
        builds_self_contained_cells(&module, "mirror", &[("tree".into(), tree)], &body)
    }

    #[test]
    fn a_tree_rebuilt_from_calls_of_itself_is_self_contained() {
        let rebuilt = node(call("mirror", vec![field("tree", "Right")]), identifier("left"));
        assert!(self_contained(rebuilt, vec![]));
    }

    #[test]
    fn a_cell_of_the_call_may_be_returned_or_written_with_another() {
        let written = GoStatement::Assign {
            targets: vec![field("left", "Right")],
            values: vec![call("mirror", vec![field("tree", "Right")])],
        };
        assert!(self_contained(field("left", "Left"), vec![written]));
    }

    #[test]
    fn a_cell_holding_a_subtree_it_was_handed_is_not() {
        let shared = node(identifier("left"), field("tree", "Right"));
        assert!(!self_contained(shared, vec![]));
    }

    #[test]
    fn returning_what_it_was_handed_is_not() {
        assert!(!self_contained(field("tree", "Right"), vec![]));
    }

    #[test]
    fn writing_a_handed_subtree_into_a_cell_of_the_call_is_not() {
        let written = GoStatement::Assign {
            targets: vec![field("left", "Right")],
            values: vec![field("tree", "Right")],
        };
        assert!(!self_contained(identifier("left"), vec![written]));
    }

    #[test]
    fn writing_a_cell_of_the_call_into_a_tree_it_was_handed_is_not() {
        let written = GoStatement::Assign {
            targets: vec![field("tree", "Left")],
            values: vec![identifier("left")],
        };
        assert!(!self_contained(identifier("left"), vec![written]));
    }

    #[test]
    fn handing_a_cell_of_the_call_to_another_function_is_not() {
        let handed = GoStatement::Expression(call("balance", vec![identifier("left")]));
        assert!(!self_contained(identifier("left"), vec![handed]));
    }

    #[test]
    fn a_local_that_once_held_a_handed_subtree_is_not() {
        let reassigned = GoStatement::Assign {
            targets: vec![identifier("left")],
            values: vec![field("tree", "Left")],
        };
        assert!(!self_contained(identifier("left"), vec![reassigned]));
    }
}
