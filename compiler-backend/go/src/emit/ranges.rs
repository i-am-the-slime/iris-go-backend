//! Range loops that read their element in place.
//!
//! `for _, element := range array` copies every element into `element`, a block
//! copy per iteration for a large struct even when the body reads one or two
//! fields. When every use of `element` reads a field, the loop becomes
//! `for index := range array` and `element.field` becomes `array[index].field`.
//! Arrays are immutable, so each read sees what the copy would have held. Only
//! structs and pointers to them have fields, so scalar loops keep reading well.
//!
//! A loop over a wide struct whose body reads more fields, or uses the element whole, points at
//! the element instead: `for index := range array { element := &array[index]`, with each whole
//! use reading `*element`, and `&element` handed to a parameter that only reads through it
//! becoming `element`. Go keeps a struct of more than four words in memory, so the copy is a block
//! move per iteration however few of its fields the body reads. A body that reads most of the
//! element's words field by field keeps its copy, which then costs little more than the reads.
//!
//! A loop keeps its copy when the element is assigned or addressed, or a part of it is, when a
//! closure reads it (the closure could outlive a later reassignment of the array variable, or a
//! later write to an array no one else holds), when a method may be called on it, or when the
//! array variable may change during the loop.

use rustc_hash::{FxHashMap, FxHashSet};

use super::counted_loops::local_types;
use super::scalars::Structs;
use super::wide_parameters::{ReadOnlyPointers, words};
use crate::go_traversal::{self, Walk, each_expression_in_statement};
use crate::syntax::{GoBuiltin, GoDeclaration, GoExpression, GoStatement, GoType, GoUnaryOperator};

pub fn read_elements_in_place(declarations: &mut [GoDeclaration]) {
    let read_only = ReadOnlyPointers::default();
    for declaration in declarations {
        let names = declaration.all_names();
        go_traversal::declaration(&mut InPlace { names, read_only: &read_only }, declaration);
    }
}

/// Rewrites the range loops over arrays of wide structs whose element is only read to point at
/// the element.
pub(super) fn point_at_wide_elements(
    declarations: &mut [GoDeclaration],
    structs: &Structs,
    read_only: &ReadOnlyPointers,
) {
    let mut globals = global_types(declarations);
    let changed = Changes::of(declarations.iter_mut());
    globals.retain(|name, _| !changed.assigned.contains(name) && !changed.addressed.contains(name));
    for declaration in declarations {
        if !ranges_over_named_array(declaration) {
            continue;
        }
        let types = array_types(declaration, &globals, structs);
        let names = declaration.all_names();
        let changed = Changes::of([&mut *declaration]);
        let unsteady = changed.addressed.union(&changed.assigned_by_closures).cloned().collect();
        let mut pointing = Pointing { names, types, unsteady, structs, read_only };
        go_traversal::declaration(&mut pointing, declaration);
    }
}

/// The fewest words of an element a loop points at: Go keeps a struct of up to four words in
/// registers, where copying it costs nothing.
const WIDE_ELEMENT: usize = 5;

struct InPlace<'a> {
    /// Every name the declaration uses, so that a new index shadows none.
    names: FxHashSet<String>,
    read_only: &'a ReadOnlyPointers,
}

impl Walk for InPlace<'_> {
    fn statement(&mut self, statement: &mut GoStatement) {
        go_traversal::statement(self, statement);
        let GoStatement::Range { index, element, iterable, body } = statement else { return };
        if let GoExpression::Identifier(array) = iterable
            && element != "_"
            && reads_in_place(&uses(body, element, array, self.read_only))
        {
            let index = index.get_or_insert_with(|| fresh(&mut self.names, element)).clone();
            let array = array.clone();
            let element = std::mem::replace(element, "_".to_string());
            read_from_array(body, &element, &array, &index);
        }
    }
}

struct Pointing<'a> {
    names: FxHashSet<String>,
    types: FxHashMap<String, GoType>,
    /// The variables that may change while a loop runs, by a closure or through a pointer.
    unsteady: FxHashSet<String>,
    structs: &'a Structs,
    read_only: &'a ReadOnlyPointers,
}

impl Walk for Pointing<'_> {
    fn statement(&mut self, statement: &mut GoStatement) {
        go_traversal::statement(self, statement);
        let GoStatement::Range { index, element, iterable, body } = statement else { return };
        if let GoExpression::Identifier(array) = iterable
            && element != "_"
            && !self.unsteady.contains(array)
            && let uses = uses(body, element, array, self.read_only)
            && uses.may_point()
            && self.pays(array, &uses)
        {
            let index = index.get_or_insert_with(|| fresh(&mut self.names, element)).clone();
            let element = std::mem::replace(element, "_".to_string());
            point_at_element(body, &element, array, &index);
        }
    }
}

impl Pointing<'_> {
    /// Whether pointing at the element saves more than it costs: the copy is a block move of a
    /// wide struct, and the pointer an index into the array at every step. A body that reads most
    /// of the element field by field loads about as much as the copy does, so it keeps the copy;
    /// one that uses the element whole saves the copy wherever it does not.
    fn pays(&self, array: &str, uses: &Check) -> bool {
        let Some(GoType::Slice(element)) = self.types.get(array) else { return false };
        let Some(fields) = self.fields_of(element) else { return false };
        let element_words = words(element, self.structs, 0);
        let read: usize = fields
            .iter()
            .filter(|(name, _)| uses.fields.contains(name))
            .map(|(_, type_)| words(type_, self.structs, 1))
            .sum();
        let wide = element_words >= WIDE_ELEMENT;
        wide && (uses.whole || uses.lent || 2 * read <= element_words)
    }

    fn fields_of(&self, element: &GoType) -> Option<Vec<(String, GoType)>> {
        match element {
            GoType::Named(name) => self.structs.get(name).cloned(),
            GoType::Struct(fields) => {
                Some(fields.iter().map(|field| (field.name.clone(), field.type_.clone())).collect())
            }
            _ => None,
        }
    }
}

/// Whether the declaration has a range loop over a variable, the only loops worth typing its
/// locals for.
fn ranges_over_named_array(declaration: &mut GoDeclaration) -> bool {
    struct Find(bool);
    impl Walk for Find {
        fn statement(&mut self, statement: &mut GoStatement) {
            if let GoStatement::Range { iterable: GoExpression::Identifier(_), element, .. } =
                statement
                && element != "_"
            {
                self.0 = true;
            }
            go_traversal::statement(self, statement);
        }
    }
    let mut find = Find(false);
    go_traversal::declaration(&mut find, declaration);
    find.0
}

/// The types of the variables a declaration may range over: its locals', where
/// [`local_types`], a slice literal or a `make` says, and the globals' it binds no local of.
fn array_types(
    declaration: &mut GoDeclaration,
    globals: &FxHashMap<String, GoType>,
    structs: &Structs,
) -> FxHashMap<String, GoType> {
    let mut types = local_types(declaration, structs);
    let mut bindings = Bindings::default();
    go_traversal::declaration(&mut bindings, declaration);
    if let GoDeclaration::Function { parameters, .. } = declaration {
        bindings.bind_parameters(parameters);
    }
    for (name, type_) in &bindings.all {
        if let Some(type_) = type_ {
            types.entry(name.clone()).or_insert_with(|| type_.clone());
        }
    }
    for (name, type_) in globals {
        if !bindings.all.contains_key(name) {
            types.insert(name.clone(), type_.clone());
        }
    }
    types
}

/// Every name a declaration binds, with the slice type every binding of it gives it, if one
/// does.
#[derive(Default)]
struct Bindings {
    all: FxHashMap<String, Option<GoType>>,
}

impl Bindings {
    fn bind(&mut self, name: &str, type_: Option<GoType>) {
        self.all
            .entry(name.to_string())
            .and_modify(|known| {
                if *known != type_ {
                    *known = None;
                }
            })
            .or_insert(type_);
    }

    fn bind_parameters(&mut self, parameters: &[(String, GoType)]) {
        for (name, type_) in parameters {
            self.bind(name, Some(type_.clone()));
        }
    }
}

impl Walk for Bindings {
    fn statement(&mut self, statement: &mut GoStatement) {
        match &*statement {
            GoStatement::Define { names, values } if names.len() == values.len() => {
                for (name, value) in names.iter().zip(values) {
                    self.bind(name, slice_type(value));
                }
            }
            GoStatement::Define { names, .. } => {
                names.iter().for_each(|name| self.bind(name, None))
            }
            GoStatement::Variable { name, type_, .. } => self.bind(name, Some(type_.clone())),
            GoStatement::IfAssert { name, type_, .. } => self.bind(name, Some(type_.clone())),
            GoStatement::Range { index, element, .. } => {
                index.iter().for_each(|index| self.bind(index, None));
                self.bind(element, None);
            }
            GoStatement::Counting { variable, .. } | GoStatement::CountingDown { variable, .. } => {
                self.bind(variable, None)
            }
            _ => {}
        }
        go_traversal::statement(self, statement);
    }

    fn expression(&mut self, value: &mut GoExpression) {
        if let GoExpression::Function { parameters, .. } = &*value {
            self.bind_parameters(parameters);
        }
        go_traversal::expression(self, value);
    }
}

/// The slice type a value has by its spelling: a slice literal's, or a `make`'s.
fn slice_type(value: &GoExpression) -> Option<GoType> {
    match value.unattributed() {
        GoExpression::Composite { type_: type_ @ GoType::Slice(_), .. } => Some(type_.clone()),
        GoExpression::Call { function, arguments } if function.is_builtin(GoBuiltin::Make) => {
            match arguments.first()? {
                GoExpression::Type(type_ @ GoType::Slice(_)) => Some(type_.clone()),
                _ => None,
            }
        }
        _ => None,
    }
}

/// The types of the global variables, as declared or as the function that initializes one
/// returns.
fn global_types(declarations: &[GoDeclaration]) -> FxHashMap<String, GoType> {
    let results: FxHashMap<&str, &GoType> = declarations
        .iter()
        .filter_map(|declaration| match declaration {
            GoDeclaration::Function { name, result: Some(result), .. } => {
                Some((name.as_str(), result))
            }
            _ => None,
        })
        .collect();
    let initialized_by = |value: &GoExpression| match value.unattributed() {
        GoExpression::Call { function, .. } => match function.unattributed() {
            GoExpression::Identifier(function) => results.get(function.as_str()).copied(),
            _ => None,
        },
        _ => None,
    };
    let mut globals = FxHashMap::default();
    for declaration in declarations {
        let GoDeclaration::Variable { name, type_, value, .. } = declaration else { continue };
        let known = type_.as_ref().or_else(|| initialized_by(value)).cloned();
        if let Some(type_) = known.or_else(|| slice_type(value)) {
            globals.insert(name.clone(), type_);
        }
    }
    globals
}

/// The variables some code assigns, a closure assigns, or takes the address of.
#[derive(Default)]
struct Changes {
    assigned: FxHashSet<String>,
    assigned_by_closures: FxHashSet<String>,
    addressed: FxHashSet<String>,
    /// Whether the code visited is inside a function literal.
    closure: bool,
}

impl Changes {
    fn of<'a>(declarations: impl IntoIterator<Item = &'a mut GoDeclaration>) -> Changes {
        let mut changes = Changes::default();
        for declaration in declarations {
            go_traversal::declaration(&mut changes, declaration);
        }
        changes
    }
}

impl Walk for Changes {
    fn statement(&mut self, statement: &mut GoStatement) {
        if let GoStatement::Assign { targets, .. } = &*statement {
            for target in targets {
                if let GoExpression::Identifier(name) = root(target) {
                    self.assigned.insert(name.clone());
                    if self.closure {
                        self.assigned_by_closures.insert(name.clone());
                    }
                }
            }
        }
        go_traversal::statement(self, statement);
    }

    fn expression(&mut self, value: &mut GoExpression) {
        if let GoExpression::Address(operand) = &*value
            && let GoExpression::Identifier(name) = &**operand
        {
            self.addressed.insert(name.clone());
        }
        if let GoExpression::Function { .. } = value {
            let outside = std::mem::replace(&mut self.closure, true);
            go_traversal::expression(self, value);
            self.closure = outside;
            return;
        }
        go_traversal::expression(self, value);
    }
}

fn fresh(names: &mut FxHashSet<String>, element: &str) -> String {
    let mut candidate = format!("{element}Index");
    let mut suffix = 2;
    while names.contains(&candidate) {
        candidate = format!("{element}Index{suffix}");
        suffix += 1;
    }
    names.insert(candidate.clone());
    candidate
}

/// Whether `element` only has its fields read in `body`, outside closures, and
/// `array` is neither rebound nor reassigned there. A body reading more than a couple of the
/// element's fields keeps its copy, which reads better than `array[index]` at each of them.
fn reads_in_place(uses: &Check) -> bool {
    uses.only_read()
        && !uses.whole
        && !uses.lent
        && !uses.fields.is_empty()
        && uses.fields.len() <= FIELDS_READ_IN_PLACE
}

/// The most distinct fields of an element a loop reads in place.
const FIELDS_READ_IN_PLACE: usize = 2;

fn uses<'a>(
    body: &mut Vec<GoStatement>,
    element: &'a str,
    array: &'a str,
    read_only: &'a ReadOnlyPointers,
) -> Check<'a> {
    let mut check = Check {
        element,
        array,
        read_only,
        fields: FxHashSet::default(),
        whole: false,
        lent: false,
        shared_part: false,
        refused: false,
        closure: false,
    };
    check.block(body);
    check
}

struct Check<'a> {
    element: &'a str,
    array: &'a str,
    read_only: &'a ReadOnlyPointers,
    fields: FxHashSet<String>,
    /// Whether the element is read whole.
    whole: bool,
    /// Whether the element's address is handed to a parameter that only reads through it.
    lent: bool,
    /// Whether a part of the element is addressed or sliced, which a pointer to the element would
    /// share with the array.
    shared_part: bool,
    refused: bool,
    /// Whether the code visited is inside a function literal.
    closure: bool,
}

impl Check<'_> {
    fn binds(&mut self, name: &str) {
        if name == self.element || name == self.array {
            self.refused = true;
        }
    }

    /// Whether the body reads the element, and only reads it and the array.
    fn only_read(&self) -> bool {
        !self.refused && (self.whole || self.lent || !self.fields.is_empty())
    }

    /// Whether a pointer to the element reads what the copy would: the body only reads it, and
    /// shares no part of it.
    fn may_point(&self) -> bool {
        self.only_read() && !self.shared_part
    }

    fn is_element(&self, value: &GoExpression) -> bool {
        matches!(value, GoExpression::Identifier(name) if name == self.element)
    }

    fn is_element_or_array(&self, value: &GoExpression) -> bool {
        matches!(root(value), GoExpression::Identifier(name) if name == self.element || name == self.array)
    }

    fn is_element_part(&self, value: &GoExpression) -> bool {
        self.is_element(root(value))
    }

    /// Whether the argument is the element's address, handed to a parameter that only reads
    /// through it.
    fn lends(&self, callee: &str, position: usize, argument: &GoExpression) -> bool {
        matches!(argument, GoExpression::Address(operand) if self.is_element(operand))
            && self.read_only.contains(&(callee.to_string(), position))
    }
}

impl Walk for Check<'_> {
    fn statement(&mut self, statement: &mut GoStatement) {
        match statement {
            GoStatement::Define { names, .. } => names.iter().for_each(|name| self.binds(name)),
            GoStatement::Variable { name, .. } | GoStatement::IfAssert { name, .. } => {
                self.binds(name)
            }
            GoStatement::Assign { targets, .. } => {
                self.refused |= targets.iter().any(|target| self.is_element_or_array(target));
            }
            GoStatement::Range { index, element, .. } => {
                index.iter().for_each(|index| self.binds(index));
                self.binds(element);
            }
            GoStatement::Counting { variable, .. } | GoStatement::CountingDown { variable, .. } => {
                self.binds(variable)
            }
            _ => {}
        }
        go_traversal::statement(self, statement);
    }

    fn expression(&mut self, value: &mut GoExpression) {
        match value {
            GoExpression::Field { value: base, name: field } if self.is_element(base) => {
                self.refused |= self.closure;
                self.fields.insert(field.clone());
                return;
            }
            GoExpression::Identifier(name) if name == self.element => {
                self.refused |= self.closure;
                self.whole = true;
            }
            GoExpression::Address(operand) => {
                if let GoExpression::Identifier(name) = &**operand
                    && (name == self.array || name == self.element)
                {
                    self.refused = true;
                }
                self.shared_part |= self.is_element_part(operand);
            }
            GoExpression::Slice { value: sliced, .. } => {
                self.shared_part |= self.is_element_part(sliced)
            }
            GoExpression::Function { parameters, body, .. } => {
                parameters.iter().for_each(|(name, _)| self.binds(name));
                let outside = std::mem::replace(&mut self.closure, true);
                self.block(body);
                self.closure = outside;
                return;
            }
            GoExpression::Call { function, arguments } => {
                // An exported name on the element may be a method of a
                // go-support type, whose receiver could be the element's address.
                if let GoExpression::Field { value: base, name } = &**function
                    && self.is_element(base)
                    && name.starts_with(|character: char| character.is_uppercase())
                {
                    self.refused = true;
                }
                if let GoExpression::Identifier(callee) = &**function
                    && !self.closure
                {
                    self.refused |= callee == self.element;
                    for (position, argument) in arguments.iter_mut().enumerate() {
                        if self.lends(callee, position, argument) {
                            self.lent = true;
                        } else {
                            self.expression(argument);
                        }
                    }
                    return;
                }
            }
            _ => {}
        }
        go_traversal::expression(self, value);
    }
}

fn read_from_array(body: &mut [GoStatement], element: &str, array: &str, index: &str) {
    let mut replace = |value: &mut GoExpression| {
        if matches!(value, GoExpression::Identifier(name) if name == element) {
            *value = element_of(array, index);
        }
    };
    for statement in body {
        each_expression_in_statement(statement, &mut replace);
    }
}

/// Defines `element` as a pointer to the array's element at the loop's index, and reads it whole
/// through the pointer. Its fields read the same through the pointer, and its address is the
/// pointer.
fn point_at_element(body: &mut Vec<GoStatement>, element: &str, array: &str, index: &str) {
    struct ThroughPointer<'a>(&'a str);
    impl Walk for ThroughPointer<'_> {
        fn expression(&mut self, value: &mut GoExpression) {
            let is_element = |value: &GoExpression| matches!(value, GoExpression::Identifier(name) if name == self.0);
            match value {
                GoExpression::Field { value: base, .. } if is_element(base) => {}
                GoExpression::Address(operand) if is_element(operand) => {
                    *value = (**operand).clone();
                }
                GoExpression::Identifier(_) if is_element(value) => {
                    let pointer = Box::new(value.clone());
                    *value = GoExpression::Unary {
                        operator: GoUnaryOperator::Dereference,
                        operand: pointer,
                    };
                }
                value => go_traversal::expression(self, value),
            }
        }
    }
    ThroughPointer(element).block(body);
    let pointer = GoExpression::Address(Box::new(element_of(array, index)));
    let definition =
        GoStatement::Define { names: vec![element.to_string()], values: vec![pointer] };
    body.insert(0, definition);
}

fn element_of(array: &str, index: &str) -> GoExpression {
    GoExpression::Index {
        value: Box::new(GoExpression::Identifier(array.to_string())),
        index: Box::new(GoExpression::Identifier(index.to_string())),
    }
}

/// The variable a field or element of which an expression reads.
fn root(mut value: &GoExpression) -> &GoExpression {
    while let GoExpression::Field { value: inner, .. } | GoExpression::Index { value: inner, .. } =
        value
    {
        value = inner;
    }
    value
}
