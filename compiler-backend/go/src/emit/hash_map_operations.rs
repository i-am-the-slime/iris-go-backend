//! The Go of the operations on a `Data.Map` that is a Go map ([`crate::maps`]): `m[k] = v`,
//! `delete(m, k)`, `v, found := m[k]`, `len(m)`, and the entries sorted by key that the tree is
//! built of.
//!
//! A write changes the map in place and answers it. The map is the only version anyone holds
//! ([`super::hash_maps`] decided so), so the program cannot tell.

use super::conditions::negated;
use super::packages::Spelling;
use super::{DataKind, Emitter, binary, builtin_call, call, field, identifier_expression};
use crate::error::{GoError, GoResult, UnsupportedState};
use crate::foreign::GoFunction;
use crate::maps::HashMapOperation;
use crate::monomorphic::Expression;
use crate::monotype::{Monotype, MonotypeId};
use crate::syntax::{
    GoBinaryOperator, GoBuiltin, GoDeclaration, GoExpression, GoPackage, GoStatement, GoType,
};

impl<Q> Emitter<'_, '_, '_, Q>
where
    Q: checking::ExternalQueries,
{
    pub(super) fn hash_map_operation(
        &mut self,
        operation: HashMapOperation,
        arguments: &[Expression],
        monotype: MonotypeId,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        if self.is_ordered_map_operation(operation, arguments, monotype) {
            return self.ordered_map_operation(operation, arguments, monotype, out);
        }
        Ok(match operation {
            HashMapOperation::New => {
                let hint = self.value(&arguments[0], out)?;
                self.made(monotype, hint)?
            }
            HashMapOperation::Singleton => {
                let key = self.value(&arguments[0], out)?;
                let value = self.value(&arguments[1], out)?;
                let made = self.made(monotype, GoExpression::Integer(1))?;
                let table = self.named(made, out);
                out.push(store(table.clone(), key, value));
                table
            }
            HashMapOperation::Insert => {
                let key = self.value(&arguments[0], out)?;
                let value = self.value(&arguments[1], out)?;
                let table = self.value(&arguments[2], out)?;
                let table = self.named(table, out);
                out.push(store(table.clone(), key, value));
                table
            }
            HashMapOperation::Add => {
                let key = self.value(&arguments[0], out)?;
                let key = self.hoist(key, "key", out);
                let value = self.value(&arguments[1], out)?;
                let table = self.value(&arguments[2], out)?;
                let table = self.named(table, out);
                let sum = binary(GoBinaryOperator::Add, entry(table.clone(), key.clone()), value);
                out.push(store(table.clone(), key, sum));
                table
            }
            HashMapOperation::Delete => {
                let key = self.value(&arguments[0], out)?;
                let table = self.value(&arguments[1], out)?;
                let table = self.named(table, out);
                let delete = builtin_call(GoBuiltin::Delete, vec![table.clone(), key]);
                out.push(GoStatement::Expression(delete));
                table
            }
            HashMapOperation::Difference => {
                let table = self.value(&arguments[0], out)?;
                let table = self.named(table, out);
                let other = self.value(&arguments[1], out)?;
                let key = self.temporary("key");
                let delete = builtin_call(
                    GoBuiltin::Delete,
                    vec![table.clone(), identifier_expression(&key)],
                );
                out.push(GoStatement::Range {
                    index: Some(key),
                    element: "_".into(),
                    iterable: other,
                    body: vec![GoStatement::Expression(delete)],
                });
                table
            }
            HashMapOperation::Lookup => self.looked_up(arguments, monotype, out)?,
            HashMapOperation::Member => {
                let key = self.value(&arguments[0], out)?;
                let table = self.value(&arguments[1], out)?;
                let found = self.temporary("found");
                out.push(GoStatement::Define {
                    names: vec!["_".into(), found.clone()],
                    values: vec![entry(table, key)],
                });
                identifier_expression(&found)
            }
            HashMapOperation::Size => super::length(self.value(&arguments[0], out)?),
            HashMapOperation::IsEmpty => {
                let size = super::length(self.value(&arguments[0], out)?);
                binary(GoBinaryOperator::Equal, size, GoExpression::Integer(0))
            }
            HashMapOperation::Get => {
                let key = self.value(&arguments[0], out)?;
                let table = self.value(&arguments[1], out)?;
                entry(table, key)
            }
            HashMapOperation::SortedEntries => {
                let table_type = arguments[0].monotype;
                let table = self.value(&arguments[0], out)?;
                self.sorted_entries(table, table_type, monotype, out)?
            }
            HashMapOperation::Copy => {
                let table = self.value(&arguments[0], out)?;
                let clone = self.qualified(GoPackage::Maps, "Clone");
                call(clone, vec![table])
            }
            HashMapOperation::BalancedHeight => {
                let count = self.value(&arguments[0], out)?;
                let length = self.qualified(GoPackage::MathBits, "Len");
                let unsigned = call(identifier_expression("uint"), vec![count]);
                call(length, vec![unsigned])
            }
            HashMapOperation::Filtered
            | HashMapOperation::Mapped
            | HashMapOperation::Retained
            | HashMapOperation::Overwritten => {
                self.copied_entries(operation, arguments, monotype, out)?
            }
            HashMapOperation::FoldedLeft { .. }
            | HashMapOperation::FoldedRight { .. }
            | HashMapOperation::FoldedAnyOrder
            | HashMapOperation::Searched { .. } => {
                self.walked_in_order(operation, arguments, monotype, out)?
            }
            HashMapOperation::UnitedInts | HashMapOperation::IntersectedInts => {
                unreachable!("invariant violated: a set of Ints' operation on a Go map")
            }
            HashMapOperation::Min
            | HashMapOperation::Max
            | HashMapOperation::AtMost
            | HashMapOperation::Below
            | HashMapOperation::AtLeast
            | HashMapOperation::Above => {
                unreachable!("invariant violated: an ordered read of a Go map")
            }
        })
    }

    /// A filter or a map of the values of a Go map or a map kept in order: a loop over its
    /// entries, in no order for a Go map and in ascending order of the keys for a map kept in
    /// order, that runs the callback on each. A copy stores what it keeps in a new map of the
    /// type; a write in place deletes what it drops from the map, or overwrites the value.
    pub(super) fn copied_entries(
        &mut self,
        operation: HashMapOperation,
        arguments: &[Expression],
        monotype: MonotypeId,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        let Some(found) = self.callback(&arguments[0], 2) else {
            unreachable!("invariant violated: a copy's callback is no function of an entry")
        };
        let callback = self.capture(found, out)?;
        let table = self.value(&arguments[1], out)?;
        let table = self.named(table, out);
        // A map of values may make a set of Ints of a Go map, or a Go map of one.
        let is_ordered = |emitter: &Self, monotype: MonotypeId| {
            matches!(emitter.monotypes.get(monotype), Monotype::OrderedMap(..))
                || emitter.is_int_set(monotype)
                || emitter.is_open_addressed(monotype)
        };
        let ordered = is_ordered(self, monotype);
        let read_in_order = is_ordered(self, arguments[1].monotype);
        let target = match operation {
            HashMapOperation::Filtered | HashMapOperation::Mapped => {
                let made = match ordered {
                    true => self.new_ordered_map(monotype)?,
                    false if read_in_order => {
                        let size =
                            super::ordered_map_operations::method(table.clone(), "Len", vec![]);
                        self.made(monotype, size)?
                    }
                    false => self.made(monotype, super::length(table.clone()))?,
                };
                let copied = self.temporary("copied");
                out.push(GoStatement::Define { names: vec![copied.clone()], values: vec![made] });
                identifier_expression(&copied)
            }
            _ => table.clone(),
        };
        let named = |emitter: &mut Self, position: usize, base: &str| match emitter
            .loop_variable(&callback, position, base)
        {
            name if name == "_" => emitter.temporary(base),
            name => name,
        };
        let key = named(self, 0, "key");
        // A filter that copies stores the value it keeps; the others what the callback reads.
        let value = match operation {
            HashMapOperation::Filtered => named(self, 1, "value"),
            _ => self.loop_variable(&callback, 1, "value"),
        };
        let (key_value, value_value) = (identifier_expression(&key), identifier_expression(&value));
        let mut body = vec![];
        let index = self.temporary("index");
        // A copy reads the map in place; a write in place, the entries it had before.
        let in_place_of_ordered = read_in_order
            && matches!(operation, HashMapOperation::Retained | HashMapOperation::Overwritten);
        let in_place_of_open_addressed =
            in_place_of_ordered && self.is_open_addressed(arguments[1].monotype);
        let in_place_of_ordered = in_place_of_ordered && !in_place_of_open_addressed;
        let iterable = match in_place_of_ordered {
            false if in_place_of_open_addressed => {
                super::ordered_map_operations::method(table, "EachFromLast", vec![])
            }
            true => {
                let keys = self.temporary("keys");
                let values = match value.as_str() {
                    "_" => "_".to_string(),
                    _ => self.temporary("values"),
                };
                out.push(GoStatement::Define {
                    names: vec![keys.clone(), values.clone()],
                    values: vec![super::ordered_map_operations::method(table, "Entries", vec![])],
                });
                if value != "_" {
                    body.push(GoStatement::Define {
                        names: vec![value.clone()],
                        values: vec![GoExpression::Index {
                            value: Box::new(identifier_expression(&values)),
                            index: Box::new(identifier_expression(&index)),
                        }],
                    });
                }
                identifier_expression(&keys)
            }
            // A copy is made in no order the program reads.
            false if self.is_open_addressed(arguments[1].monotype) => {
                super::ordered_map_operations::method(table, "Each", vec![])
            }
            false if read_in_order => super::ordered_map_operations::method(table, "All", vec![]),
            false => table,
        };
        let arguments = vec![key_value.clone(), value_value.clone()];
        let answer = self.callback_value(&callback, arguments, &mut body)?;
        let stored = |stored: GoExpression| match ordered {
            true => super::ordered_map_operations::written(
                &target,
                "Insert",
                vec![key_value.clone(), stored],
            ),
            false => store(target.clone(), key_value.clone(), stored),
        };
        let deleted = match ordered {
            true => {
                super::ordered_map_operations::written(&target, "Delete", vec![key_value.clone()])
            }
            false => GoStatement::Expression(builtin_call(
                GoBuiltin::Delete,
                vec![target.clone(), key_value.clone()],
            )),
        };
        match operation {
            HashMapOperation::Filtered => body.push(GoStatement::If {
                condition: answer,
                then: vec![stored(value_value.clone())],
                otherwise: vec![],
            }),
            HashMapOperation::Retained => body.push(GoStatement::If {
                condition: negated(&answer),
                then: vec![deleted],
                otherwise: vec![],
            }),
            _ => body.push(stored(answer)),
        }
        let (index, element) = match (in_place_of_ordered, value.as_str()) {
            (true, "_") => (None, key),
            (true, _) => (Some(index), key),
            (false, _) => (Some(key), value),
        };
        out.push(GoStatement::Range { index, element, iterable, body });
        Ok(target)
    }

    /// `make(map[K]V, hint)`, without the hint when it is none.
    fn made(&mut self, monotype: MonotypeId, hint: GoExpression) -> GoResult<GoExpression> {
        let type_ = GoExpression::Type(self.go_type(monotype)?);
        let arguments = match hint {
            GoExpression::Integer(0) => vec![type_],
            hint => vec![type_, hint],
        };
        Ok(builtin_call(GoBuiltin::Make, arguments))
    }

    fn named(&mut self, table: GoExpression, out: &mut Vec<GoStatement>) -> GoExpression {
        self.hoist(table, "table", out)
    }

    /// `value, found := m[k]` as the `Maybe` a lookup answers.
    fn looked_up(
        &mut self,
        arguments: &[Expression],
        monotype: MonotypeId,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        let (data, just) = self.constructor_named(monotype, "Just")?;
        let (_, nothing) = self.constructor_named(monotype, "Nothing")?;
        let key = self.value(&arguments[0], out)?;
        let table = self.value(&arguments[1], out)?;
        let value = self.temporary("value");
        let found = self.temporary("found");
        out.push(GoStatement::Define {
            names: vec![value.clone(), found.clone()],
            values: vec![entry(table, key)],
        });
        let present = self.construct(&data, just, vec![identifier_expression(&value)])?;
        let missing = self.construct(&data, nothing, vec![])?;
        let name = self.temporary("entry");
        let type_ = self.go_type(monotype)?;
        out.push(GoStatement::Variable { name: name.clone(), type_, value: None });
        let target = vec![identifier_expression(&name)];
        out.push(GoStatement::If {
            condition: identifier_expression(&found),
            then: vec![GoStatement::Assign { targets: target.clone(), values: vec![present] }],
            otherwise: vec![GoStatement::Assign { targets: target, values: vec![missing] }],
        });
        Ok(identifier_expression(&name))
    }

    /// The keys in the order of their `Ord`, Go's own for Ints and Chars, JavaScript's code-unit
    /// order for Strings, and the values in their order, as the record `entries` of the two.
    fn sorted_entries(
        &mut self,
        table: GoExpression,
        table_type: MonotypeId,
        entries: MonotypeId,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        let (keys, values) = self.sorted_arrays(table, table_type, out)?;
        let fields = vec![
            ("keys".into(), identifier_expression(&keys)),
            ("values".into(), identifier_expression(&values)),
        ];
        self.record_value(entries, fields)
    }

    /// The locals of the keys of a Go map in ascending order and of its values in theirs.
    pub(super) fn sorted_arrays(
        &mut self,
        table: GoExpression,
        table_type: MonotypeId,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<(String, String)> {
        let key = match self.monotypes.get(table_type) {
            Monotype::HashMap(key, _) => *key,
            _ => unreachable!("invariant violated: sorted entries of a value that is no Go map"),
        };
        let sorted = match self.monotypes.get(key) {
            Monotype::String => {
                self.import(GoPackage::Slices);
                let function = self.support_function("sortedStringEntries", STRING_ENTRIES_SOURCE);
                let compare = GoFunction { package: GoPackage::Prim, name: "CompareString" };
                let compare = self.go_function(compare);
                call(identifier_expression(&function), vec![table, compare])
            }
            Monotype::Data(_) | Monotype::Record(_) => self.sorted_product_entries(table, key)?,
            _ => {
                let entries = self.support_function("sortedIntegerEntries", INTEGER_ENTRIES_SOURCE);
                call(identifier_expression(&entries), vec![table])
            }
        };
        let keys = self.temporary("keys");
        let values = self.temporary("values");
        out.push(GoStatement::Define {
            names: vec![keys.clone(), values.clone()],
            values: vec![sorted],
        });
        Ok((keys, values))
    }

    fn sorted_product_entries(
        &mut self,
        table: GoExpression,
        key: MonotypeId,
    ) -> GoResult<GoExpression> {
        let leaves = self.key_leaves(key)?;
        let compare = identifier_expression(&self.map_key_comparison(key, &leaves)?);
        let integer = |monotype: &MonotypeId| {
            matches!(
                self.monotypes.get(*monotype),
                Monotype::Int | Monotype::Char | Monotype::Data(_)
            )
        };
        let leading = leaves.iter().take_while(|(_, monotype)| integer(monotype)).count();
        let function = match leading {
            0 => {
                self.import(GoPackage::Slices);
                let function = self.support_function("sortedEntries", ENTRIES_SOURCE);
                return Ok(call(identifier_expression(&function), vec![table, compare]));
            }
            leading if leading == leaves.len() => {
                self.support_function("sortedFieldEntries", FIELD_ENTRIES_SOURCE)
            }
            _ => {
                self.import(GoPackage::Slices);
                self.support_function("sortedLeadingFieldEntries", LEADING_FIELD_ENTRIES_SOURCE)
            }
        };
        let digits = self.key_digits(key, &leaves)?;
        let mut arguments = vec![table, compare];
        if leading < leaves.len() {
            arguments.push(digits.text);
        }
        arguments.extend(digits.fields);
        Ok(call(identifier_expression(&function), arguments))
    }

    /// The parts of a product key that sort it before its comparison does: a function of each
    /// leading Int or Char field, and of the String field after them, or `nil` without one.
    pub(super) fn key_digits(
        &mut self,
        key: MonotypeId,
        leaves: &[(Vec<String>, MonotypeId)],
    ) -> GoResult<KeyDigits> {
        let type_ = self.go_type(key)?;
        let read = |path: &[String]| {
            path.iter().fold(identifier_expression("key"), |value, name| field(value, name))
        };
        let function = |result: GoType, value: GoExpression| GoExpression::Function {
            parameters: vec![("key".into(), type_.clone())],
            result: Some(result),
            body: vec![GoStatement::Return(Some(value))],
        };
        let integer = |monotype: &MonotypeId| {
            matches!(
                self.monotypes.get(*monotype),
                Monotype::Int | Monotype::Char | Monotype::Data(_)
            )
        };
        let leading = leaves.iter().take_while(|(_, monotype)| integer(monotype)).count();
        let text = match leaves.get(leading) {
            Some((path, monotype)) if matches!(self.monotypes.get(*monotype), Monotype::String) => {
                function(GoType::String, read(path))
            }
            _ => identifier_expression("nil"),
        };
        let fields = leaves[..leading].iter().map(|(path, _)| {
            let widened = call(identifier_expression("int64"), vec![read(path)]);
            function(GoType::Named("int64".into()), widened)
        });
        Ok(KeyDigits { text, fields: fields.collect() })
    }

    /// `hashKeys(key)`: the hash of a product key for an open-addressed map, its fields' hashes
    /// combined in the order the comparison reads them.
    pub(super) fn map_key_hash(
        &mut self,
        key: MonotypeId,
        leaves: &[(Vec<String>, MonotypeId)],
    ) -> GoResult<String> {
        if let Some(name) = self.key_hashes.get(&key) {
            return Ok(name.clone());
        }
        let name = self.global_name(Spelling::Base("hashKeys".into()));
        self.key_hashes.insert(key, name.clone());
        let mut hash: Option<GoExpression> = None;
        for (path, monotype) in leaves {
            let leaf =
                path.iter().fold(identifier_expression("key"), |value, name| field(value, name));
            let hashed = match self.monotypes.get(*monotype) {
                Monotype::String => call(self.qualified(GoPackage::OaMap, "String"), vec![leaf]),
                _ => {
                    let int = call(identifier_expression("int"), vec![leaf]);
                    call(self.qualified(GoPackage::OaMap, "Int"), vec![int])
                }
            };
            hash = Some(match hash {
                None => hashed,
                Some(before) => {
                    call(self.qualified(GoPackage::OaMap, "Combine"), vec![before, hashed])
                }
            });
        }
        let Some(hash) = hash else { return Err(unordered_key()) };
        let type_ = self.go_type(key)?;
        self.type_declarations.push(GoDeclaration::Function {
            name: name.clone(),
            parameters: vec![("key".into(), type_)],
            result: Some(GoType::Named("uint32".into())),
            body: vec![GoStatement::Return(Some(hash))],
        });
        Ok(name)
    }

    pub(super) fn map_key_comparison(
        &mut self,
        key: MonotypeId,
        leaves: &[(Vec<String>, MonotypeId)],
    ) -> GoResult<String> {
        if let Some(name) = self.key_comparisons.get(&key) {
            return Ok(name.clone());
        }
        let name = self.global_name(Spelling::Base("compareKeys".into()));
        self.key_comparisons.insert(key, name.clone());
        let read = |side: &str, path: &[String]| {
            path.iter().fold(identifier_expression(side), |value, name| field(value, name))
        };
        let mut body = vec![];
        let last = leaves.len() - 1;
        for (index, (path, monotype)) in leaves.iter().enumerate() {
            let compare = match self.monotypes.get(*monotype) {
                Monotype::String => {
                    self.go_function(GoFunction { package: GoPackage::Prim, name: "CompareString" })
                }
                _ => self.qualified(GoPackage::Cmp, "Compare"),
            };
            let compared = call(compare, vec![read("left", path), read("right", path)]);
            if index == last {
                body.push(GoStatement::Return(Some(compared)));
                break;
            }
            let order = if index == 0 { "order".to_string() } else { format!("order{index}") };
            body.push(GoStatement::Define { names: vec![order.clone()], values: vec![compared] });
            body.push(GoStatement::If {
                condition: binary(
                    GoBinaryOperator::NotEqual,
                    identifier_expression(&order),
                    GoExpression::Integer(0),
                ),
                then: vec![GoStatement::Return(Some(identifier_expression(&order)))],
                otherwise: vec![],
            });
        }
        let type_ = self.go_type(key)?;
        self.type_declarations.push(GoDeclaration::Function {
            name: name.clone(),
            parameters: vec![("left".into(), type_.clone()), ("right".into(), type_)],
            result: Some(GoType::Int),
            body,
        });
        Ok(name)
    }

    pub(super) fn key_leaves(
        &mut self,
        key: MonotypeId,
    ) -> GoResult<Vec<(Vec<String>, MonotypeId)>> {
        let mut leaves = vec![];
        self.collect_key_leaves(key, &mut vec![], &mut leaves)?;
        Ok(leaves)
    }

    fn collect_key_leaves(
        &mut self,
        key: MonotypeId,
        path: &mut Vec<String>,
        leaves: &mut Vec<(Vec<String>, MonotypeId)>,
    ) -> GoResult<()> {
        let fields: Vec<(String, MonotypeId)> = match self.monotypes.get(key).clone() {
            Monotype::Int | Monotype::Char | Monotype::String if !path.is_empty() => {
                leaves.push((path.clone(), key));
                return Ok(());
            }
            Monotype::Record(fields) if self.single_instantiation(key).is_none() => {
                let mut fields = fields.to_vec();
                fields.sort_by(|left, right| left.label.cmp(&right.label));
                let named_fields = fields.iter().map(|record_field| {
                    (self.record_field_name(key, &record_field.label), record_field.monotype)
                });
                named_fields.collect()
            }
            Monotype::Data(data) => {
                let layout = self.data_layout(&data)?;
                if layout.kind == DataKind::Enumeration {
                    leaves.push((path.clone(), key));
                    return Ok(());
                }
                match &layout.constructors[..] {
                    [constructor]
                        if layout.kind == DataKind::Product
                            && !layout.boxed
                            && !layout.erases_arguments
                            && layout.edges.is_none()
                            && layout.maybe.is_none() =>
                    {
                        constructor.fields.clone()
                    }
                    _ => vec![],
                }
            }
            _ => vec![],
        };
        if fields.is_empty() {
            return Err(unordered_key());
        }
        for (name, monotype) in fields {
            path.push(name);
            self.collect_key_leaves(monotype, path, leaves)?;
            path.pop();
        }
        Ok(())
    }
}

/// The functions of a product key that sort it by its leading fields ([`Emitter::key_digits`]).
pub(super) struct KeyDigits {
    pub(super) text: GoExpression,
    pub(super) fields: Vec<GoExpression>,
}

fn unordered_key() -> GoError {
    GoError::Unsupported {
        definition: "Data.Map".into(),
        state: UnsupportedState::Construct { construct: "a Go map key without ordered fields" },
    }
}

const FIELD_ENTRIES_SOURCE: &str = "func {name}[K comparable, V any](table map[K]V, compare func(K, K) int, fields ...func(K) int64) ([]K, []V) {
\tcount := len(table)
\tkeys := make([]K, 0, count)
\tvalues := make([]V, 0, count)
\tfor key, value := range table {
\t\tkeys = append(keys, key)
\t\tvalues = append(values, value)
\t}
\tif count <= 32 {
\t\tfor index := 1; index < count; index++ {
\t\t\tkey, value := keys[index], values[index]
\t\t\tat := index
\t\t\tfor ; at > 0 && compare(keys[at-1], key) > 0; at-- {
\t\t\t\tkeys[at], values[at] = keys[at-1], values[at-1]
\t\t\t}
\t\t\tkeys[at], values[at] = key, value
\t\t}
\t\treturn keys, values
\t}
\torder := make([]int32, count)
\tfor index := range order {
\t\torder[index] = int32(index)
\t}
\tspare := make([]int32, count)
\tdigits := make([]uint64, count)
\tfor field := len(fields) - 1; field >= 0; field-- {
\t\tproject := fields[field]
\t\tlowest := project(keys[0])
\t\thighest := lowest
\t\tfor index, key := range keys {
\t\t\tdigit := project(key)
\t\t\tdigits[index] = uint64(digit)
\t\t\tlowest = min(lowest, digit)
\t\t\thighest = max(highest, digit)
\t\t}
\t\tbase := uint64(lowest)
\t\tspan := uint64(highest) - base
\t\tfor shift := 0; shift < 64 && span>>shift != 0; shift += 8 {
\t\t\tvar starts [256]int
\t\t\tfor _, at := range order {
\t\t\t\tstarts[byte((digits[at]-base)>>shift)]++
\t\t\t}
\t\t\ttotal := 0
\t\t\tfor bucket := range starts {
\t\t\t\tstarts[bucket], total = total, total+starts[bucket]
\t\t\t}
\t\t\tfor _, at := range order {
\t\t\t\tbucket := byte((digits[at] - base) >> shift)
\t\t\t\tspare[starts[bucket]] = at
\t\t\t\tstarts[bucket]++
\t\t\t}
\t\t\torder, spare = spare, order
\t\t}
\t}
\tsortedKeys := make([]K, count)
\tsortedValues := make([]V, count)
\tfor index, at := range order {
\t\tsortedKeys[index], sortedValues[index] = keys[at], values[at]
\t}
\treturn sortedKeys, sortedValues
}
";

const ENTRIES_SOURCE: &str =
    "func {name}[K comparable, V any](table map[K]V, compare func(K, K) int) ([]K, []V) {
\ttype entry struct {
\t\tkey   K
\t\tvalue V
\t}
\tentries := make([]entry, 0, len(table))
\tfor key, value := range table {
\t\tentries = append(entries, entry{key, value})
\t}
\tslices.SortFunc(entries, func(left entry, right entry) int { return compare(left.key, right.key) })
\tkeys := make([]K, len(entries))
\tvalues := make([]V, len(entries))
\tfor index, entry := range entries {
\t\tkeys[index], values[index] = entry.key, entry.value
\t}
\treturn keys, values
}
";

// The keys of a product whose leading fields are integers, sorted by those fields first as
// `sortedFieldEntries` sorts all of them, and then each run of keys equal in them by the first 8
// bytes of the String field after them, when there is one and those bytes order the keys as their
// code units do, and by `compare` where those are equal too.
const LEADING_FIELD_ENTRIES_SOURCE: &str = "func {name}[K comparable, V any](table map[K]V, compare func(K, K) int, text func(K) string, fields ...func(K) int64) ([]K, []V) {
\tcount := len(table)
\tkeys := make([]K, 0, count)
\tvalues := make([]V, 0, count)
\tfor key, value := range table {
\t\tkeys = append(keys, key)
\t\tvalues = append(values, value)
\t}
\t// The first bytes of each key's String, big-endian, when they order the keys.
\tvar prefixes []uint64
\tif text != nil {
\t\tprefixes = make([]uint64, count)
\t\tfor index, key := range keys {
\t\t\twords := text(key)
\t\t\tvar prefix uint64
\t\t\tfor at := 0; at < 8 && at < len(words); at++ {
\t\t\t\tif words[at] >= 0xEE {
\t\t\t\t\tprefixes = nil
\t\t\t\t\tbreak
\t\t\t\t}
\t\t\t\tprefix |= uint64(words[at]) << (56 - 8*at)
\t\t\t}
\t\t\tif prefixes == nil {
\t\t\t\tbreak
\t\t\t}
\t\t\tprefixes[index] = prefix
\t\t}
\t}
\t// Within a run of keys equal in their Ints, the first bytes of their Strings come first.
\twithinRuns := false
\tbefore := func(left int, right int) int {
\t\tif withinRuns && prefixes != nil && prefixes[left] != prefixes[right] {
\t\t\tif prefixes[left] < prefixes[right] {
\t\t\t\treturn -1
\t\t\t}
\t\t\treturn 1
\t\t}
\t\treturn compare(keys[left], keys[right])
\t}
\torder := make([]int32, count)
\tfor index := range order {
\t\torder[index] = int32(index)
\t}
\tinsertion := func(run []int32) {
\t\tfor index := 1; index < len(run); index++ {
\t\t\tat, moved := index, run[index]
\t\t\tfor ; at > 0 && before(int(run[at-1]), int(moved)) > 0; at-- {
\t\t\t\trun[at] = run[at-1]
\t\t\t}
\t\t\trun[at] = moved
\t\t}
\t}
\tspare := make([]int32, count)
\tdigits := make([]uint64, count)
\tfor field := len(fields) - 1; field >= 0 && count > 32; field-- {
\t\tproject := fields[field]
\t\tlowest := project(keys[0])
\t\thighest := lowest
\t\tfor index, key := range keys {
\t\t\tdigit := project(key)
\t\t\tdigits[index] = uint64(digit)
\t\t\tlowest = min(lowest, digit)
\t\t\thighest = max(highest, digit)
\t\t}
\t\tbase := uint64(lowest)
\t\tspan := uint64(highest) - base
\t\tfor shift := 0; shift < 64 && span>>shift != 0; shift += 8 {
\t\t\tvar starts [256]int
\t\t\tfor _, at := range order {
\t\t\t\tstarts[byte((digits[at]-base)>>shift)]++
\t\t\t}
\t\t\ttotal := 0
\t\t\tfor bucket := range starts {
\t\t\t\tstarts[bucket], total = total, total+starts[bucket]
\t\t\t}
\t\t\tfor _, at := range order {
\t\t\t\tbucket := byte((digits[at] - base) >> shift)
\t\t\t\tspare[starts[bucket]] = at
\t\t\t\tstarts[bucket]++
\t\t\t}
\t\t\torder, spare = spare, order
\t\t}
\t}
\tsameFields := func(left int32, right int32) bool {
\t\tfor _, project := range fields {
\t\t\tif project(keys[left]) != project(keys[right]) {
\t\t\t\treturn false
\t\t\t}
\t\t}
\t\treturn true
\t}
\tif count <= 32 {
\t\tinsertion(order)
\t}
\twithinRuns = true
\tfor low := 0; low < count && count > 32; {
\t\thigh := low + 1
\t\tfor high < count && sameFields(order[low], order[high]) {
\t\t\thigh++
\t\t}
\t\tif high-low <= 16 {
\t\t\tinsertion(order[low:high])
\t\t} else {
\t\t\tslices.SortFunc(order[low:high], func(left int32, right int32) int { return before(int(left), int(right)) })
\t\t}
\t\tlow = high
\t}
\tsortedKeys := make([]K, count)
\tsortedValues := make([]V, count)
\tfor index, at := range order {
\t\tsortedKeys[index], sortedValues[index] = keys[at], values[at]
\t}
\treturn sortedKeys, sortedValues
}
";

const INTEGER_ENTRIES_SOURCE: &str =
    "func {name}[K ~int | ~int32, V any](table map[K]V) ([]K, []V) {
\tcount := len(table)
\tkeys := make([]K, 0, count)
\tvalues := make([]V, 0, count)
\tfor key, value := range table {
\t\tkeys = append(keys, key)
\t\tvalues = append(values, value)
\t}
\tif count <= 32 {
\t\tfor index := 1; index < count; index++ {
\t\t\tkey, value := keys[index], values[index]
\t\t\tat := index
\t\t\tfor ; at > 0 && keys[at-1] > key; at-- {
\t\t\t\tkeys[at], values[at] = keys[at-1], values[at-1]
\t\t\t}
\t\t\tkeys[at], values[at] = key, value
\t\t}
\t\treturn keys, values
\t}
\tlowest, highest := keys[0], keys[0]
\tfor _, key := range keys {
\t\tlowest = min(lowest, key)
\t\thighest = max(highest, key)
\t}
\tbase := uint64(int64(lowest))
\tspan := uint64(int64(highest)) - base
\tspareKeys := make([]K, count)
\tspareValues := make([]V, count)
\tfor shift := 0; shift < 64 && span>>shift != 0; shift += 8 {
\t\tvar starts [256]int
\t\tfor _, key := range keys {
\t\t\tstarts[byte((uint64(int64(key))-base)>>shift)]++
\t\t}
\t\ttotal := 0
\t\tfor digit := range starts {
\t\t\tstarts[digit], total = total, total+starts[digit]
\t\t}
\t\tfor index, key := range keys {
\t\t\tdigit := byte((uint64(int64(key)) - base) >> shift)
\t\t\tat := starts[digit]
\t\t\tspareKeys[at], spareValues[at] = key, values[index]
\t\t\tstarts[digit] = at + 1
\t\t}
\t\tkeys, spareKeys = spareKeys, keys
\t\tvalues, spareValues = spareValues, values
\t}
\treturn keys, values
}
";

const STRING_ENTRIES_SOURCE: &str = "func {name}[V any](table map[string]V, compare func(string, string) int) ([]string, []V) {
\tcount := len(table)
\tkeys := make([]string, 0, count)
\tvalues := make([]V, 0, count)
\tfor key, value := range table {
\t\tkeys = append(keys, key)
\t\tvalues = append(values, value)
\t}
\tfor _, key := range keys {
\t\tfor at := 0; at < len(key); at++ {
\t\t\tif key[at] >= 0xEE {
\t\t\t\tslices.SortFunc(keys, compare)
\t\t\t\tfor index, key := range keys {
\t\t\t\t\tvalues[index] = table[key]
\t\t\t\t}
\t\t\t\treturn keys, values
\t\t\t}
\t\t}
\t}
\tinsertion := func(keys []string, values []V) {
\t\tfor index := 1; index < len(keys); index++ {
\t\t\tkey, value := keys[index], values[index]
\t\t\tat := index
\t\t\tfor ; at > 0 && keys[at-1] > key; at-- {
\t\t\t\tkeys[at], values[at] = keys[at-1], values[at-1]
\t\t\t}
\t\t\tkeys[at], values[at] = key, value
\t\t}
\t}
\tif count <= 32 {
\t\tinsertion(keys, values)
\t\treturn keys, values
\t}
\tprefixes := make([]uint64, count)
\tvar counts [8][256]int
\tfor index, key := range keys {
\t\tvar prefix uint64
\t\tfor at := 0; at < 8 && at < len(key); at++ {
\t\t\tprefix |= uint64(key[at]) << (56 - 8*at)
\t\t}
\t\tprefixes[index] = prefix
\t\tfor digit := range 8 {
\t\t\tcounts[digit][byte(prefix>>(8*digit))]++
\t\t}
\t}
\tsparePrefixes := make([]uint64, count)
\tspareKeys := make([]string, count)
\tspareValues := make([]V, count)
\tfor digit := range 8 {
\t\tstarts := &counts[digit]
\t\tshift := 8 * digit
\t\tif starts[byte(prefixes[0]>>shift)] == count {
\t\t\tcontinue
\t\t}
\t\ttotal := 0
\t\tfor bucket := range starts {
\t\t\tstarts[bucket], total = total, total+starts[bucket]
\t\t}
\t\tfor index, prefix := range prefixes {
\t\t\tbucket := byte(prefix >> shift)
\t\t\tat := starts[bucket]
\t\t\tsparePrefixes[at], spareKeys[at], spareValues[at] = prefix, keys[index], values[index]
\t\t\tstarts[bucket] = at + 1
\t\t}
\t\tprefixes, sparePrefixes = sparePrefixes, prefixes
\t\tkeys, spareKeys = spareKeys, keys
\t\tvalues, spareValues = spareValues, values
\t}
\tfor low := 0; low < count; {
\t\thigh := low + 1
\t\tfor high < count && prefixes[high] == prefixes[low] {
\t\t\thigh++
\t\t}
\t\tif high-low <= 16 {
\t\t\tinsertion(keys[low:high], values[low:high])
\t\t} else {
\t\t\torder := make([]int, high-low)
\t\t\tfor index := range order {
\t\t\t\torder[index] = low + index
\t\t\t}
\t\t\tslices.SortFunc(order, func(left int, right int) int { return compare(keys[left], keys[right]) })
\t\t\tfor index, from := range order {
\t\t\t\tspareKeys[index], spareValues[index] = keys[from], values[from]
\t\t\t}
\t\t\tcopy(keys[low:high], spareKeys[:high-low])
\t\t\tcopy(values[low:high], spareValues[:high-low])
\t\t}
\t\tlow = high
\t}
\treturn keys, values
}
";

fn entry(table: GoExpression, key: GoExpression) -> GoExpression {
    GoExpression::Index { value: Box::new(table), index: Box::new(key) }
}

fn store(table: GoExpression, key: GoExpression, value: GoExpression) -> GoStatement {
    GoStatement::Assign { targets: vec![entry(table, key)], values: vec![value] }
}
