use super::iteration::Found;
use super::kept_code_units::kept_code_units;
use super::maybe::{MaybeLayout, constructor_field};
use super::operators::float_constant;
use super::packages::Spelling;
use super::replacements::character_replacements;
use super::sorting::Placement;
use super::{
    Emitter, Mode, Sink, binary, builtin_call, call, coerce, field, fusion, identifier_expression,
    mutable, unit_value,
};
use crate::error::{GoError, GoResult};
use crate::foreign::{Comparison, Foreign, GoFunction, Operator};
use crate::maps::ObjectOperation;
use crate::monomorphic::{Expression, ExpressionKind, Literal, Local};
use crate::monotype::{Monotype, MonotypeId};
use crate::syntax::{
    GoBinaryOperator, GoBuiltin, GoCase, GoDeclaration, GoExpression, GoPackage, GoStatement,
    GoType, GoUnaryOperator,
};

impl<'q, Q> Emitter<'_, '_, 'q, Q>
where
    Q: checking::ExternalQueries,
{
    pub(super) fn record_field_projection(
        &mut self,
        record: MonotypeId,
        label: &str,
    ) -> GoResult<GoExpression> {
        let Monotype::Record(fields) = self.monotypes.get(record).clone() else {
            unreachable!("invariant violated: a field projection has a record type")
        };
        let field_monotype = fields
            .iter()
            .find(|record_field| record_field.label == label)
            .expect("invariant violated: a projected field exists")
            .monotype;
        let body = self.read_field(identifier_expression("value"), record, label);
        Ok(GoExpression::Function {
            parameters: vec![("value".into(), self.go_type(record)?)],
            result: self.go_result(field_monotype)?,
            body: vec![GoStatement::Return(Some(body))],
        })
    }

    fn unfoldr(
        &mut self,
        foreign: Foreign,
        arguments: &[Expression],
        out: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        let producer = &arguments[4];
        let produced = self.monotypes.result_after(producer.monotype, 1);
        let (maybe, tuple) = match foreign {
            Foreign::Unfoldr => (produced, self.constructor_field_monotype(produced, "Just", 0)?),
            _ => (self.constructor_field_monotype(produced, "Tuple", 1)?, produced),
        };
        let is_nothing = self.projection(maybe, "Nothing", None)?;
        let from_just = self.projection(maybe, "Just", Some(0))?;
        let first = self.projection(tuple, "Tuple", Some(0))?;
        let second = self.projection(tuple, "Tuple", Some(1))?;
        let producer = self.value(producer, out)?;
        let seed = self.value(&arguments[5], out)?;
        let seed = self.typed_argument(seed, &arguments[5])?;
        let name = match foreign {
            Foreign::Unfoldr => "Unfoldr",
            _ => "Unfoldr1",
        };
        let function = self.go_function(GoFunction { package: GoPackage::Array, name });
        Ok(call(function, vec![is_nothing, from_just, first, second, producer, seed]))
    }

    pub(super) fn projection(
        &mut self,
        monotype: MonotypeId,
        constructor: &str,
        position: Option<usize>,
    ) -> GoResult<GoExpression> {
        let (data, index) = self.constructor_named(monotype, constructor)?;
        let layout = self.data_layout(&data)?;
        let parameter = identifier_expression("value");
        let (result, body) = match position {
            Some(position) => {
                let (_, field_monotype) = layout.constructors[index].fields[position];
                let read = constructor_field(&layout, index, position, parameter);
                (self.go_type(field_monotype)?, read)
            }
            None => {
                let test = self.constructor_test(&layout, index, parameter);
                (GoType::Bool, test.unwrap_or(GoExpression::Boolean(true)))
            }
        };
        Ok(GoExpression::Function {
            parameters: vec![("value".into(), self.go_type(monotype)?)],
            result: Some(result),
            body: vec![GoStatement::Return(Some(body))],
        })
    }

    /// `xs !! i` as a bounds check rather than a call through Just and Nothing closures.
    fn maybe_index(
        &mut self,
        arguments: &[Expression],
        monotype: MonotypeId,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        let (data, just) = self.constructor_named(monotype, "Just")?;
        let (_, nothing) = self.constructor_named(monotype, "Nothing")?;
        // Go rejects a constant negative index even in a branch that cannot run.
        if let ExpressionKind::Literal(Literal::Int(index)) = arguments[3].kind
            && index < 0
        {
            return self.construct(&data, nothing, vec![]);
        }
        let elements = self.value(&arguments[2], out)?;
        let elements = self.hoist(elements, "elements", out);
        let index = self.value(&arguments[3], out)?;
        if let GoExpression::Integer(constant) = index
            && constant < 0
        {
            return self.construct(&data, nothing, vec![]);
        }
        let index = self.hoist(index, "index", out);
        let element = GoExpression::Index {
            value: Box::new(elements.clone()),
            index: Box::new(index.clone()),
        };
        let found = self.construct(&data, just, vec![element])?;
        let missing = self.construct(&data, nothing, vec![])?;
        let name = self.temporary("element");
        let type_ = self.go_type(monotype)?;
        out.push(GoStatement::Variable { name: name.clone(), type_, value: None });
        let condition = mutable::in_bounds(&index, elements);
        let target = vec![identifier_expression(&name)];
        out.push(GoStatement::If {
            condition,
            then: vec![GoStatement::Assign { targets: target.clone(), values: vec![found] }],
            otherwise: vec![GoStatement::Assign { targets: target, values: vec![missing] }],
        });
        Ok(identifier_expression(&name))
    }

    /// `updateAt i x xs` as a bounds check around a copy of `xs` with `x` at `i`.
    fn update_at(
        &mut self,
        arguments: &[Expression],
        monotype: MonotypeId,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        let (data, just) = self.constructor_named(monotype, "Just")?;
        let (_, nothing) = self.constructor_named(monotype, "Nothing")?;
        let index = self.value(&arguments[2], out)?;
        if let GoExpression::Integer(constant) = index
            && constant < 0
        {
            return self.construct(&data, nothing, vec![]);
        }
        let index = self.hoist(index, "index", out);
        let value = self.value(&arguments[3], out)?;
        let value = self.hoist(value, "value", out);
        let elements = self.value(&arguments[4], out)?;
        let elements = self.hoist(elements, "elements", out);
        let name = self.temporary("updateAt");
        let type_ = self.go_type(monotype)?;
        out.push(GoStatement::Variable { name: name.clone(), type_, value: None });
        let mut within = vec![];
        let updated = self.updated_array(elements.clone(), index.clone(), value, &mut within);
        let found = self.construct(&data, just, vec![updated])?;
        let missing = self.construct(&data, nothing, vec![])?;
        let target = vec![identifier_expression(&name)];
        within.push(GoStatement::Assign { targets: target.clone(), values: vec![found] });
        out.push(GoStatement::If {
            condition: mutable::in_bounds(&index, elements),
            then: within,
            otherwise: vec![GoStatement::Assign { targets: target, values: vec![missing] }],
        });
        Ok(identifier_expression(&name))
    }

    /// A copy of `elements` with `value` at `index`, which is within it.
    fn updated_array(
        &mut self,
        elements: GoExpression,
        index: GoExpression,
        value: GoExpression,
        out: &mut Vec<GoStatement>,
    ) -> GoExpression {
        let clone = self.qualified(GoPackage::Slices, "Clone");
        let name = self.temporary("updated");
        let updated = identifier_expression(&name);
        out.push(GoStatement::Define {
            names: vec![name],
            values: vec![call(clone, vec![elements])],
        });
        let index = Box::new(index);
        let element = GoExpression::Index { value: Box::new(updated.clone()), index };
        out.push(GoStatement::Assign { targets: vec![element], values: vec![value] });
        updated
    }

    fn overwritten_cell(
        &mut self,
        arguments: &[Expression],
        out: &mut Vec<GoStatement>,
    ) -> GoResult<Option<GoExpression>> {
        let [index, value, elements] = arguments else { return Ok(None) };
        let ExpressionKind::Construct { data, constructor, arguments: payload } = &value.kind
        else {
            return Ok(None);
        };
        let [payload] = payload.as_slice() else { return Ok(None) };
        let layout = self.data_layout(data)?;
        let Some(maybe @ MaybeLayout::Boxed { .. }) = layout.maybe.clone() else {
            return Ok(None);
        };
        let index = self.value(index, out)?;
        let index = self.hoist(index, "index", out);
        let payload = self.value(payload, out)?;
        let payload = self.hoist(payload, "value", out);
        let elements = self.value(elements, out)?;
        let name = self.temporary("updated");
        let target = identifier_expression(&name);
        out.push(GoStatement::Define { names: vec![name], values: vec![elements] });
        let slot = GoExpression::Index { value: Box::new(target.clone()), index: Box::new(index) };
        let cell = self.temporary("cell");
        let cell_expression = identifier_expression(&cell);
        out.push(GoStatement::Define { names: vec![cell], values: vec![slot.clone()] });
        let just = self.construct_maybe(&layout, &maybe, *constructor, vec![payload.clone()])?;
        let pointee = GoExpression::Unary {
            operator: GoUnaryOperator::Dereference,
            operand: Box::new(cell_expression.clone()),
        };
        out.push(GoStatement::If {
            condition: binary(GoBinaryOperator::NotEqual, cell_expression, GoExpression::nil()),
            then: vec![GoStatement::Assign { targets: vec![pointee], values: vec![payload] }],
            otherwise: vec![GoStatement::Assign { targets: vec![slot], values: vec![just] }],
        });
        Ok(Some(target))
    }

    fn updated_in_place(
        &mut self,
        elements: GoExpression,
        index: GoExpression,
        value: GoExpression,
        updated: Updated,
        out: &mut Vec<GoStatement>,
    ) -> GoExpression {
        let index = self.hoist(index, "index", out);
        let value = self.hoist(value, "value", out);
        let name = self.temporary("updated");
        let target = identifier_expression(&name);
        out.push(GoStatement::Define { names: vec![name], values: vec![elements] });
        if let Updated::CopiedOnce(copied) = updated {
            out.push(self.copy_once(&target, &copied));
            self.copied_flags.insert(copied);
        }
        let index = Box::new(index);
        let element = GoExpression::Index { value: Box::new(target.clone()), index };
        out.push(GoStatement::Assign { targets: vec![element], values: vec![value] });
        target
    }

    /// The array with a value inserted at a position the write accepts, or without the element
    /// there: in place on an owned array, once it is copied if it may be shared on entry, and
    /// into a new array of the length it ends with otherwise.
    fn positioned_write(
        &mut self,
        foreign: &Foreign,
        arguments: &[Expression],
        out: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        let inserted = match foreign {
            Foreign::ArrayInserted => Some(&arguments[1]),
            _ => None,
        };
        let array = &arguments[arguments.len() - 1];
        let index = self.value(&arguments[0], out)?;
        let index = self.hoist(index, "index", out);
        let value = match inserted {
            Some(value) => {
                let go_value = self.value(value, out)?;
                Some(self.typed_constant(go_value, value.monotype)?)
            }
            None => None,
        };
        let elements = self.value(array, out)?;
        let owned = match self.ownership.writes_in_place(array) {
            true => Some(Updated::Exclusive),
            false => self.owned_updates.get(&std::ptr::from_ref(array)).cloned(),
        };
        let Some(owned) = owned else {
            let elements = self.hoist(elements, "elements", out);
            let before = slice_of(&elements, None, Some(index.clone()));
            let after = match value {
                Some(value) => {
                    let type_ = self.go_type(array.monotype)?;
                    let single = GoExpression::Composite { type_, fields: vec![(None, value)] };
                    vec![single, slice_of(&elements, Some(index), None)]
                }
                None => {
                    let next = binary(GoBinaryOperator::Add, index, GoExpression::Integer(1));
                    vec![slice_of(&elements, Some(next), None)]
                }
            };
            let pieces = std::iter::once(before).chain(after).collect();
            return Ok(self.slices("Concat", pieces));
        };
        let name = self.temporary("written");
        let target = identifier_expression(&name);
        out.push(GoStatement::Define { names: vec![name], values: vec![elements] });
        if let Updated::CopiedOnce(copied) = owned {
            // A clipped array has no room to insert into, so the insertion makes the copy.
            let fresh = match value {
                Some(_) => self.slices("Clip", vec![target.clone()]),
                None => self.slices("Clone", vec![target.clone()]),
            };
            let flag = identifier_expression(&copied);
            self.copied_flags.insert(copied);
            out.push(GoStatement::If {
                condition: GoExpression::Unary {
                    operator: GoUnaryOperator::Not,
                    operand: Box::new(flag.clone()),
                },
                then: vec![
                    GoStatement::Assign { targets: vec![target.clone()], values: vec![fresh] },
                    GoStatement::Assign {
                        targets: vec![flag],
                        values: vec![GoExpression::Boolean(true)],
                    },
                ],
                otherwise: vec![],
            });
        }
        let written = match value {
            Some(value) => self.slices("Insert", vec![target.clone(), index, value]),
            None => {
                let next = binary(GoBinaryOperator::Add, index.clone(), GoExpression::Integer(1));
                self.slices("Delete", vec![target.clone(), index, next])
            }
        };
        out.push(GoStatement::Assign { targets: vec![target.clone()], values: vec![written] });
        Ok(target)
    }

    /// `slice 0 (length xs - dropped) xs` as Go slices it, with no call: `xs` up to `dropped`
    /// before its end, or none of it when it is shorter, capped where it ends like the slice.
    fn prefix(
        &mut self,
        array: &Expression,
        dropped: i64,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        let elements = self.value(array, out)?;
        let elements = self.hoist(elements, "elements", out);
        let length = builtin_call(GoBuiltin::Len, vec![elements.clone()]);
        let shortened = binary(GoBinaryOperator::Subtract, length, GoExpression::Integer(dropped));
        let end = builtin_call(GoBuiltin::Max, vec![shortened, GoExpression::Integer(0)]);
        Ok(self.slices("Clip", vec![slice_of(&elements, None, Some(end))]))
    }

    fn copy_once(&mut self, target: &GoExpression, copied: &str) -> GoStatement {
        let clone = self.qualified(GoPackage::Slices, "Clone");
        let flag = identifier_expression(copied);
        GoStatement::If {
            condition: GoExpression::Unary {
                operator: GoUnaryOperator::Not,
                operand: Box::new(flag.clone()),
            },
            then: vec![
                GoStatement::Assign {
                    targets: vec![target.clone()],
                    values: vec![call(clone, vec![target.clone()])],
                },
                GoStatement::Assign {
                    targets: vec![flag],
                    values: vec![GoExpression::Boolean(true)],
                },
            ],
            otherwise: vec![],
        }
    }

    pub(super) fn own_updates(
        &mut self,
        body: &Expression,
        owned: &[Vec<*const Expression>],
    ) -> Vec<String> {
        let written = updated_arrays(body);
        let mut flags = vec![];
        for nodes in owned {
            let updates: Vec<_> = nodes.iter().filter(|node| written.contains(*node)).collect();
            if updates.is_empty() {
                continue;
            }
            let flag = self.temporary("copied");
            for node in updates {
                self.owned_updates.insert(*node, Updated::CopiedOnce(flag.clone()));
            }
            flags.push(flag);
        }
        flags
    }

    pub(super) fn release_updates(
        &mut self,
        owned: &[Vec<*const Expression>],
        flags: Vec<String>,
    ) -> Vec<GoStatement> {
        for node in owned.iter().flatten() {
            self.owned_updates.remove(node);
        }
        let flags = flags.into_iter().filter(|flag| self.copied_flags.remove(flag)).map(|flag| {
            GoStatement::Define { names: vec![flag], values: vec![GoExpression::Boolean(false)] }
        });
        flags.collect()
    }

    fn int_from_number(
        &mut self,
        number: &Expression,
        monotype: MonotypeId,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        let number = self.value(number, out)?;
        let (data, just) = self.constructor_named(monotype, "Just")?;
        let (_, nothing) = self.constructor_named(monotype, "Nothing")?;
        // Go rejects `int(c)` for a constant `c` that is not an int, so a literal is decided here,
        // at the 64-bit targets' width.
        if let Some(constant) = float_constant(&number) {
            let fits = constant.trunc() == constant
                && constant >= -(2f64.powi(63))
                && constant < 2f64.powi(63);
            if fits {
                return self.construct(&data, just, vec![GoExpression::Integer(constant as i64)]);
            }
            return self.construct(&data, nothing, vec![]);
        }
        let number = self.hoist(number, "number", out);
        let value = Box::new(number.clone());
        let integer = GoExpression::Conversion { type_: GoType::Int, value };
        let found = self.construct(&data, just, vec![integer])?;
        let missing = self.construct(&data, nothing, vec![])?;
        self.import(GoPackage::Math);
        let math = |name: &str| GoExpression::qualified(GoPackage::Math, name);
        let whole = binary(
            GoBinaryOperator::Equal,
            call(math("Trunc"), vec![number.clone()]),
            number.clone(),
        );
        let condition = binary(
            GoBinaryOperator::LogicalAnd,
            whole,
            binary(
                GoBinaryOperator::LogicalAnd,
                binary(GoBinaryOperator::GreaterThanOrEqual, number.clone(), math("MinInt")),
                // `-math.MinInt`, 2^63, is a float64 exactly, where math.MaxInt rounds up to it.
                binary(
                    GoBinaryOperator::LessThan,
                    number,
                    GoExpression::Unary {
                        operator: GoUnaryOperator::Negate,
                        operand: Box::new(math("MinInt")),
                    },
                ),
            ),
        );
        let name = self.temporary("integer");
        let type_ = self.go_type(monotype)?;
        out.push(GoStatement::Variable { name: name.clone(), type_, value: None });
        let target = vec![identifier_expression(&name)];
        out.push(GoStatement::If {
            condition,
            then: vec![GoStatement::Assign { targets: target.clone(), values: vec![found] }],
            otherwise: vec![GoStatement::Assign { targets: target, values: vec![missing] }],
        });
        Ok(identifier_expression(&name))
    }

    pub(super) fn foreign_value(
        &mut self,
        foreign: &'static Foreign,
        arguments: &[Expression],
        monotype: MonotypeId,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        if foreign.is_effectful() {
            let expression = Expression::new(
                ExpressionKind::Foreign { foreign, arguments: arguments.to_vec() },
                monotype,
            );
            return self.thunk(&expression, out);
        }
        if let Some((replacements, text)) = character_replacements(foreign, arguments) {
            return self.replaced_value(&replacements, text, out);
        }
        if let Some(kept) = kept_code_units(foreign, arguments) {
            return self.kept_code_units(kept, out);
        }
        if let Foreign::HashMap(operation) = foreign {
            return self.hash_map_operation(*operation, arguments, monotype, out);
        }
        if let Some(equal) = self.primitive_array_equality(foreign, arguments, out)? {
            return Ok(equal);
        }
        if let Foreign::ArrayWithRoom = foreign {
            let room = self.value(&arguments[0], out)?;
            let slice = GoExpression::Type(self.go_type(monotype)?);
            return Ok(builtin_call(GoBuiltin::Make, vec![slice, GoExpression::Integer(0), room]));
        }
        if let Foreign::Range = foreign {
            let range = self.go_function(GoFunction { package: GoPackage::Array, name: "Range" });
            let values = self.values(arguments, out)?;
            return Ok(call(range, values));
        }
        if let Foreign::MaybeIndex = foreign {
            return self.maybe_index(arguments, monotype, out);
        }
        if let Foreign::UpdateAt = foreign {
            return self.update_at(arguments, monotype, out);
        }
        if let Foreign::ArrayUpdated = foreign {
            let index = self.value(&arguments[0], out)?;
            let value = self.value(&arguments[1], out)?;
            let elements = self.value(&arguments[2], out)?;
            if let Monotype::FixedArray(..) = self.monotypes.get(arguments[2].monotype) {
                return Ok(self.updated_in_place(elements, index, value, Updated::Exclusive, out));
            }
            if self.ownership.writes_in_place(&arguments[2]) {
                return Ok(self.updated_in_place(elements, index, value, Updated::Exclusive, out));
            }
            if let Some(updated) = self.owned_updates.get(&std::ptr::from_ref(&arguments[2])) {
                let updated = updated.clone();
                return Ok(self.updated_in_place(elements, index, value, updated, out));
            }
            return Ok(self.updated_array(elements, index, value, out));
        }
        if let Foreign::ArrayOverwritten = foreign {
            if let Some(written) = self.overwritten_cell(arguments, out)? {
                return Ok(written);
            }
            let index = self.value(&arguments[0], out)?;
            let value = self.value(&arguments[1], out)?;
            let elements = self.value(&arguments[2], out)?;
            return Ok(self.updated_in_place(elements, index, value, Updated::Exclusive, out));
        }
        if let Foreign::ArrayDifference = foreign {
            return self.array_difference(arguments, monotype, out);
        }
        if let Foreign::ArrayUnion = foreign {
            return self.array_union(arguments, monotype, out);
        }
        if let Foreign::ArrayInserted | Foreign::ArrayDeleted = foreign {
            return self.positioned_write(foreign, arguments, out);
        }
        if let Foreign::IntFromNumber = foreign {
            return self.int_from_number(&arguments[2], monotype, out);
        }
        if let Foreign::Operator(Operator::StringAppend) = foreign
            && self.owned_snocs.contains(&std::ptr::from_ref(&arguments[0]))
        {
            return self.append_to_buffer(arguments, out);
        }
        if let Some((position, owned)) = crate::foreign::owned_hash_map_write(foreign)
            && self.owns_operand(&arguments[position])
        {
            return self.foreign_value(owned, arguments, monotype, out);
        }
        if foreign.calls(crate::foreign::ARRAY_APPEND)
            && self.owns_operand(&arguments[0])
            && let ExpressionKind::Array(elements) = &arguments[1].kind
        {
            let mut values = vec![self.value(&arguments[0], out)?];
            for element in elements {
                let value = self.value(element, out)?;
                values.push(self.typed_constant(value, element.monotype)?);
            }
            return Ok(builtin_call(GoBuiltin::Append, values));
        }
        if let Some(position) = super::ownership::object_write_position(foreign)
            && self.owns_operand(&arguments[position])
        {
            let name = if position == 2 { "InsertOwned" } else { "RemoveOwned" };
            let mut values = vec![];
            for argument in arguments {
                let value = self.value(argument, out)?;
                values.push(self.typed_constant(value, argument.monotype)?);
            }
            let write = GoFunction { package: GoPackage::Object, name };
            return Ok(call(self.go_function(write), values));
        }
        if foreign.calls(crate::foreign::ARRAY_SLICE)
            && let Some(dropped) = dropped_from_end(arguments)
        {
            return self.prefix(&arguments[2], dropped, out);
        }
        if let Foreign::TurnRound = foreign {
            let array = self.value(&arguments[0], out)?;
            if !self.owns_operand(&arguments[0]) {
                let reverse = GoFunction { package: GoPackage::Array, name: "Reverse" };
                return Ok(call(self.go_function(reverse), vec![array]));
            }
            let array = self.hoist(array, "reversed", out);
            out.push(GoStatement::Expression(self.slices("Reverse", vec![array.clone()])));
            return Ok(array);
        }
        if let Foreign::PopStack = foreign {
            let stack = self.value(&arguments[0], out)?;
            let stack = self.hoist(stack, "stack", out);
            let length = builtin_call(GoBuiltin::Len, vec![stack.clone()]);
            let shortened = binary(GoBinaryOperator::Subtract, length, GoExpression::Integer(1));
            return Ok(slice_of(&stack, None, Some(shortened)));
        }
        if let Foreign::Snoc = foreign
            && let Some(built) = self.built_with_spare(&arguments[0], 1, out)?
        {
            // The slice gives an appended constant its type.
            let element = self.value(&arguments[1], out)?;
            return Ok(builtin_call(GoBuiltin::Append, vec![built, element]));
        }
        if let Foreign::Snoc = foreign {
            let array = self.value(&arguments[0], out)?;
            let element = self.value(&arguments[1], out)?;
            let element = self.typed_constant(element, arguments[1].monotype)?;
            if self.owns_operand(&arguments[0]) {
                return Ok(builtin_call(GoBuiltin::Append, vec![array, element]));
            }
            let snoc = self.go_function(GoFunction { package: GoPackage::Array, name: "Snoc" });
            let element_type = self.go_type(arguments[1].monotype)?;
            if matches!(element_type, GoType::Any | GoType::Erased(_)) {
                let function = Box::new(snoc);
                let snoc = GoExpression::Instantiation { function, arguments: vec![element_type] };
                return Ok(call(snoc, vec![array, element]));
            }
            return Ok(call(snoc, vec![array, element]));
        }
        if let Foreign::LazyDefer = foreign {
            if let ExpressionKind::Lambda { parameters, body } = &arguments[0].kind
                && let [parameter] = parameters.as_slice()
                && self.is_already_a_value(body)
            {
                self.locals.insert(parameter.id, unit_value());
                let value = self.value(body, out)?;
                let value = self.typed_constant(value, body.monotype)?;
                let mut evaluated = self.qualified(GoPackage::Lazy, "Evaluated");
                let type_ = self.go_type(body.monotype)?;
                if matches!(type_, GoType::Any | GoType::Erased(_)) {
                    // Go would infer the dynamic type of the value instead.
                    let function = Box::new(evaluated);
                    evaluated = GoExpression::Instantiation { function, arguments: vec![type_] };
                }
                return Ok(call(evaluated, vec![value]));
            }
            return self.lazy_defer(&arguments[0], monotype);
        }
        if let Foreign::LazyForce = foreign {
            if let ExpressionKind::Foreign { foreign, arguments: deferred } = &arguments[0].kind
                && let Foreign::LazyDefer = foreign
                && let ExpressionKind::Lambda { parameters, body } = &deferred[0].kind
                && let [parameter] = parameters.as_slice()
            {
                self.locals.insert(parameter.id, unit_value());
                return self.value(body, out);
            }
            let lazy = self.value(&arguments[0], out)?;
            return Ok(call(field(lazy, "Force"), vec![]));
        }
        if let Foreign::RunEffect | Foreign::UnsafePerformEffect = foreign {
            if self.is_unit(monotype) {
                self.sink(&arguments[0], Mode::Perform, Sink::Discard, out)?;
                return Ok(unit_value());
            }
            let name = self.temporary("performed");
            self.sink(&arguments[0], Mode::Perform, Sink::Define(name.clone()), out)?;
            return Ok(identifier_expression(&name));
        }
        if let Foreign::RecordGet = foreign {
            let ExpressionKind::Literal(Literal::String(label)) = &arguments[0].kind else {
                return self.record_get_by_label(arguments, monotype, out);
            };
            let record = self.value(&arguments[1], out)?;
            return Ok(self.read_field(record, arguments[1].monotype, label));
        }
        if let Foreign::Debug(_) = foreign {
            return Err(GoError::unsupported_construct(
                "a Debug foreign the simplifier did not write out as the calls that print",
            ));
        }
        if let Foreign::RecordOnlyField = foreign {
            return Err(GoError::unsupported_construct(
                "the first field of a record whose type has more than one field, which JavaScript reads in its own key order",
            ));
        }
        if let Foreign::RecordHas = foreign {
            return Err(GoError::unsupported_construct(
                "a label test on a value whose record type is not closed",
            ));
        }
        if let Foreign::Record(_) = foreign {
            return Err(GoError::unsupported_construct(
                "record builders with labels unknown at compile time",
            ));
        }
        if let Foreign::Json(codec) = *foreign {
            return self.json(codec, arguments, monotype, out);
        }
        if let Foreign::Argonaut(
            crate::foreign::Argonaut::Decode { .. }
            | crate::foreign::Argonaut::ReadText { .. }
            | crate::foreign::Argonaut::DecodeString
            | crate::foreign::Argonaut::ObjectOf,
        ) = foreign
        {
            let name = self.temporary("decoded");
            let expression = Expression::new(
                crate::monomorphic::ExpressionKind::Foreign {
                    foreign,
                    arguments: arguments.to_vec(),
                },
                monotype,
            );
            self.sink(&expression, Mode::Value, Sink::Define(name.clone()), out)?;
            return Ok(identifier_expression(&name));
        }
        if let Foreign::ShowForeignErrors = foreign {
            return self.show_foreign_errors(arguments, out);
        }
        if let Foreign::Crash = foreign {
            let message = self.value(&arguments[0], out)?;
            out.push(GoStatement::Expression(builtin_call(GoBuiltin::Panic, vec![message])));
            let type_ = self.go_type(monotype)?;
            let name = self.temporary("unreachable");
            out.push(GoStatement::Variable { name: name.clone(), type_, value: None });
            return Ok(identifier_expression(&name));
        }
        if let Foreign::Unfoldr | Foreign::Unfoldr1 = *foreign {
            return self.unfoldr(*foreign, arguments, out);
        }
        if let Foreign::Project { arity, effectful, .. } = *foreign {
            if effectful && arity > 0 {
                return self.project_effect(*foreign, arguments, monotype, out);
            }
            let called = self.project_call(*foreign, arguments, out)?;
            return self.project_result(*foreign, called, monotype, out);
        }
        if let Foreign::Operator(Operator::ArrayLength) = *foreign
            && self.is_fusible(&arguments[0], fusion::Demand::FORWARD)
        {
            return self.fused_length(&arguments[0], monotype, out);
        }
        if let Some(looped) = self.object_loop(*foreign, arguments, monotype, out)? {
            return Ok(looped);
        }
        if let Foreign::Call { boundary, .. } = foreign
            && let Some(iteration) = boundary.iteration
            && let Some(iterated) = self.iteration(iteration, arguments, monotype, out)?
        {
            return Ok(iterated);
        }
        if foreign.calls(crate::foreign::OBJECT_INDEX)
            && let [object, key] = arguments
            && let Some(value) = self.entry_value(object, key)
        {
            return Ok(value);
        }
        if let Some(built) = self.forward_list(foreign, arguments, monotype, out)? {
            return Ok(built);
        }
        if foreign.calls(crate::foreign::ARRAY_FROM_LIST)
            && let Some(listed) = self.array_from_list(&arguments[0], monotype, out)?
        {
            return Ok(listed);
        }
        if foreign.calls(crate::foreign::ARRAY_UNZIP)
            && let Some(unzipped) = self.unzip(&arguments[0], monotype, out)?
        {
            return Ok(unzipped);
        }
        if foreign.calls(crate::foreign::ARRAY_APPLY)
            && let Some(applied) = self.unit_apply(arguments, monotype, out)?
        {
            return Ok(applied);
        }
        if foreign.calls(crate::foreign::EFFECT_FOLD)
            && let Some(folded) = self.unit_effect_fold(arguments, monotype, out)?
        {
            return Ok(folded);
        }
        if foreign.calls(crate::foreign::ARRAY_SORT_BY) {
            if let Some(sorted) = self.primitive_sort(arguments, Placement::Copied, out)? {
                return Ok(sorted);
            }
            return self.ordering_sort(arguments, Placement::Copied, out);
        }
        if ObjectOperation::of(foreign, arguments) == Some(ObjectOperation::Empty) {
            return self.shared_empty(foreign, monotype, "emptyObject");
        }
        if foreign.calls(crate::foreign::KEYED_EMPTY) {
            return self.shared_empty(foreign, monotype, "emptyHashMap");
        }
        if let Some(test) = self.json_kind_test(foreign, arguments, out)? {
            return Ok(test);
        }
        if let Foreign::Call { function, boundary, .. } = *foreign {
            let values = self.boundary_arguments(arguments, boundary, monotype, true, out)?;
            if let Some(standard) = self.standard_call(function, &values, arguments) {
                return Ok(standard);
            }
            let function = self.boundary_function(function, boundary, monotype)?;
            let result = match self.text_member(foreign, arguments) {
                Some(member) => member,
                None => call(function, values),
            };
            if boundary.found
                && let Some(constructors) = boundary.maybe
            {
                return self.found_maybe(
                    result,
                    arguments,
                    constructors,
                    boundary.record_result,
                    monotype,
                    out,
                );
            }
            if boundary.record_result {
                return self.record_from_results(result, monotype, out);
            }
            return Ok(result);
        }
        if let Foreign::ReferenceEqual = *foreign {
            return self.reference_equal(&arguments[0], &arguments[1], out);
        }
        let mut values = self.values(arguments, out)?;
        Ok(match *foreign {
            Foreign::Operator(Operator::Compare(comparison))
                if !matches!(comparison, Comparison::Equal | Comparison::NotEqual)
                    && matches!(self.monotypes.get(arguments[0].monotype), Monotype::String) =>
            {
                self.string_ordering(comparison, values)
            }
            Foreign::Operator(operator) => self.operator(operator, values),
            Foreign::Int64 { operation, signedness } => {
                self.int64_operation(operation, signedness, values)
            }
            Foreign::Int32(operation) => self.int32_operation(operation, values),
            Foreign::Constant(function) => self.go_function(function),
            Foreign::Unit => unit_value(),
            Foreign::UnsafeCoerce => {
                let position = arguments[0].position;
                self.coerce_at(values.remove(0), arguments[0].monotype, monotype, position, out)?
            }
            Foreign::Identity => values.remove(0),
            _ => unreachable!("invariant violated: effectful foreign reached value conversion"),
        })
    }

    fn shared_empty(
        &mut self,
        foreign: &'static Foreign,
        monotype: MonotypeId,
        base: &str,
    ) -> GoResult<GoExpression> {
        if let Some(name) = self.empty_containers.get(&monotype) {
            return Ok(identifier_expression(name));
        }
        let Foreign::Call { function, boundary, .. } = *foreign else {
            unreachable!("invariant violated: an empty container is a call")
        };
        let function = self.boundary_function(function, boundary, monotype)?;
        let name = self.global_name(Spelling::Base(base.into()));
        self.type_declarations.push(GoDeclaration::Variable {
            name: name.clone(),
            type_: None,
            value: call(function, vec![]),
            line: None,
        });
        self.empty_containers.insert(monotype, name.clone());
        Ok(identifier_expression(&name))
    }

    /// `unsafeGet label record` with a label known only at run time, over a
    /// record whose fields the specialised type fixes: a switch over the
    /// labels of the fields that can stand at the requested type. A field
    /// whose type has a different shape cannot be the one read, since the
    /// caller uses the result at its own type; `Data.Variant` reads its
    /// handlers this way after asking `unsafeHas`.
    fn record_get_by_label(
        &mut self,
        arguments: &[Expression],
        monotype: MonotypeId,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        let Monotype::Record(fields) = self.monotypes.get(arguments[1].monotype).clone() else {
            return Err(GoError::unsupported_construct(
                "record access through a run-time label into a value that is not a closed record",
            ));
        };
        let label = self.value(&arguments[0], out)?;
        let record = self.value(&arguments[1], out)?;
        let record = self.shared(record, "record", out);
        let chosen = self.temporary("field");
        let mut cases = Vec::with_capacity(fields.len());
        for record_field in fields.iter() {
            let mut body = vec![];
            let read = self.read_field(record.clone(), arguments[1].monotype, &record_field.label);
            let value = match self.coerce(read, record_field.monotype, monotype, &mut body) {
                Ok(value) => value,
                Err(GoError::Unsupported {
                    state: crate::error::UnsupportedState::Construct { construct },
                    ..
                }) if construct == coerce::UNRELATED_TYPES => continue,
                Err(error) => return Err(error),
            };
            body.push(GoStatement::Assign {
                targets: vec![identifier_expression(&chosen)],
                values: vec![value],
            });
            let label = GoExpression::String(record_field.label.to_string());
            cases.push(GoCase { values: vec![label], body, line: None });
        }
        if cases.is_empty() {
            return Err(GoError::unsupported_construct(
                "record access through a run-time label where no field has the requested type",
            ));
        }
        let type_ = self.go_type(monotype)?;
        out.push(GoStatement::Variable { name: chosen.clone(), type_, value: None });
        out.push(GoStatement::Switch { value: Some(label), cases, default: None });
        Ok(identifier_expression(&chosen))
    }
}

#[derive(Clone)]
pub(super) enum Updated {
    CopiedOnce(String),
    Exclusive,
}

/// How many elements `slice 0 (length xs - dropped) xs` leaves off the end of the array it
/// slices, when its bounds are those.
fn dropped_from_end(arguments: &[Expression]) -> Option<i64> {
    let [start, end, array] = arguments else { return None };
    let ExpressionKind::Literal(Literal::Int(0)) = start.kind else { return None };
    let ExpressionKind::Local(sliced) = array.kind else { return None };
    let ExpressionKind::Foreign {
        foreign: Foreign::Operator(Operator::IntSubtract),
        arguments: subtracted,
    } = &end.kind
    else {
        return None;
    };
    let [length, dropped] = subtracted.as_slice() else { return None };
    let ExpressionKind::Literal(Literal::Int(dropped)) = dropped.kind else { return None };
    let measured = match &length.kind {
        ExpressionKind::Foreign {
            foreign: Foreign::Operator(Operator::ArrayLength),
            arguments: measured,
        } => measured,
        _ => return None,
    };
    let kinds = measured.iter().map(|m| &m.kind).collect::<Vec<_>>();
    let [ExpressionKind::Local(measured)] = kinds[..] else { return None };
    (*measured == sliced && dropped >= 0).then_some(dropped)
}

fn slice_of(
    elements: &GoExpression,
    low: Option<GoExpression>,
    high: Option<GoExpression>,
) -> GoExpression {
    GoExpression::Slice {
        value: Box::new(elements.clone()),
        low: low.map(Box::new),
        high: high.map(Box::new),
    }
}

/// The array that a write at a position, which an owned array takes in place, starts from.
fn written_array<'e>(foreign: &Foreign, arguments: &'e [Expression]) -> Option<&'e Expression> {
    match foreign {
        Foreign::ArrayUpdated | Foreign::ArrayInserted => Some(&arguments[2]),
        Foreign::ArrayDeleted => Some(&arguments[1]),
        _ => None,
    }
}

pub(super) fn updated_arrays(body: &Expression) -> rustc_hash::FxHashSet<*const Expression> {
    let mut written = rustc_hash::FxHashSet::default();
    crate::monomorphic::traversal::visit(body, &mut |expression| {
        let ExpressionKind::Foreign { foreign, arguments } = &expression.kind else { return };
        if let Some(array) = written_array(foreign, arguments) {
            written.insert(std::ptr::from_ref(array));
        }
    });
    written
}

impl<Q> Emitter<'_, '_, '_, Q>
where
    Q: checking::ExternalQueries,
{
    /// `eq` of two arrays whose elements compare with `==`, as Ints, Chars, Strings, Booleans and
    /// Numbers do in PureScript, without calling the element equality for each pair: Ints, Chars
    /// and Booleans, equal exactly when their bits are, as bytes Go compares many at a time, and
    /// Strings and Numbers, whose `-0` and `NaN` bits do not say, by `slices.Equal`.
    fn primitive_array_equality(
        &mut self,
        foreign: &Foreign,
        arguments: &[Expression],
        out: &mut Vec<GoStatement>,
    ) -> GoResult<Option<GoExpression>> {
        let Foreign::Call { function, .. } = foreign else { return Ok(None) };
        if function.package != GoPackage::Array || function.name != "Eq" {
            return Ok(None);
        }
        let [equal, left, right] = arguments else { return Ok(None) };
        let Monotype::Array(element) = *self.monotypes.get(left.monotype) else { return Ok(None) };
        let element = self.go_type(element)?;
        let bitwise = matches!(element, GoType::Int | GoType::Rune | GoType::Bool);
        let comparable = bitwise || matches!(element, GoType::String | GoType::Float64);
        if !comparable || !self.is_native_equality(equal) {
            return Ok(None);
        }
        let left = self.value(left, out)?;
        let right = self.value(right, out)?;
        if bitwise {
            let equal = GoFunction { package: GoPackage::Array, name: "EqualBits" };
            return Ok(Some(call(self.go_function(equal), vec![left, right])));
        }
        Ok(Some(self.slices("Equal", vec![left, right])))
    }

    /// Whether `function` is `\a b -> a == b` on its two parameters, inline or the body of the
    /// function it names.
    fn is_native_equality(&self, function: &Expression) -> bool {
        let compares = |parameters: &[&Local], body: &Expression| {
            let ExpressionKind::Foreign { foreign, arguments } = &body.kind else { return false };
            let is_equality =
                matches!(foreign, Foreign::Operator(Operator::Compare(Comparison::Equal)));
            let ([first, second], [left, right]) = (parameters, arguments.as_slice()) else {
                return false;
            };
            let is = |argument: &Expression, local: &Local| matches!(argument.kind, ExpressionKind::Local(id) if id == local.id);
            is_equality
                && ((is(left, first) && is(right, second))
                    || (is(left, second) && is(right, first)))
        };
        match self.callback(function, 2) {
            Some(Found::Inline { parameters, body }) => compares(&parameters, body),
            Some(Found::Direct { callee, leading: [], .. }) => {
                let callee = self.program.function(callee);
                let parameters: Vec<&Local> = callee.parameters.iter().collect();
                compares(&parameters, &callee.body)
            }
            _ => false,
        }
    }
}
