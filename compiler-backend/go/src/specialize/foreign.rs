use std::sync::Arc;

use checking::TypeId;
use checking::core::Type;
use checking::tree::DeclarationAbstraction;
use files::FileId;
use indexing::TermItemId;
use smol_str::SmolStr;

use super::{Scope, Specializer};
use crate::erasure::Erasure;
use crate::error::{GoError, GoResult, UnsupportedState};
use crate::foreign::{
    Accumulator, Boundary, Foreign, ForeignPackages, Forwarding, HandsBack, Signature, Spelled,
};
use crate::monomorphic::{Expression, ExpressionKind, Literal, Local};
use crate::monotype::{Monotype, MonotypeId, supported};
use crate::scheme::rank_n_scheme;
use crate::types::Substitution;

impl<'q, Q> Specializer<'q, Q>
where
    Q: checking::ExternalQueries,
{
    /// Records the records that foreign packages' structs represent: a struct named like a
    /// record synonym without parameters of its module stands for that synonym's record.
    pub fn adopt_foreign_structs(&mut self) -> GoResult<()> {
        for (module_name, struct_name) in &self.foreign_packages.structs {
            let Some(file_id) = self.context.queries.module_file(module_name) else { continue };
            let module = self.context.module(file_id)?;
            let synonym = module.indexed.items.iter_types().find_map(|(item, indexed)| {
                (indexed.name.as_deref() == Some(struct_name.as_str())).then_some(item)
            });
            let Some(synonym) = synonym.and_then(|item| module.checked.lookup_synonym(item)) else {
                continue;
            };
            if !synonym.parameters.is_empty() {
                continue;
            }
            let expansion = crate::monotype::expand_synonyms(&mut self.context, synonym.expansion)?;
            let Some(record) = supported(self.monotypes.monotype(&mut self.context, expansion))?
            else {
                continue;
            };
            if !matches!(self.monotypes.get(record), Monotype::Record(_)) {
                continue;
            }
            let uncurried = self.uncurried_fields(expansion)?;
            if !uncurried.is_empty() {
                self.monotypes.uncurried_fields.insert(record, uncurried);
            }
            let owner = (module_name.clone(), struct_name.clone());
            let previous = self.monotypes.foreign_records.insert(record, owner);
            if let Some((other_module, other_struct)) = previous {
                return Err(GoError::SharedRecordStruct {
                    first: format!(
                        "{}.{other_struct}",
                        ForeignPackages::package_name(&other_module)
                    ),
                    second: format!("{}.{struct_name}", ForeignPackages::package_name(module_name)),
                });
            }
        }
        Ok(())
    }

    fn uncurried_fields(&mut self, record: TypeId) -> GoResult<Vec<(SmolStr, Arc<[usize]>)>> {
        let (_, arguments) = self.context.types.spine(record);
        let Some(&row) = arguments.first() else { return Ok(vec![]) };
        let row = crate::monotype::expand_synonyms(&mut self.context, row)?;
        let Type::Row(row) = self.context.types.lookup(row).clone() else { return Ok(vec![]) };
        let row = self.context.queries.lookup_row_type(row).clone();
        let mut uncurried = vec![];
        for field in row.fields.iter() {
            if let Some(groups) = self.context.argument_groups(field.id)? {
                uncurried.push((field.label.clone(), Arc::from(groups)));
            }
        }
        Ok(uncurried)
    }

    pub(super) fn abstraction_types(
        &mut self,
        scope: &Scope,
        abstractions: &[DeclarationAbstraction],
        instantiations: &Substitution,
    ) -> GoResult<Vec<TypeId>> {
        let mut types = vec![];
        for abstraction in abstractions {
            match abstraction {
                DeclarationAbstraction::Type { binder, .. } => {
                    let binder = self.context.queries.lookup_forall_binder(*binder);
                    let Some(&argument) = instantiations.get(&binder.name) else {
                        let variable = self.variable_text(binder.name)?;
                        return Err(scope
                            .unsupported(UnsupportedState::UninstantiatedVariable { variable }));
                    };
                    types.push(argument);
                }
                DeclarationAbstraction::Evidence { .. } | DeclarationAbstraction::Argument => {}
            }
        }
        Ok(types)
    }

    /// Records how many arrows each parameter of a generic helper declares; see
    /// `Boundary::callback_arities`. Only pure helpers (`Call`) take
    /// uniformly represented callbacks.
    pub(super) fn with_callback_arities(
        &mut self,
        file_id: FileId,
        term: TermItemId,
        foreign: &'static Foreign,
    ) -> GoResult<&'static Foreign> {
        let boundary = match foreign {
            Foreign::Call { boundary, .. } | Foreign::Perform { boundary, .. } => *boundary,
            _ => return Ok(foreign),
        };
        let declared = match self.callback_arities.get(&(file_id, term)) {
            Some(&declared) => declared,
            None => {
                let module = self.context.module(file_id)?;
                let Some(signature) = module.checked.lookup_term_item_type(term) else {
                    return Ok(foreign);
                };
                let signature = crate::monotype::expand_synonyms(&mut self.context, signature)?;
                let (_, mut current) = self.context.types.peel_quantifiers(signature);
                let mut arities = vec![];
                let mut parameters = vec![];
                while let Some((parameter, result)) = self.context.types.function_parts(current) {
                    let (_, parameter) = self.context.types.peel_quantifiers(parameter);
                    let mut arrows = 0;
                    let mut inner = parameter;
                    while let Some((_, result)) = self.context.types.function_parts(inner) {
                        arrows += 1;
                        inner = result;
                    }
                    arities.push(arrows);
                    parameters.push(self.spelled(parameter)?);
                    current = result;
                }
                if parameters.is_empty() {
                    let (parts, result) = self.uncurried_parts(current)?;
                    arities = parts.iter().map(Spelled::arrows).collect();
                    parameters = parts;
                    current = result;
                }
                let result = self.spelled(current)?;
                let arities: &'static [usize] = Box::leak(arities.into_boxed_slice());
                let signature = Box::new(Signature { parameters, result });
                let signature: &'static Signature = Box::leak(signature);
                self.callback_arities.insert((file_id, term), (arities, signature));
                (arities, signature)
            }
        };
        let (callback_arities, signature) = declared;
        let boundary = Boundary { callback_arities, signature: Some(signature), ..boundary };
        let learned = match *foreign {
            Foreign::Call { function, arity, .. } => Foreign::Call { function, arity, boundary },
            Foreign::Perform { function, arity, .. } => {
                Foreign::Perform { function, arity, boundary }
            }
            _ => unreachable!(),
        };
        Ok(learned.interned())
    }

    pub(super) fn accumulated_monotype(
        &mut self,
        scope: &Scope,
        file_id: FileId,
        term: TermItemId,
        instantiations: &Substitution,
        accumulator: Accumulator,
    ) -> GoResult<MonotypeId> {
        let module = self.context.module(file_id)?;
        let declared = module
            .checked
            .lookup_term_item_type(term)
            .ok_or_else(|| scope.unsupported(UnsupportedState::MissingDeclaration))?;
        let declared = crate::monotype::expand_synonyms(&mut self.context, declared)?;
        let (names, body) = self.context.types.peel_quantifiers(declared);
        let element = names.get(accumulator.element).and_then(|name| instantiations.get(name));
        let Some(&element) = element else {
            let variable = format!("accumulator element {}", accumulator.element);
            let state = UnsupportedState::UninstantiatedVariable { variable };
            return Err(scope.unsupported(state));
        };
        let cons_list = self.context.types.cons_list();
        let cons_list = self.context.queries.intern_type(Type::Application(cons_list, element));
        let (head, arguments) = self.context.types.spine(body);
        let parameter = match self.is_uncurried_function(head)? {
            true => arguments.get(accumulator.parameter).copied(),
            false => {
                let mut current = body;
                for _ in 0..accumulator.parameter {
                    let parts = self.context.types.function_parts(current);
                    current = parts.map_or(current, |(_, rest)| rest);
                }
                self.context.types.function_parts(current).map(|(parameter, _)| parameter)
            }
        };
        let Some(parameter) = parameter else {
            return Err(scope.unsupported(UnsupportedState::MissingDeclaration));
        };
        let parameter = self.context.types.substitute(parameter, instantiations);
        if let Some(scheme) = rank_n_scheme(&mut self.context, parameter)?
            && self.monotypes.schemes.add_accumulator(scheme.key, cons_list)
        {
            self.grown = true;
        }
        self.declared_monotype(scope, declared, instantiations)
    }

    fn is_uncurried_function(&mut self, head: TypeId) -> GoResult<bool> {
        let Type::Constructor(file_id, item) = self.context.types.lookup(head).clone() else {
            return Ok(false);
        };
        let module = self.context.module(file_id)?;
        let name = module.indexed.items[item].name.clone().unwrap_or_default();
        Ok(module.name == "Data.Function.Uncurried"
            && name.strip_prefix("Fn").is_some_and(|count| count.parse::<usize>().is_ok()))
    }

    fn uncurried_parts(&mut self, type_id: TypeId) -> GoResult<(Vec<Spelled>, TypeId)> {
        let (head, arguments) = self.context.types.spine(type_id);
        let uncurried = self.is_uncurried_function(head)?;
        let Some((&result, parameters)) = arguments.split_last().filter(|_| uncurried) else {
            return Ok((vec![], type_id));
        };
        let mut spelled = Vec::with_capacity(parameters.len());
        for &parameter in parameters {
            spelled.push(self.spelled(parameter)?);
        }
        Ok((spelled, result))
    }

    fn spelled(&mut self, type_id: TypeId) -> GoResult<Spelled> {
        let (_, type_id) = self.context.types.peel_quantifiers(type_id);
        if let Some((argument, result)) = self.context.types.function_parts(type_id) {
            let argument = self.spelled(argument)?;
            let result = self.spelled(result)?;
            return Ok(Spelled::Function(Box::new(argument), Box::new(result)));
        }
        let (head, arguments) = self.context.types.spine(type_id);
        let Type::Constructor(file_id, item) = self.context.types.lookup(head).clone() else {
            return Ok(Spelled::Opaque);
        };
        let module = self.context.module(file_id)?;
        let name = module.indexed.items[item].name.clone().unwrap_or_default();
        Ok(match (module.name.as_str(), name.as_str(), &arguments[..]) {
            ("Prim", "Int" | "Number" | "Char", []) => Spelled::Scalar,
            ("Prim", "Array", &[argument]) => Spelled::Array(Box::new(self.spelled(argument)?)),
            ("Effect", "Effect", &[argument]) => Spelled::Effect(Box::new(self.spelled(argument)?)),
            _ => Spelled::Opaque,
        })
    }

    /// A foreign written in Go takes a rank-N argument at its erased type, `func(any) F` for
    /// `forall a b. a -> f a b`: it cannot pick an instantiation out of a record of them, the
    /// representation a field or parameter of the same type elsewhere in the program
    /// (`Effect.Aff`'s `FFIUtil`) gives that type.
    pub(super) fn project_foreign_monotype(
        &mut self,
        scope: &Scope,
        file_id: FileId,
        term: TermItemId,
        instantiations: &Substitution,
        monotype: MonotypeId,
    ) -> GoResult<MonotypeId> {
        let module = self.context.module(file_id)?;
        let Some(declared) = module.checked.lookup_term_item_type(term) else {
            return Ok(monotype);
        };
        let instantiated = self.instantiated_type(scope, declared, instantiations)?;
        let erased = self.context.types.erased(Erasure::RankN);
        let mut quantified = vec![];
        let erased_type =
            self.context.types.erase_quantified(instantiated, erased, &mut quantified);
        if erased_type == instantiated {
            return Ok(monotype);
        }
        for quantified in quantified {
            self.instantiate_at_erased_types(scope, quantified, erased)?;
        }
        self.closed_monotype(scope, erased_type)
    }

    /// A rank-N type specialized per instantiation reaches the foreign as a record of its
    /// instantiations, so it gets one at the erased types for the foreign to take.
    fn instantiate_at_erased_types(
        &mut self,
        scope: &Scope,
        quantified: TypeId,
        erased: TypeId,
    ) -> GoResult<()> {
        let Some(scheme) = rank_n_scheme(&mut self.context, quantified)? else { return Ok(()) };
        if !self.monotypes.schemes.is_rank_n(&scheme.key) {
            return Ok(());
        }
        let types: Vec<TypeId> = scheme.names.iter().map(|_| erased).collect();
        if self.monotypes.schemes.find(&scheme.key, &types).is_some() {
            return Ok(());
        }
        let label = Some(SmolStr::new_static("Erased"));
        self.discover_labelled(scope, scheme.key, types, vec![], label)
    }

    pub(super) fn project_foreign(
        &mut self,
        scope: &Scope,
        file_id: FileId,
        term: TermItemId,
        instantiations: &Substitution,
        monotype: MonotypeId,
    ) -> GoResult<Foreign> {
        let mut arity = 0;
        let mut current = monotype;
        while let Some((_, result)) = self.monotypes.function_parts(current) {
            arity += 1;
            current = result;
        }
        let effectful = self.monotypes.effect_result(current).is_some();
        // Go has no generic variables: a quantified foreign value is a generic function
        // taking its quantifiers' instantiations in declared order.
        let mut type_arguments = vec![];
        let declared = self.context.module(file_id)?.checked.lookup_term_item_type(term);
        let declared = match declared {
            Some(declared) => Some(crate::monotype::expand_synonyms(&mut self.context, declared)?),
            None => None,
        };
        let instantiated = match declared {
            Some(_) if arity == 0 => true,
            Some(declared) => self.result_alone_mentions_a_quantifier(declared)?,
            None => false,
        };
        if let Some(declared) = declared.filter(|_| instantiated) {
            for quantifier in self.context.types.peel_quantifiers(declared).0 {
                let Some(&argument) = instantiations.get(&quantifier) else {
                    let variable = self.variable_text(quantifier)?;
                    let state = UnsupportedState::UninstantiatedVariable { variable };
                    return Err(scope.unsupported(state));
                };
                type_arguments.push(self.closed_monotype(scope, argument)?);
            }
        }
        let type_arguments = Box::leak(type_arguments.into_boxed_slice());
        let hands_back = match declared {
            Some(declared) => self.handed_back(declared, arity)?,
            None => None,
        };
        Ok(Foreign::Project { file_id, term, arity, effectful, type_arguments, hands_back })
    }

    /// Notes which sized numbers of a project foreign's Go signature hold an Int or a Number of
    /// its PureScript type, `int32` of `func Sleep(milliseconds int32)` for `Int -> Effect Unit`,
    /// for its calls to convert. A sized number where the PureScript type is something else, a
    /// foreign data type that Go represents as `int32`, stays as the foreign takes or returns it.
    pub(super) fn note_sized_numbers(
        &mut self,
        module_name: &str,
        name: &str,
        monotype: MonotypeId,
    ) {
        let function = crate::naming::exported(name);
        let Some(source) = self.foreign_packages.source(module_name) else { return };
        let Some(signature) = source.opacity.signatures.get(&function) else { return };
        let mut current = monotype;
        let mut sized_parameters = Vec::with_capacity(signature.sized_parameters.len());
        for sized in &signature.sized_parameters {
            let parameter = self.monotypes.function_parts(current);
            if let Some((_, result)) = parameter {
                current = result;
            }
            let numeric = parameter.is_some_and(|(argument, _)| self.is_int_or_number(argument));
            sized_parameters.push(sized.clone().filter(|_| numeric));
        }
        let result = self.monotypes.effect_result(current).unwrap_or(current);
        let numeric_result = self.is_int_or_number(result);
        let sized_result = signature.sized_result.clone().filter(|_| numeric_result);
        if sized_result.is_none() && sized_parameters.iter().all(Option::is_none) {
            return;
        }
        let converted = crate::foreign::ForeignSignature {
            sized_parameters,
            sized_result,
            ..signature.clone()
        };
        let package = ForeignPackages::package_name(module_name);
        self.monotypes.sized_foreign_signatures.insert((package, function), converted);
    }

    fn is_int_or_number(&self, monotype: MonotypeId) -> bool {
        matches!(self.monotypes.get(monotype), Monotype::Int | Monotype::Number)
    }

    /// The argument that a foreign's declared type makes it answer: one whose result, after an
    /// `Effect`, is a quantified variable that only one parameter mentions, as itself or as the
    /// result of a function of something else. Having no other value of that type, the foreign
    /// answers its argument, or what calling that function answered.
    fn handed_back(&mut self, declared: TypeId, arity: usize) -> GoResult<Option<HandsBack>> {
        let (quantifiers, mut current) = self.context.types.peel_quantifiers(declared);
        let mut parameters = vec![];
        while let Some((parameter, result)) = self.context.types.function_parts(current) {
            parameters.push(parameter);
            current = result;
        }
        if quantifiers.is_empty() || parameters.len() != arity {
            return Ok(None);
        }
        let current = self.context.types.strip_annotations(current);
        let (head, arguments) = self.context.types.spine(current);
        let result = match *self.context.types.lookup(head) {
            Type::Constructor(file_id, item)
                if self.context.is_type(file_id, item, "Effect", "Effect")? =>
            {
                let [result] = arguments[..] else { return Ok(None) };
                self.context.types.strip_annotations(result)
            }
            _ => current,
        };
        let Type::Rigid(variable, _, _) = *self.context.types.lookup(result) else {
            return Ok(None);
        };
        if !quantifiers.contains(&variable) {
            return Ok(None);
        }
        let mut handed = None;
        for (position, &parameter) in parameters.iter().enumerate() {
            let mut mentioned = vec![];
            self.collect_rigid_names(parameter, &mut mentioned);
            if !mentioned.contains(&variable) {
                continue;
            }
            if handed.is_some() {
                return Ok(None);
            }
            let parameter = self.context.types.strip_annotations(parameter);
            handed = match self.context.types.lookup(parameter).clone() {
                Type::Rigid(name, _, _) if name == variable => Some(HandsBack::Argument(position)),
                _ => match self.context.types.function_parts(parameter) {
                    Some((argument, called)) => {
                        let called = self.context.types.strip_annotations(called);
                        let mut before = vec![];
                        self.collect_rigid_names(argument, &mut before);
                        let answers = matches!(
                            *self.context.types.lookup(called),
                            Type::Rigid(name, _, _) if name == variable
                        );
                        match answers && !before.contains(&variable) {
                            true => Some(HandsBack::Called(position)),
                            false => return Ok(None),
                        }
                    }
                    None => return Ok(None),
                },
            };
        }
        Ok(handed)
    }

    fn result_alone_mentions_a_quantifier(&mut self, declared: TypeId) -> GoResult<bool> {
        let (quantifiers, mut current) = self.context.types.peel_quantifiers(declared);
        if quantifiers.is_empty() {
            return Ok(false);
        }
        let mut parameters = vec![];
        while let Some((parameter, result)) = self.context.types.function_parts(current) {
            parameters.push(parameter);
            current = result;
        }
        let mut result = current;
        if let Some(arity) = self.context.uncurried_function_arity(current)? {
            let (_, arguments) = self.context.types.spine(current);
            if let Some((&last, uncurried)) = arguments.split_last() {
                parameters.extend(uncurried.iter().take(arity));
                result = last;
            }
        }
        let mut mentioned_by_parameters = vec![];
        for parameter in parameters {
            self.collect_rigid_names(parameter, &mut mentioned_by_parameters);
        }
        let mut mentioned_by_result = vec![];
        self.collect_rigid_names(result, &mut mentioned_by_result);
        Ok(quantifiers.iter().any(|quantifier| {
            mentioned_by_result.contains(quantifier)
                && !mentioned_by_parameters.contains(quantifier)
        }))
    }

    fn collect_rigid_names(&self, type_id: TypeId, names: &mut Vec<checking::core::Name>) {
        let type_id = self.context.types.strip_annotations(type_id);
        match self.context.types.lookup(type_id).clone() {
            Type::Rigid(name, _, _) => names.push(name),
            Type::Application(function, argument) | Type::Function(function, argument) => {
                self.collect_rigid_names(function, names);
                self.collect_rigid_names(argument, names);
            }
            Type::Forall(_, inner) | Type::Constrained(_, inner) => {
                self.collect_rigid_names(inner, names);
            }
            Type::Row(row) => {
                let row = self.context.queries.lookup_row_type(row).clone();
                for field in row.fields.iter() {
                    self.collect_rigid_names(field.id, names);
                }
                if let Some(tail) = row.tail {
                    self.collect_rigid_names(tail, names);
                }
            }
            _ => {}
        }
    }

    /// A foreign that only hands its work on (`foreign::Forwarding`), as the lambda that does:
    /// `\a0 … an -> ak am … an`, `\a0 … an -> ak {}` or the constant.
    pub(super) fn forwarded(&mut self, forwarding: Forwarding, monotype: MonotypeId) -> Expression {
        let (function, from) = match forwarding {
            Forwarding::Int(value) => {
                return Expression::new(ExpressionKind::Literal(Literal::Int(value)), monotype);
            }
            Forwarding::Apply { function, from } => (function, Some(from)),
            Forwarding::ApplyEmptyRecord { function } => (function, None),
        };
        let mut parameters = vec![];
        let mut current = monotype;
        while let Some((argument, result)) = self.monotypes.function_parts(current) {
            parameters.push(self.fresh_local(self.monotypes.value_name(argument), argument));
            current = result;
        }
        let arguments = match from {
            Some(from) => parameters[from..].iter().map(Local::expression).collect(),
            None => {
                let (empty, _) = self
                    .monotypes
                    .function_parts(parameters[function].monotype)
                    .expect("invariant violated: the forwarded argument is a function");
                vec![Expression::new(ExpressionKind::Record(vec![]), empty)]
            }
        };
        let function = Box::new(parameters[function].expression());
        let body = Expression::new(ExpressionKind::Apply { function, arguments }, current);
        self.lambda(parameters, body)
    }

    pub(super) fn foreign(
        &mut self,
        foreign: &'static Foreign,
        monotype: MonotypeId,
    ) -> Expression {
        let arity = foreign.arity();
        if arity == 0 {
            return Expression::new(
                ExpressionKind::Foreign { foreign, arguments: vec![] },
                monotype,
            );
        }
        let mut parameters = Vec::with_capacity(arity);
        let mut current = monotype;
        for _ in 0..arity {
            let (argument, result) = self
                .monotypes
                .function_parts(current)
                .expect("invariant violated: foreign arity exceeds its function type");
            parameters.push(self.fresh_local(self.monotypes.value_name(argument), argument));
            current = result;
        }
        let arguments = parameters.iter().map(Local::expression).collect();
        let body = Expression::new(ExpressionKind::Foreign { foreign, arguments }, current);
        self.lambda(parameters, body)
    }
}
