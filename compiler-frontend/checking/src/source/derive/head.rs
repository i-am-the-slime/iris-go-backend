use building_types::QueryResult;
use files::FileId;
use indexing::{DeriveItemId, TypeItemId};
use itertools::Itertools;
use smol_str::SmolStr;

use crate::ExternalQueries;
use crate::context::CheckContext;
use crate::core::{
    Name, Type, TypeId, constraint, fd, generalise, signature, toolkit, unification, zonk,
};
use crate::error::{DeriveErrorKind, ErrorCrumb};
use crate::source::types;
use crate::source::types::application;
use crate::state::CheckState;

use super::{
    DeriveDispatch, DeriveHeadResult, DeriveStrategy, DerivedData, clause_context, contravariant,
    derive_dispatch, eq_ord, eq1_ord1, foldable, functor, generic, newtype, tools, traversable,
    via,
};

pub fn check_derive_declarations<Q>(
    state: &mut CheckState,
    context: &CheckContext<Q>,
) -> QueryResult<Vec<DeriveHeadResult>>
where
    Q: ExternalQueries,
{
    let mut derives = Vec::new();

    for &item_id in &context.grouped.derive_items {
        let Some(item) = context.lowered.tree.get_derive_item(item_id) else { continue };
        let Some((class_file, class_id)) = item.resolution else { continue };
        let item = CheckDeriveDeclaration {
            derive_id: context.indexed.items[item_id].id,
            item_id,
            class_file,
            class_id,
            kind: &item.kind,
        };
        let result = state.with_error_crumb(ErrorCrumb::DeriveDeclaration(item_id), |state| {
            check_derive_declaration(state, context, item)
        })?;
        if let Some(derive) = result {
            derives.push(derive);
        }
    }

    clause_context::infer_clause_contexts(state, context, derives)
}

struct CheckDeriveDeclaration<'a> {
    derive_id: indexing::DeriveId,
    item_id: DeriveItemId,
    class_file: FileId,
    class_id: TypeItemId,
    kind: &'a lowering::DeriveItemKind,
}

enum Deriving {
    Native,
    Newtype,
    Via { via: lowering::TypeId, position: usize, floating: Vec<(Name, TypeId)> },
}

impl Deriving {
    fn new(newtype: bool, via: Option<lowering::TypeId>, position: usize) -> Deriving {
        match via {
            Some(via) => Deriving::Via { via, position, floating: vec![] },
            None if newtype => Deriving::Newtype,
            None => Deriving::Native,
        }
    }

    fn with_floating(self, floating: Vec<(Name, TypeId)>) -> Deriving {
        match self {
            Deriving::Via { via, position, .. } => Deriving::Via { via, position, floating },
            deriving => deriving,
        }
    }
}

struct CheckKnownClassDerive<'a> {
    class_file: FileId,
    class_id: TypeItemId,
    class_arity_matches: bool,
    arguments: &'a [TypeId],
}

fn check_known_class_derive<Q>(
    state: &mut CheckState,
    context: &CheckContext<Q>,
    item: CheckKnownClassDerive,
) -> QueryResult<Option<DeriveStrategy>>
where
    Q: ExternalQueries,
{
    let CheckKnownClassDerive { class_file, class_id, class_arity_matches, arguments } = item;

    let dispatch = derive_dispatch(context, class_file, class_id);
    let Some(expected) = dispatch.arity() else {
        state.insert_error(DeriveErrorKind::CannotDeriveClass { class_file, class_id });
        return Ok(None);
    };

    if arguments.len() != expected {
        if class_arity_matches {
            state.insert_error(DeriveErrorKind::DeriveInvalidArity {
                class_file,
                class_id,
                expected,
                actual: arguments.len(),
            });
        }
        return Ok(None);
    }

    let derived_type = arguments[0];
    let local_type = if dispatch.accepts_foreign_data() {
        tools::extract_local_type_constructor(state, context, derived_type)?
    } else {
        tools::extract_local_algebraic_data(state, context, derived_type)?
    };

    let Some((data_file, data_id)) = local_type else {
        state.insert_error(DeriveErrorKind::CannotDeriveForType { type_id: derived_type });
        return Ok(None);
    };

    let derived = DerivedData { derived_type, data_file, data_id };

    let strategy = match dispatch {
        DeriveDispatch::Eq | DeriveDispatch::Ord => {
            Some(eq_ord::check_derive_field_constraints(class_file, class_id, derived))
        }
        DeriveDispatch::Eq1 => {
            eq1_ord1::check_derive_eq1(state, context, class_file, class_id, derived)
        }
        DeriveDispatch::Ord1 => {
            eq1_ord1::check_derive_ord1(state, context, class_file, class_id, derived)
        }
        DeriveDispatch::Functor => {
            Some(functor::check_derive_functor(class_file, class_id, derived))
        }
        DeriveDispatch::Bifunctor => {
            Some(functor::check_derive_bifunctor(context, class_file, class_id, derived))
        }
        DeriveDispatch::Contravariant => {
            Some(contravariant::check_derive_contravariant(class_file, class_id, derived))
        }
        DeriveDispatch::Profunctor => {
            Some(contravariant::check_derive_profunctor(context, derived))
        }
        DeriveDispatch::Foldable => {
            Some(foldable::check_derive_foldable(context, class_file, class_id, derived))
        }
        DeriveDispatch::Bifoldable => {
            Some(foldable::check_derive_bifoldable(context, class_file, class_id, derived))
        }
        DeriveDispatch::Traversable => {
            Some(traversable::check_derive_traversable(context, class_file, class_id, derived))
        }
        DeriveDispatch::Bitraversable => {
            Some(traversable::check_derive_bitraversable(context, class_file, class_id, derived))
        }
        DeriveDispatch::Newtype => {
            newtype::check_derive_newtype_class(state, context, derived, arguments[1])?
        }
        DeriveDispatch::Generic => generic::check_derive_generic(
            state,
            context,
            class_file,
            class_id,
            derived,
            arguments[1],
        )?,
        DeriveDispatch::Unsupported => {
            unreachable!("invariant violated: unsupported dispatch has no derive arity")
        }
    };

    Ok(strategy)
}

fn check_derive_declaration<Q>(
    state: &mut CheckState,
    context: &CheckContext<Q>,
    item: CheckDeriveDeclaration,
) -> QueryResult<Option<(DeriveHeadResult, Option<clause_context::ClauseHead>)>>
where
    Q: ExternalQueries,
{
    let CheckDeriveDeclaration { derive_id, item_id, class_file, class_id, kind } = item;

    let (deriving, constraints, arguments, parameters) = match kind {
        lowering::DeriveItemKind::Declaration { newtype, constraints, arguments, via } => {
            let deriving = Deriving::new(*newtype, *via, arguments.len().saturating_sub(1));
            let arguments = arguments.iter().copied().map(application::Argument::Syntax);
            (deriving, &constraints[..], arguments.collect_vec(), None)
        }
        lowering::DeriveItemKind::Clause { type_id, newtype, via } => {
            if !*newtype && via.is_none() {
                let arguments =
                    derive_clause_arguments(state, context, class_file, class_id, *type_id)?;
                (Deriving::Native, &[][..], arguments, None)
            } else {
                let clause =
                    strategy_clause_arguments(state, context, class_file, class_id, *type_id)?;
                let deriving = Deriving::new(*newtype, *via, clause.position);
                let deriving = deriving.with_floating(clause.floating);
                (deriving, &[][..], clause.arguments, Some(clause.parameters))
            }
        }
    };

    let class_kind = toolkit::lookup_file_type(state, context, class_file, class_id)?;

    let expected_kinds = {
        let signature = signature::decompose_signature(
            state,
            context,
            class_kind,
            signature::DecomposeSignatureMode::Full,
        )?;
        signature.arguments().collect_vec()
    };

    let class_arity_matches = expected_kinds.len() == arguments.len();
    if !class_arity_matches {
        state.insert_error(DeriveErrorKind::DeriveInvalidArity {
            class_file,
            class_id,
            expected: expected_kinds.len(),
            actual: arguments.len(),
        });
    }

    let mut class_type = context.queries.intern_type(Type::Constructor(class_file, class_id));
    let mut class_kind = class_kind;
    let mut checked_arguments = Vec::with_capacity(arguments.len());

    for argument in arguments {
        (class_type, class_kind) = application::infer_application_kind(
            state,
            context,
            (class_type, class_kind),
            argument,
            application::Options::TYPES,
        )?;
        let (_, extracted_arguments) =
            toolkit::extract_type_application(state, context, class_type)?;
        if let Some(&checked_argument) = extracted_arguments.last() {
            checked_arguments.push(checked_argument);
        }
    }

    unification::subtype(state, context, class_kind, context.prim.constraint)?;

    let mut checked_constraints = Vec::with_capacity(constraints.len());
    for &constraint in constraints {
        let (constraint_type, _) =
            types::check_kind(state, context, constraint, context.prim.constraint)?;
        checked_constraints.push(constraint_type);
    }

    constraint::instances::validate_head(state, context, class_file, class_id, &checked_arguments)?;

    let strategy = match deriving {
        Deriving::Native => {
            let item = CheckKnownClassDerive {
                class_file,
                class_id,
                class_arity_matches,
                arguments: &checked_arguments,
            };
            check_known_class_derive(state, context, item)?
        }
        Deriving::Newtype => {
            newtype::check_derive_newtype(state, context, class_file, class_id, &checked_arguments)?
        }
        Deriving::Via { via, position, floating } => {
            let derive = via::DeriveVia {
                class_file,
                class_id,
                arguments: &checked_arguments,
                position,
                via,
                floating: &floating,
            };
            via::check_derive_via(state, context, derive)?
        }
    };

    if let Some(
        DeriveStrategy::NewtypeDeriveConstraint { delegate_constraint }
        | DeriveStrategy::ViaConstraint { delegate_constraint, .. },
    ) = strategy
        && checked_arguments.len() > 1
        && matches!(kind, lowering::DeriveItemKind::Clause { .. })
    {
        improve_from_delegate(state, context, delegate_constraint)?;
    }

    let instance = DerivedInstance {
        derive_id,
        resolution: (class_file, class_id),
        head: class_type,
        constraints: &checked_constraints,
    };
    let signature = register_derived_instance(state, context, instance)?;

    let Some(strategy) = strategy else { return Ok(None) };
    let clause = match strategy {
        DeriveStrategy::NewtypeDeriveConstraint { .. } | DeriveStrategy::ViaConstraint { .. } => {
            parameters
                .map(|parameters| clause_context::ClauseHead { instance: class_type, parameters })
        }
        _ => None,
    };

    let result = DeriveHeadResult {
        derive_id,
        item_id,
        signature,
        constraints: checked_constraints,
        class_file,
        class_id,
        arguments: checked_arguments,
        strategy,
    };
    Ok(Some((result, clause)))
}

pub struct DerivedInstance<'a> {
    pub derive_id: indexing::DeriveId,
    pub resolution: (FileId, TypeItemId),
    pub head: TypeId,
    pub constraints: &'a [TypeId],
}

pub fn register_derived_instance<Q>(
    state: &mut CheckState,
    context: &CheckContext<Q>,
    instance: DerivedInstance,
) -> QueryResult<TypeId>
where
    Q: ExternalQueries,
{
    let DerivedInstance { derive_id, resolution, head, constraints } = instance;

    let canonical = constraints
        .iter()
        .rfold(head, |inner, &constraint| context.intern_constrained(constraint, inner));
    let canonical = zonk::zonk(state, context, canonical)?;
    let signature = generalise::generalise_implicit(state, context, canonical)?;
    let matchable = toolkit::freshen_instance_signature(state, context, signature)?;

    let checked =
        constraint::instances::checked_instance(state, context, resolution, signature, matchable)?;
    state.checked.derived_instances.insert(derive_id, checked);
    Ok(signature)
}

fn derive_clause_arguments<Q>(
    state: &mut CheckState,
    context: &CheckContext<Q>,
    class_file: FileId,
    class_id: TypeItemId,
    type_id: TypeItemId,
) -> QueryResult<Vec<application::Argument>>
where
    Q: ExternalQueries,
{
    let derived_type = context.queries.intern_type(Type::Constructor(context.id, type_id));
    let derived_kind = toolkit::lookup_file_type(state, context, context.id, type_id)?;

    let dispatch = derive_dispatch(context, class_file, class_id);
    if !matches!(dispatch, DeriveDispatch::Generic | DeriveDispatch::Newtype) {
        return Ok(vec![application::Argument::Core(derived_type, derived_kind)]);
    }

    let variables = match context.lowered.tree.get_type_item_kind(type_id) {
        Some(lowering::TypeItemKind::Data { declaration: Some(declaration), .. }) => {
            &declaration.variables[..]
        }
        Some(lowering::TypeItemKind::Newtype { declaration: Some(declaration), .. }) => {
            &declaration.variables[..]
        }
        _ => &[],
    };

    let mut derived = (derived_type, derived_kind);
    for variable in variables {
        let name = state.names.fresh();
        if let Some(text) = &variable.name {
            let text = context.queries.intern_smol_str(SmolStr::clone(text));
            state.checked.names.insert(name, text);
        }
        let kind = state.fresh_unification(context.queries, context.prim.t);
        let variable = context.intern_rigid(name, state.depth, kind);
        derived = application::infer_application_kind(
            state,
            context,
            derived,
            application::Argument::Core(variable, kind),
            application::Options::TYPES,
        )?;
    }

    let wildcard_kind = state.fresh_unification(context.queries, context.prim.t);
    let wildcard_type = state.fresh_unification(context.queries, wildcard_kind);

    let (derived_type, derived_kind) = derived;
    Ok(vec![
        application::Argument::Core(derived_type, derived_kind),
        application::Argument::Core(wildcard_type, wildcard_kind),
    ])
}

fn improve_from_delegate<Q>(
    state: &mut CheckState,
    context: &CheckContext<Q>,
    delegate_constraint: TypeId,
) -> QueryResult<()>
where
    Q: ExternalQueries,
{
    let residuals = state.with_implication(|state| {
        state.push_wanted(delegate_constraint);
        state.solve_constraints(context)
    })?;
    for residual in residuals {
        state.checked.evidence.mark_error(residual.evidence.wanted);
    }
    Ok(())
}

struct StrategyClause {
    arguments: Vec<application::Argument>,
    position: usize,
    parameters: Vec<Name>,
    floating: Vec<(Name, TypeId)>,
}

fn strategy_clause_arguments<Q>(
    state: &mut CheckState,
    context: &CheckContext<Q>,
    class_file: FileId,
    class_id: TypeItemId,
    type_id: TypeItemId,
) -> QueryResult<StrategyClause>
where
    Q: ExternalQueries,
{
    let parameter_kinds = class_parameter_kinds(state, context, class_file, class_id)?;
    let position =
        determining_position(state, context, class_file, class_id, parameter_kinds.len())?;
    let arity = match parameter_kinds.get(position) {
        Some(&kind) => kind_arity(state, context, kind)?,
        None => 0,
    };

    let derived_type = context.queries.intern_type(Type::Constructor(context.id, type_id));
    let derived_kind = toolkit::lookup_file_type(state, context, context.id, type_id)?;
    let variables = declared_type_variables(context, type_id);
    let applied = variables.len().saturating_sub(arity);

    let mut derived = (derived_type, derived_kind);
    let mut parameters = Vec::new();
    let mut floating = Vec::new();
    for (index, variable) in variables.iter().enumerate() {
        let name = state.names.fresh();
        if let Some(text) = &variable.name {
            let text = context.queries.intern_smol_str(SmolStr::clone(text));
            state.checked.names.insert(name, text);
        }
        let kind = state.fresh_unification(context.queries, context.prim.t);
        state.bindings.bind_forall(variable.id, name, state.depth, kind);
        let rigid = context.intern_rigid(name, state.depth, kind);
        if index < applied {
            parameters.push(name);
            derived = application::infer_application_kind(
                state,
                context,
                derived,
                application::Argument::Core(rigid, kind),
                application::Options::TYPES,
            )?;
        } else {
            floating.push((name, rigid));
        }
    }

    let (derived_type, derived_kind) = derived;
    let arguments = (0..parameter_kinds.len())
        .map(|index| {
            if index == position {
                application::Argument::Core(derived_type, derived_kind)
            } else {
                let wildcard_kind = state.fresh_unification(context.queries, context.prim.t);
                let wildcard_type = state.fresh_unification(context.queries, wildcard_kind);
                application::Argument::Core(wildcard_type, wildcard_kind)
            }
        })
        .collect();

    Ok(StrategyClause { arguments, position, parameters, floating })
}

fn class_parameter_kinds<Q>(
    state: &mut CheckState,
    context: &CheckContext<Q>,
    class_file: FileId,
    class_id: TypeItemId,
) -> QueryResult<Vec<TypeId>>
where
    Q: ExternalQueries,
{
    let class_kind = toolkit::lookup_file_type(state, context, class_file, class_id)?;
    let signature = signature::decompose_signature(
        state,
        context,
        class_kind,
        signature::DecomposeSignatureMode::Full,
    )?;
    Ok(signature.arguments().collect_vec())
}

fn determining_position<Q>(
    state: &CheckState,
    context: &CheckContext<Q>,
    class_file: FileId,
    class_id: TypeItemId,
    count: usize,
) -> QueryResult<usize>
where
    Q: ExternalQueries,
{
    let dependencies = fd::get_functional_dependencies(state, context, class_file, class_id)?;
    let everything = fd::Positions::all(count);
    let determines_everything = |position: &usize| {
        let closure = fd::compute_closure(&dependencies, &[*position].into_iter().collect());
        everything.is_subset(&closure)
    };
    let last = count.saturating_sub(1);
    Ok((0..count).rev().find(determines_everything).unwrap_or(last))
}

fn kind_arity<Q>(
    state: &mut CheckState,
    context: &CheckContext<Q>,
    kind: TypeId,
) -> QueryResult<usize>
where
    Q: ExternalQueries,
{
    let signature = signature::decompose_signature(
        state,
        context,
        kind,
        signature::DecomposeSignatureMode::Full,
    )?;
    Ok(signature.arguments().count())
}

fn declared_type_variables<Q>(
    context: &CheckContext<Q>,
    type_id: TypeItemId,
) -> std::sync::Arc<[lowering::TypeVariableBinding]>
where
    Q: ExternalQueries,
{
    match context.lowered.tree.get_type_item_kind(type_id) {
        Some(lowering::TypeItemKind::Data { declaration: Some(declaration), .. }) => {
            std::sync::Arc::clone(&declaration.variables)
        }
        Some(lowering::TypeItemKind::Newtype { declaration: Some(declaration), .. }) => {
            std::sync::Arc::clone(&declaration.variables)
        }
        _ => std::sync::Arc::from([]),
    }
}
