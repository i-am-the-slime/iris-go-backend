//! Deriving via: an instance reuses the dictionary of the `via` type's instance.
//!
//! `derive (Semigroup) via (Additive Int)` on `newtype Score = Score Int` checks
//! `Semigroup (Additive Int)` and `Coercible (Additive Int) Score`, then reuses the
//! `Additive Int` dictionary as is. Coercions are free at runtime, so every backend
//! sees an ordinary delegating instance.

use building_types::QueryResult;
use files::FileId;
use indexing::TypeItemId;

use crate::ExternalQueries;
use crate::context::CheckContext;
use crate::core::walk::{self, TypeWalker};
use crate::core::{Name, Type, TypeId, toolkit, unification};
use crate::error::DeriveErrorKind;
use crate::source::types;
use crate::source::types::application::{self, Argument, Options};
use crate::state::CheckState;

use super::DeriveStrategy;

pub struct DeriveVia<'a> {
    pub class_file: FileId,
    pub class_id: TypeItemId,
    pub arguments: &'a [TypeId],
    /// Which of the class arguments is the derived type that `via` stands in for.
    pub position: usize,
    pub via: lowering::TypeId,
    /// Rigid variables of the derived type that the instance head leaves out.
    pub floating: &'a [(Name, TypeId)],
}

pub fn check_derive_via<Q>(
    state: &mut CheckState,
    context: &CheckContext<Q>,
    derive: DeriveVia,
) -> QueryResult<Option<DeriveStrategy>>
where
    Q: ExternalQueries,
{
    let DeriveVia { class_file, class_id, arguments, position, via, floating } = derive;
    let Some(&derived_type) = arguments.get(position) else { return Ok(None) };

    let derived_kind = types::elaborate_kind(state, context, derived_type)?;
    let Some(via_type) = check_via_kind(state, context, via, derived_kind)? else {
        return Ok(None);
    };

    for &(name, variable) in floating {
        if toolkit::contains_rigid(state, context, via_type, name)? {
            state.insert_error(DeriveErrorKind::DeriveViaFloatingTypeVariable {
                via_type,
                variable,
            });
            return Ok(None);
        }
    }

    let class = context.queries.intern_type(Type::Constructor(class_file, class_id));
    let class_kind = toolkit::lookup_file_type(state, context, class_file, class_id)?;
    let via_arguments = arguments
        .iter()
        .enumerate()
        .map(|(index, &argument)| if index == position { via_type } else { argument });
    let delegate_constraint = apply_constraint(state, context, (class, class_kind), via_arguments)?;

    let coerce = &context.prim_coerce;
    let (coerce_file, coercible_id) = (coerce.file_id, coerce.coercible);
    let coercible = context.queries.intern_type(Type::Constructor(coerce_file, coercible_id));
    let coercible_kind = toolkit::lookup_file_type(state, context, coerce_file, coercible_id)?;
    let coercible_constraint =
        apply_constraint(state, context, (coercible, coercible_kind), [via_type, derived_type])?;

    Ok(Some(DeriveStrategy::ViaConstraint { delegate_constraint, coercible_constraint, via_type }))
}

/// The via type must have the derived type's kind: `via (Additive Int)` for a `Type`,
/// `via (Compose Array Maybe)` for a `Type -> Type`.
fn check_via_kind<Q>(
    state: &mut CheckState,
    context: &CheckContext<Q>,
    via: lowering::TypeId,
    derived_kind: TypeId,
) -> QueryResult<Option<TypeId>>
where
    Q: ExternalQueries,
{
    let (via_type, via_kind) = types::infer_kind(state, context, via)?;
    let (via_type, via_kind) =
        types::instantiate_kind_applications(state, context, via_type, via_kind, derived_kind)?;
    if toolkit::contains_unknown(state, context, via_type)? {
        state.absorb_unknown(via_type);
        Ok(None)
    } else if contains_free_variable(state, context, via_type)? {
        // Lowering reported the variable that the instance head does not bind.
        Ok(None)
    } else if unification::subtype_quiet(state, context, via_kind, derived_kind)? {
        Ok(Some(via_type))
    } else {
        state.insert_error(DeriveErrorKind::DeriveViaKindMismatch {
            via_type,
            via_kind,
            derived_kind,
        });
        Ok(None)
    }
}

fn apply_constraint<Q>(
    state: &mut CheckState,
    context: &CheckContext<Q>,
    function: (TypeId, TypeId),
    arguments: impl IntoIterator<Item = TypeId>,
) -> QueryResult<TypeId>
where
    Q: ExternalQueries,
{
    let mut applied = function;
    for argument in arguments {
        let argument_kind = types::elaborate_kind(state, context, argument)?;
        applied = application::infer_application_kind(
            state,
            context,
            applied,
            Argument::Core(argument, argument_kind),
            Options::TYPES,
        )?;
    }
    Ok(applied.0)
}

fn contains_free_variable<Q>(
    state: &mut CheckState,
    context: &CheckContext<Q>,
    id: TypeId,
) -> QueryResult<bool>
where
    Q: ExternalQueries,
{
    struct ContainsFree {
        contains: bool,
    }

    impl TypeWalker for ContainsFree {
        fn visit<Q: ExternalQueries>(
            &mut self,
            _state: &mut CheckState,
            _context: &CheckContext<Q>,
            _id: TypeId,
            t: &Type,
        ) -> QueryResult<walk::WalkAction> {
            if let Type::Free(_) = t {
                self.contains = true;
                Ok(walk::WalkAction::Break)
            } else {
                Ok(walk::WalkAction::Continue)
            }
        }
    }

    let mut walker = ContainsFree { contains: false };
    walk::walk_type(state, context, id, &mut walker)?;
    Ok(walker.contains)
}
