use std::rc::Rc;

use building_types::QueryResult;
use rustc_hash::FxHashSet;

use crate::ExternalQueries;
use crate::context::CheckContext;
use crate::core::constraint::ConstraintInScope;
use crate::core::{ApplicationArgument, Name, Type, TypeId, toolkit, zonk};
use crate::error::{DeriveErrorKind, ErrorCrumb};
use crate::safety::safe_loop;
use crate::state::CheckState;

use super::{DeriveHeadResult, DeriveStrategy, head, tools};

pub struct ClauseHead {
    pub instance: TypeId,
    pub parameters: Vec<Name>,
}

struct PendingClause {
    position: usize,
    head: ClauseHead,
    inferred: InferredContext,
}

#[derive(PartialEq, Eq)]
enum InferredContext {
    Constraints(Vec<TypeId>),
    NotOnParameters(TypeId),
}

pub fn infer_clause_contexts<Q>(
    state: &mut CheckState,
    context: &CheckContext<Q>,
    derives: Vec<(DeriveHeadResult, Option<ClauseHead>)>,
) -> QueryResult<Vec<DeriveHeadResult>>
where
    Q: ExternalQueries,
{
    let mut results = Vec::with_capacity(derives.len());
    let mut clauses = Vec::new();
    for (position, (result, clause)) in derives.into_iter().enumerate() {
        if let Some(head) = clause {
            let inferred = InferredContext::Constraints(vec![]);
            clauses.push(PendingClause { position, head, inferred });
        }
        results.push(result);
    }

    safe_loop! {
        let mut changed = false;
        for clause in &mut clauses {
            let result = &mut results[clause.position];
            changed |= update_clause_context(state, context, result, clause)?;
        }
        if !changed {
            break;
        }
    }

    let mut rejected = FxHashSet::default();
    for clause in clauses {
        let InferredContext::NotOnParameters(constraint) = clause.inferred else { continue };
        let result = &results[clause.position];
        let via_type = match result.strategy {
            DeriveStrategy::ViaConstraint { via_type, .. } => Some(via_type),
            _ => None,
        };
        let instance = clause.head.instance;
        let error = DeriveErrorKind::CannotInferDerivedContext { instance, constraint, via_type };
        state.with_error_crumb(ErrorCrumb::DeriveDeclaration(result.item_id), |state| {
            state.insert_error(error);
        });
        rejected.insert(clause.position);
    }

    let results = results.into_iter().enumerate();
    let results = results.filter(|(position, _)| !rejected.contains(position));
    Ok(results.map(|(_, result)| result).collect())
}

fn update_clause_context<Q>(
    state: &mut CheckState,
    context: &CheckContext<Q>,
    result: &mut DeriveHeadResult,
    clause: &mut PendingClause,
) -> QueryResult<bool>
where
    Q: ExternalQueries,
{
    let crumb = ErrorCrumb::DeriveDeclaration(result.item_id);
    let inferred = state.with_error_crumb(crumb, |state| {
        infer_clause_context(state, context, result, &clause.head)
    })?;
    if inferred == clause.inferred {
        return Ok(false);
    }

    if let InferredContext::Constraints(constraints) = &inferred {
        let resolution = (result.class_file, result.class_id);
        let instance = head::DerivedInstance {
            derive_id: result.derive_id,
            resolution,
            head: clause.head.instance,
            constraints,
        };
        result.signature = head::register_derived_instance(state, context, instance)?;
        result.constraints = constraints.clone();
    }

    clause.inferred = inferred;
    Ok(true)
}

fn infer_clause_context<Q>(
    state: &mut CheckState,
    context: &CheckContext<Q>,
    result: &DeriveHeadResult,
    head: &ClauseHead,
) -> QueryResult<InferredContext>
where
    Q: ExternalQueries,
{
    let residuals = state.with_implication(|state| {
        push_derivation_goals(state, context, result)?;
        state.solve_constraints(context)
    })?;

    for residual in &residuals {
        state.checked.evidence.mark_error(residual.evidence.wanted);
    }

    let mut constraints = Vec::new();
    for residual in residuals {
        match classify_residual(state, context, &residual, &head.parameters)? {
            Residual::Unrelated => {}
            Residual::OnParameters(constraint) => {
                if !constraints.contains(&constraint) {
                    constraints.push(constraint);
                }
            }
            Residual::NotOnParameters(constraint) => {
                return Ok(InferredContext::NotOnParameters(constraint));
            }
        }
    }

    Ok(InferredContext::Constraints(constraints))
}

fn push_derivation_goals<Q>(
    state: &mut CheckState,
    context: &CheckContext<Q>,
    result: &DeriveHeadResult,
) -> QueryResult<()>
where
    Q: ExternalQueries,
{
    match result.strategy {
        DeriveStrategy::NewtypeDeriveConstraint { delegate_constraint } => {
            state.push_wanted(delegate_constraint);
        }
        DeriveStrategy::ViaConstraint { delegate_constraint, .. } => {
            state.push_wanted(delegate_constraint);
            tools::emit_superclass_constraints(
                state,
                context,
                result.class_file,
                result.class_id,
                &result.arguments,
            )?;
        }
        _ => {}
    }
    Ok(())
}

enum Residual {
    Unrelated,
    OnParameters(TypeId),
    NotOnParameters(TypeId),
}

fn classify_residual<Q>(
    state: &mut CheckState,
    context: &CheckContext<Q>,
    residual: &ConstraintInScope,
    parameters: &[Name],
) -> QueryResult<Residual>
where
    Q: ExternalQueries,
{
    let constraint = state.canonicals.type_id(context, residual.key.wanted);
    let constraint = zonk::zonk(state, context, constraint)?;

    let mut mentions_parameter = false;
    for &parameter in parameters {
        if toolkit::contains_rigid(state, context, constraint, parameter)? {
            mentions_parameter = true;
            break;
        }
    }
    if !mentions_parameter {
        return Ok(Residual::Unrelated);
    }

    let arguments = Rc::clone(&state.canonicals[residual.key.wanted].arguments);

    let mut on_parameters = true;
    for &argument in arguments.iter() {
        let ApplicationArgument::Type(argument) = argument else { continue };
        let argument = zonk::zonk(state, context, argument)?;
        let is_parameter = matches!(
            *context.lookup_type(argument),
            Type::Rigid(name, _, _) if parameters.contains(&name)
        );
        if !is_parameter {
            on_parameters = false;
            break;
        }
    }

    if on_parameters {
        Ok(Residual::OnParameters(constraint))
    } else {
        Ok(Residual::NotOnParameters(constraint))
    }
}
