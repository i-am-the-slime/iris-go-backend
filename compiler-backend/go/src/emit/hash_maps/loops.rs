//! The maps that a loop owns: a function that calls itself with a map it wrote takes the map a
//! caller hands it as a fold takes its seed, converted to a Go map where it enters the loop, and
//! writes it in place on every turn after.
//!
//! The conversion costs a write for every entry, once; a write to the tree allocates a node for
//! every level of it, on every turn that writes. A loop that turns about as often as the map has
//! entries, as one that walks a worklist of them and marks them visited does, repays the
//! conversion when one turn in `log2 n` writes. At the sizes where the two differ at all, a few
//! hundred entries, that is one turn in [`TURNS_PER_WRITE`]. Which turns run is not known, so
//! each call the function makes of itself counts as a turn, and one that hands itself a version
//! of the map that a map operation wrote as a write. A loop that writes on fewer of its turns, or
//! that only reads the map, keeps the tree it is handed, shared with the caller and copied
//! nowhere; so does a function that walks the tree itself, handing itself its subtrees.

use rustc_hash::{FxHashMap, FxHashSet};

use crate::graph::strongly_connected;
use crate::maps::MapOperation;
use crate::monomorphic::traversal::{reference_graph, visit};
use crate::monomorphic::{Expression, ExpressionKind, FunctionId, LocalId, Program};
use crate::monotype::MonotypeId;

/// One turn in how many must write the map for its conversion at the loop's entry to pay.
const TURNS_PER_WRITE: usize = 8;

/// The map parameters that their functions' loops own, and the functions that call each other.
#[derive(Default)]
pub(super) struct LoopOwners {
    owned: FxHashSet<(FunctionId, usize)>,
    /// The strongly connected component of the call graph each function is in, by function.
    components: Vec<usize>,
}

impl LoopOwners {
    /// The map parameters, by function and position, whose maps the function's loop owns: of a
    /// map type (`is_map`), handed back to the function by its calls of itself, written by enough
    /// of them.
    pub(super) fn of(
        program: &Program,
        operations: &FxHashMap<FunctionId, MapOperation>,
        is_map: impl Fn(MonotypeId) -> bool,
    ) -> LoopOwners {
        let owned = owned_by_loops(program, operations, is_map);
        if owned.is_empty() {
            return LoopOwners::default();
        }
        let mut components = vec![0; program.functions.len()];
        let references = reference_graph(&program.functions);
        for (component, members) in strongly_connected(&references).iter().enumerate() {
            for &member in members {
                components[member] = component;
            }
        }
        LoopOwners { owned, components }
    }

    /// Whether a call of `callee` from `caller` enters the loop that owns the map it hands to the
    /// parameter at `position`: a call from a function that the loop calls, its own branches
    /// included, is a turn of it, which the conversion would repeat.
    pub(super) fn enters(
        &self,
        caller: Option<FunctionId>,
        callee: FunctionId,
        position: usize,
    ) -> bool {
        let component = |id: FunctionId| self.components[id.0 as usize];
        self.owned.contains(&(callee, position))
            && caller.is_none_or(|caller| component(caller) != component(callee))
    }
}

fn owned_by_loops(
    program: &Program,
    operations: &FxHashMap<FunctionId, MapOperation>,
    is_map: impl Fn(MonotypeId) -> bool,
) -> FxHashSet<(FunctionId, usize)> {
    let mut owned = FxHashSet::default();
    for (index, function) in program.functions.iter().enumerate() {
        let id = FunctionId(index as u32);
        let maps: Vec<usize> = (0..function.parameters.len())
            .filter(|&position| is_map(function.parameters[position].monotype))
            .collect();
        if maps.is_empty() || operations.contains_key(&id) {
            continue;
        }
        // The locals bound to versions a map operation wrote, outer bindings before inner ones.
        let mut bound = FxHashSet::default();
        visit(&function.body, &mut |expression| {
            let ExpressionKind::Let { bindings, .. } = &expression.kind else { return };
            for binding in bindings {
                if written_version(operations, &bound, &binding.value) {
                    bound.insert(binding.local.id);
                }
            }
        });
        let written = |argument: &Expression| written_version(operations, &bound, argument);
        let mut turns = 0;
        let mut writes = vec![0; maps.len()];
        visit(&function.body, &mut |expression| {
            let ExpressionKind::Apply { function: callee, arguments } = &expression.kind else {
                return;
            };
            let itself = matches!(callee.kind, ExpressionKind::Function(callee) if callee == id);
            if !itself || arguments.len() != function.parameters.len() {
                return;
            }
            turns += 1;
            for (writes, &position) in writes.iter_mut().zip(&maps) {
                if written(&arguments[position]) {
                    *writes += 1;
                }
            }
        });
        for (&writes, &position) in writes.iter().zip(&maps) {
            if writes > 0 && writes * TURNS_PER_WRITE >= turns {
                owned.insert((id, position));
            }
        }
    }
    owned
}

/// Whether the argument is a version of a map that a map operation made, directly or through
/// the local it is bound to (`bound`, the locals bound to such versions).
fn written_version(
    operations: &FxHashMap<FunctionId, MapOperation>,
    bound: &FxHashSet<LocalId>,
    argument: &Expression,
) -> bool {
    match &argument.kind {
        ExpressionKind::Local(local) => bound.contains(local),
        ExpressionKind::Apply { function, .. } => match function.kind {
            ExpressionKind::Function(id) => operations.get(&id).is_some_and(|operation| {
                operation.map_position().is_some() && (!operation.reads() || operation.copies())
            }),
            _ => false,
        },
        _ => false,
    }
}
