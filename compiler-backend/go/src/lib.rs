//! Whole-program Go code generation from checked PureScript.
//!
//! The backend specializes the program from an entry point using the checker's
//! types and evidence, simplifies the resulting monomorphic tree, and renders it
//! as one Go package per PureScript module, the entry module's being `main`.

mod arity;
mod blocker;
mod call_sites;
mod context;
mod dictionary;
mod emit;
mod erasure;
mod error;
mod foreign;
mod go_traversal;
mod graph;
mod helper_lines;
mod lift;
mod maps;
mod merge;
mod modules;
mod monomorphic;
mod monotype;
mod naming;
mod numeric;
mod ownership;
mod passes;
mod primitives;
mod purity;
mod scheme;
mod set_folds;
mod simplify;
mod specialize;
mod suspension;
mod syntax;
mod tail_loops;
mod types;
mod unfold_loops;
mod work;

pub use emit::{KERNEL_FILE_SUFFIXES, is_kernel_file};
pub use error::{GoError, GoResult, UnsupportedState};
pub use foreign::{
    EmbedError, ForeignPackages, ForeignSource, LineCoverage, LineDirectives, embedded_files,
    foreign_declarations, foreign_files, foreign_forwarders, foreign_opacity, foreign_scalar_types,
    foreign_sized_fields, foreign_source, foreign_structs, recovers, uses_event_loop,
};
pub use passes::{Mode, pass_list};
pub use work::Work;

use crate::emit::hash_maps::explain::Explaining;
use crate::passes::{PassId, Plan};
use crate::specialize::Specializer;
use rustc_hash::{FxHashMap, FxHashSet};

pub struct GoProgram {
    /// Each Go source file, by its path relative to the output directory, in
    /// order of path.
    pub files: Vec<(String, String)>,
    pub functions: usize,
    /// Where the program behaves differently from the JavaScript backend's, and why.
    pub notes: Vec<String>,
}

pub fn compile_program(
    queries: &impl checking::ExternalQueries,
    entry_module: &str,
    entry_name: &str,
    foreign_packages: &ForeignPackages,
    module_path: &str,
    mode: Mode,
) -> GoResult<GoProgram> {
    stack::guarded(|| {
        let entry = (entry_module, entry_name);
        compile_program_on_stack(queries, entry, foreign_packages, module_path, mode)
    })
}

fn compile_program_on_stack(
    queries: &impl checking::ExternalQueries,
    (entry_module, entry_name): (&str, &str),
    foreign_packages: &ForeignPackages,
    module_path: &str,
    mode: Mode,
) -> GoResult<GoProgram> {
    let settings = passes::Settings::from_environment(mode).map_err(GoError::Settings)?;
    let plan = Plan::new(settings);
    let qualified = format!("{entry_module}.{entry_name}");
    let file_id = queries
        .module_file(entry_module)
        .ok_or_else(|| GoError::MissingEntry(qualified.clone()))?;

    let mut context = context::Context::new(queries);
    let modules = modules::Modules::collect(&mut context, file_id)?;
    reject_source_errors(queries, &modules)?;

    let indexed = queries.indexed(file_id)?;
    let (term, _) = indexed
        .items
        .iter_terms()
        .find(|(_, item)| item.name.as_deref() == Some(entry_name))
        .ok_or_else(|| GoError::MissingEntry(qualified.clone()))?;

    let substituted = types::Substituted::default();
    let mut specializer = Specializer::new(queries, foreign_packages, substituted);
    specializer.adopt_foreign_structs()?;
    specializer.adopt_native_foreigns()?;
    let entry = specializer.specialize_entry(file_id, term)?;
    if let Some(blockers) = specializer.blockers()? {
        return Err(GoError::Blocked(blockers));
    }
    let runtime_dictionary_notes = specializer.take_runtime_dictionary_notes();
    let erased_newtypes = std::mem::take(&mut specializer.context().erased_newtypes);
    let (functions, mut monotypes, mut next_local, thunk_parameters) = specializer.finish();
    monotypes.erased_newtypes = erased_newtypes;
    let mut program = monomorphic::Program { functions, entry };
    plan.run(PassId::SpreadRecords, &mut program, |program| {
        simplify::spread::spread_records(
            program,
            &mut monotypes,
            queries,
            foreign_packages,
            &mut next_local,
        )
    })
    .transpose()?;
    let writes = plan.writes();
    let coverage = foreign_packages.line_directives.as_ref().map(|directives| directives.coverage);
    // Without hash maps, as in a persistent program, every `Data.Map` stays a tree, so none of its
    // operations is kept for a Go map.
    let hash_operations = match plan.turned_off(PassId::HashMaps) {
        true => FxHashMap::default(),
        false => {
            let mut rejected = vec![];
            let explaining = plan.explaining().then_some(&mut rejected);
            let operations =
                maps::hash_operations(&program, &monotypes, &modules, &mut context, explaining);
            plan.explain(emit::hash_maps::explain::type_lines(&program, &monotypes, rejected));
            operations
        }
    };
    // A set's walks only read its tree in order, which tells nothing of how it is balanced, so
    // they are written after the maps whose trees the program takes apart itself were found.
    plan.run(PassId::SetFolds, &mut program, |program| {
        set_folds::walk_set_folds(program, &mut monotypes, &modules, &mut context, &mut next_local)
    });
    plan.run(PassId::MapUnfolds, &mut program, |program| {
        set_folds::walk_map_unfolds(
            program,
            &mut monotypes,
            &modules,
            &mut context,
            &mut next_local,
        )
    });
    plan.run(PassId::TailLoops, &mut program, |program| {
        tail_loops::loop_tail_recursions(
            program,
            &mut monotypes,
            &modules,
            &mut context,
            &mut next_local,
        )
    });
    plan.run(PassId::UnfoldLoops, &mut program, |program| {
        unfold_loops::loop_unfolds(program, &mut monotypes, &modules, &mut context, &mut next_local)
    });
    let mut kept = maps::KeptOperations::new(&program, &hash_operations);
    let tree_operations = maps::tree_operations(&program, &monotypes, &modules);
    let directives = foreign_packages.line_directives.as_ref();
    let keeping_lines = helper_lines::functions_keeping_their_lines(&program, directives, queries)?;
    let specialized = Specialized { program, next_local, thunk_parameters };
    let simplification = Simplification {
        plan: &plan,
        coverage,
        writes,
        modules: &modules,
        hash_operations,
        tree_operations,
        keeping_lines,
    };
    let (program, analysed) = simplification.simplify(specialized, &mut monotypes, &mut kept);
    let functions = program.functions.len();
    let inputs = emit::EmissionInputs {
        monotypes: &mut monotypes,
        queries,
        foreign_packages,
        modules: &modules,
        module_path,
        kept: &kept,
        plan: &plan,
        analysed,
    };
    let (files, notes) = emit::emit_program(program, inputs)?;
    let go_path = |path: &str| {
        let directives = foreign_packages.line_directives.as_ref()?;
        Some(std::path::Path::new(&directives.go_directory).join(path))
    };
    let files = files.into_iter().map(|file| {
        let path = go_path(&file.path);
        let (source, _) = file.file.render_at(path.as_deref(), coverage.unwrap_or_default());
        (file.path, source)
    });
    let mut files: Vec<(String, String)> = files.collect();
    files.sort();
    plan.write_stats()
        .map_err(|error| GoError::Settings(format!("IRIS_GO_PASS_STATS: {error}")))?;
    plan.write_explanation(|lines| {
        let module_name = |file| modules.index(file).map(|module| modules.name(module).to_string());
        emit::hash_maps::explain::render(lines, module_name, |file| queries.content(file).ok())
    })
    .map_err(|error| GoError::Settings(format!("IRIS_GO_EXPLAIN: {error}")))?;
    let notes = runtime_dictionary_notes.into_iter().chain(notes).collect();
    Ok(GoProgram { files, functions, notes })
}

struct Specialized {
    program: monomorphic::Program,
    next_local: u32,
    thunk_parameters: FxHashSet<monomorphic::LocalId>,
}

struct Simplification<'a> {
    plan: &'a Plan,
    coverage: Option<LineCoverage>,
    writes: ownership::Writes,
    modules: &'a modules::Modules,
    hash_operations: FxHashMap<monomorphic::FunctionId, maps::MapOperation>,
    tree_operations: FxHashSet<monomorphic::FunctionId>,
    /// The functions whose inlined code names its own lines, when every statement names one.
    keeping_lines: Option<FxHashSet<monomorphic::FunctionId>>,
}

impl Simplification<'_> {
    /// The simplified program, and what the maps' analysis found of it when it dropped no map
    /// operation: then emission takes the analysis as it is instead of making it again.
    fn simplify(
        &self,
        specialized: Specialized,
        monotypes: &mut monotype::Monotypes,
        kept: &mut maps::KeptOperations,
    ) -> (monomorphic::Program, Option<emit::Analysed>) {
        // The map operations stay calls through simplification wherever a Go map may do them.
        // The program is simplified once: an operation the maps' analysis then leaves to the tree
        // stays a call of the tree's function, which emission writes like any other.
        let calls_kept: FxHashSet<_> = self.hash_operations.keys().copied().collect();
        let simplified = self.simplify_and_merge(specialized, monotypes, &calls_kept, kept);
        if kept.is_empty() {
            return (simplified, None);
        }
        let operations = kept.find(&simplified, self.modules);
        let summaries = ownership::Summaries::analyse(&simplified, monotypes, &operations);
        let explaining = self.plan.explaining().then(|| Explaining::of(self.modules));
        let trees = FxHashSet::default();
        let analysis = emit::hash_maps::operations_used(
            &simplified,
            monotypes,
            &operations,
            &summaries,
            emit::hash_maps::Limits { trees: &trees },
            explaining.as_ref(),
        );
        let emit::hash_maps::Analysis { used, lines, decision } = analysis;
        if used.len() == operations.len() {
            return (simplified, Some(emit::Analysed { summaries, decision }));
        }
        // A web whose operations are no longer kept is the tree in every later look at the maps,
        // which does not see it: its line is this one's.
        let dropped = lines.into_iter().filter(|line| {
            let functions = &line.operation_functions;
            !functions.is_empty() && functions.iter().all(|function| !used.contains(function))
        });
        self.plan.explain(dropped.collect());
        kept.retain(&used);
        (simplified, None)
    }

    /// Simplifies the program and merges its identical functions, keeping the calls of the map
    /// operations that [`maps`] lets a Go map do.
    fn simplify_and_merge(
        &self,
        specialized: Specialized,
        monotypes: &mut monotype::Monotypes,
        calls_kept: &FxHashSet<monomorphic::FunctionId>,
        kept: &maps::KeptOperations,
    ) -> monomorphic::Program {
        let Specialized { program, next_local, thunk_parameters } = specialized;
        let evaluate_closed_scalars = self.plan.enabled(PassId::EvaluateClosedScalars);
        let fold_list_pipelines = self.plan.enabled(PassId::FoldListPipelines);
        let lift_closed_values = self.plan.enabled(PassId::LiftClosedValues);
        let specialize_calls = self.plan.enabled(PassId::SpecializeCalls);
        let settings = simplify::Settings {
            coverage: self.coverage,
            writes: self.writes,
            evaluate_closed_scalars,
            fold_list_pipelines,
            lift_closed_values,
            specialize_calls,
            keeping_lines: self.keeping_lines.clone(),
        };
        let program = self.plan.transform(PassId::Simplify, program, |program| {
            simplify::simplify(
                program,
                monotypes,
                next_local,
                thunk_parameters,
                settings,
                calls_kept,
                &self.tree_operations,
            )
        });
        let mut program = self.plan.transform(PassId::MergeFunctions, program, |program| {
            merge::merge_identical_functions(program, self.modules, monotypes, kept)
        });
        self.plan.run(PassId::AccumulateRecursions, &mut program, |program| {
            simplify::accumulators::accumulate_associative_recursions(program, monotypes)
        });
        program
    }
}

/// The module name a source file declares.
pub fn module_name(
    queries: &impl checking::ExternalQueries,
    file_id: files::FileId,
) -> Option<String> {
    let content = queries.content(file_id).ok()?;
    let (parsed, _) = queries.parsed(file_id).ok()?;
    parsed.module_name(&content).map(|name| name.to_string())
}

pub fn reachable_files(
    queries: &impl checking::ExternalQueries,
    entry: files::FileId,
) -> GoResult<Vec<files::FileId>> {
    let mut reached = FxHashSet::from_iter([entry]);
    let mut pending = vec![entry];
    while let Some(file) = pending.pop() {
        let indexed = queries.indexed(file)?;
        let imported = indexed.imports.values().filter_map(|import| import.name.as_deref());
        for imported in imported.filter_map(|name| queries.module_file(name)) {
            if reached.insert(imported) {
                pending.push(imported);
            }
        }
    }
    let mut reached = Vec::from_iter(reached);
    reached.sort_unstable();
    Ok(reached)
}

/// Specialization trusts the checker's types, so a module the checker rejected
/// would surface as a confusing representation error far from its cause.
fn reject_source_errors(
    queries: &impl checking::ExternalQueries,
    modules: &modules::Modules,
) -> GoResult<()> {
    let mut files = vec![];
    let mut module_names = vec![];
    for index in modules.indices() {
        let file = modules.file(index);
        if file == queries.prim_id() {
            continue;
        }
        if checking::has_frontend_errors(queries, file)? {
            files.push(file);
            module_names.push(modules.name(index).to_string());
        }
    }
    if files.is_empty() {
        return Ok(());
    }
    Err(GoError::SourceErrors { files, module_names })
}
