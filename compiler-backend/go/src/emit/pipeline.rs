use rayon::prelude::*;
use rustc_hash::{FxHashMap, FxHashSet};

use super::builders::Worker;
use super::declarations::await_fibers;
use super::hash_maps::explain::Explaining;
use super::headers::Effects;
use super::lines::SetAside;
use super::packages::{GoSourceFile, Packaging};
use super::reuse::Reused;
use super::{
    Emitter, IMPORTED_PACKAGES, aliases, appends, array_parameters, ascii_heads, blocks,
    branch_tests, buffers, builders, carried_maybes, cells, chunked_walks, chunks, code_points,
    composites, conditions, counted_appends, diverging, divisions, filled_objects, first_found,
    forwarders, fresh, fused_loops, groups, guards, hash_maps, headers, in_place, index_arrays,
    inlining, intervals, joins, justs_apart, known, lanes, lengths, lines, maybe, merging,
    narrow_fields, prefix_counts, probes, range_steps, ranges, references, reserved_appends,
    returned_justs, reuse, scalars, scratch_keys, shorthands, singletons, sized_foreign_calls,
    stacks, streams, string_comparisons, string_walks, unbuilt_ranges, unpacked, unreached,
    unreferenced, updates, upsert, vector, wide_parameters, wrappers,
};
use crate::arity::Arities;
use crate::error::GoResult;
use crate::foreign::{ForeignPackages, GoFunction, LineCoverage};
use crate::maps::KeptOperations;
use crate::modules::{ModuleIndex, Modules};
use crate::monomorphic::{FunctionId, Program};
use crate::monotype::{DataType, Monotypes};
use crate::ownership::Summaries;
use crate::passes::{PassId, Plan};
use crate::syntax::{DeclarationNames, GoDeclaration, GoPackage};

pub struct EmissionInputs<'a, Q> {
    pub monotypes: &'a mut Monotypes,
    pub queries: &'a Q,
    pub foreign_packages: &'a ForeignPackages,
    pub modules: &'a Modules,
    pub module_path: &'a str,
    pub kept: &'a KeptOperations,
    pub plan: &'a Plan,
    pub(crate) analysed: Option<Analysed>,
}

/// The ownership summaries of the simplified program and the maps' decision for it, as
/// simplification made them, which hold for emission while no map operation was dropped.
pub(crate) struct Analysed {
    pub(crate) summaries: Summaries,
    pub(crate) decision: Option<hash_maps::Decision>,
}

pub fn emit_program<Q>(
    program: Program,
    mut inputs: EmissionInputs<'_, Q>,
) -> GoResult<(Vec<GoSourceFile>, Vec<String>)>
where
    Q: checking::ExternalQueries,
{
    let plan = inputs.plan;
    let lowered = inputs.lower(program)?;
    let (reused, copied_by_containers) = inputs.reuse_cells(&lowered)?;
    let program = &reused.program;
    let mut emitter = Emitter::new(
        program,
        inputs.monotypes,
        inputs.queries,
        inputs.foreign_packages,
        lowered.arities,
    );
    emitter.copied_by_containers = copied_by_containers;
    emitter.materialized = reused.materialized;
    emitter.candidates = reused.candidates;
    emitter.writes = plan.writes();
    emitter.summaries = lowered.summaries;
    emitter.prepare()?;
    let mut declarations = emitter.declarations()?;
    let mut lines_aside = emitter.await_fibers_and_set_lines_aside(plan, &mut declarations);
    emitter.simplify_statements(plan, &mut declarations, &mut lines_aside);
    emitter.keep_cells_in_locals(plan, &mut declarations);
    let effects = std::mem::take(&mut emitter.effects);
    let pure_helpers = headers::keeping_helpers(&mut emitter.type_declarations, &effects);
    prove_bounds(plan, &mut declarations, &effects, &pure_helpers);
    emitter.hoist_and_allocate(plan, &mut declarations, &mut lines_aside);
    emitter.finish_statements(plan, &mut declarations)?;
    if let Some(aside) = lines_aside {
        plan.run(PassId::RestoreLines, &mut declarations, |declarations| {
            lines::restore(declarations, aside)
        });
    }
    let mut homes = emitter.module_homes(inputs.modules);
    let all = emitter.complete_declarations(plan, declarations, &effects, &pure_helpers)?;
    let all = emitter.place_in_modules(all, &mut homes, inputs.modules)?;
    let mut files = emitter.split_into_packages(all, inputs.modules, inputs.module_path)?;
    vector::attach_kernels(&mut files, &emitter.vector_kernels);
    if plan.any_census() {
        report_any_census(&files);
    }
    Ok((files, emitter.notes))
}

struct Lowered {
    program: Program,
    summaries: Summaries,
    arities: Arities,
}

impl<Q> EmissionInputs<'_, Q>
where
    Q: checking::ExternalQueries,
{
    fn lower(&mut self, mut program: Program) -> GoResult<Lowered> {
        let plan = self.plan;
        let mut summaries = Summaries::default();
        if plan.writes().in_place() {
            let operations = self.kept.find(&program, self.modules);
            let (analysed, decision) = match self.analysed.take() {
                Some(Analysed { summaries, decision }) => (summaries, decision),
                None => (Summaries::analyse(&program, self.monotypes, &operations), None),
            };
            summaries = analysed;
            let explaining = plan.explaining().then(|| Explaining::of(self.modules));
            let trees = self.kept.find_dropped(&program, self.modules);
            let limits = hash_maps::Limits { trees: &trees };
            let lines = plan.run(PassId::HashMaps, &mut program, |program| {
                let explaining = explaining.as_ref();
                hash_maps::choose_hash_maps(
                    program,
                    self.monotypes,
                    &operations,
                    &summaries,
                    limits,
                    explaining,
                    decision,
                )
            });
            plan.explain(lines.unwrap_or_default());
            plan.run(PassId::StreamLists, &mut program, |program| {
                let mut context = crate::context::Context::new(self.queries);
                streams::stream_lists(program, self.monotypes, self.modules, &mut context)
            });
            plan.run(PassId::StacksNewestLast, &mut program, |program| {
                stacks::keep_stacks_newest_last(program, self.monotypes)
            });
        }
        let arities = crate::arity::choose(&program, self.monotypes);
        Ok(Lowered { program, summaries, arities })
    }

    fn reuse_cells(&mut self, lowered: &Lowered) -> GoResult<(Reused, FxHashSet<DataType>)> {
        let plan = self.plan;
        let program = &lowered.program;
        let arities = lowered.arities.clone();
        let mut probe =
            Emitter::new(program, self.monotypes, self.queries, self.foreign_packages, arities);
        probe.copied_by_containers = probe.data_copied_by_containers()?;
        let reused = match plan.enabled(PassId::ReuseCells) {
            true => {
                let reused = reuse::reuse_cells(program, &mut probe);
                plan.record(PassId::ReuseCells, || reused.program.functions != program.functions);
                reused
            }
            false => Reused {
                program: Program { functions: program.functions.clone(), entry: program.entry },
                materialized: FxHashSet::default(),
                candidates: FxHashSet::default(),
            },
        };
        Ok((reused, probe.copied_by_containers))
    }
}

impl<Q> Emitter<'_, '_, '_, Q>
where
    Q: checking::ExternalQueries,
{
    fn prepare(&mut self) -> GoResult<()> {
        self.typed_slots = self.find_typed_slots(self.program)?;
        if self.writes.in_place() {
            self.ownership = crate::ownership::Ownership::analyse(self.program, self.monotypes);
        }
        self.vector_kernels = vector::Kernels::new(self.program);
        self.assign_function_names();
        let groups = groups::tail_call_groups(self.program, self.monotypes, &self.lazy_constants);
        self.name_tail_groups(groups);
        Ok(())
    }

    fn declarations(&mut self) -> GoResult<Vec<GoDeclaration>> {
        let program = self.program;
        let entry_origin = program.function(program.entry).origin;
        let mut declarations = vec![];
        for index in 0..program.functions.len() {
            let id = FunctionId(index as u32);
            let emitted = self.function(id)?;
            self.note_homes(&emitted, program.function(id).origin);
            declarations.extend(emitted);
        }
        self.pending_variants(&mut declarations)?;
        let main = self.main()?;
        self.note_homes(main.as_slice(), entry_origin);
        declarations.extend(main);
        self.pending_variants(&mut declarations)?;
        self.delegate_to_writers(&mut declarations);
        // First, so that a top-level value that reads one finds it registered.
        let registrations = self.foreign_data_registrations()?;
        declarations.splice(0..0, registrations);
        let unused = self.unused_tail_group_entries();
        if !unused.is_empty() {
            declarations
                .retain(|declaration| declaration.name().is_none_or(|name| !unused.contains(name)));
        }
        Ok(declarations)
    }

    fn await_fibers_and_set_lines_aside(
        &mut self,
        plan: &Plan,
        declarations: &mut [GoDeclaration],
    ) -> Option<SetAside> {
        let every_line = self
            .foreign_packages
            .line_directives
            .as_ref()
            .is_some_and(|directives| directives.coverage == LineCoverage::Every);
        if self.imports.contains(GoPackage::Aff.path())
            || self.foreign_packages.imports_event_loop(&self.imports)
        {
            let await_ = GoFunction { package: GoPackage::EventLoop, name: "Await" };
            let await_ = self.performing(await_);
            plan.run(PassId::AwaitFibers, declarations, |declarations| {
                await_fibers(declarations, await_, every_line)
            });
        }
        let set_aside = || plan.run(PassId::SetLinesAside, declarations, lines::set_aside);
        every_line.then(set_aside).flatten()
    }

    fn simplify_statements(
        &mut self,
        plan: &Plan,
        declarations: &mut Vec<GoDeclaration>,
        lines_aside: &mut Option<SetAside>,
    ) {
        let structs = scalars::structs_of(&self.type_declarations);
        let boxed_justs = self.boxed_justs();
        let mut run = |id, pass: &dyn Fn(&mut Vec<GoDeclaration>)| plan.run(id, declarations, pass);
        run(PassId::InlineWrappers, &|d| wrappers::inline_wrappers(d));
        run(PassId::DropKnownTests, &|d| known::drop_known_tests(d));
        run(PassId::DropClipsOfFreshSlices, &|d| fresh::drop_clips_of_fresh_slices(d));
        run(PassId::PresizeFilledObjects, &|d| filled_objects::presize_filled_objects(d));
        run(PassId::PromoteReferences, &|d| references::promote_references(d));
        run(PassId::TakeCompositesApart, &|d| composites::take_composites_apart(d));
        run(PassId::AssignConditions, &|d| {
            conditions::assign_conditions(d, conditions::Arms::Literal)
        });
        run(PassId::RunChosenSingletons, &|d| singletons::run_bodies_of_chosen_singletons(d));
        run(PassId::SubstituteAliases, &|d| aliases::substitute_aliases(d));
        run(PassId::UpdateInPlace, &|d| updates::update_in_place(d));
        run(PassId::SplitStructLocals, &|d| scalars::split_struct_locals(d, &structs));
        let global_names = &self.global_names;
        let taken = |name: &str| global_names.contains(name) || IMPORTED_PACKAGES.contains(&name);
        let apart = plan.run(PassId::ReturnJustsApart, declarations, |declarations| {
            justs_apart::return_justs_apart(declarations, &boxed_justs, &taken)
        });
        self.adopt_workers(apart.unwrap_or_default(), lines_aside);
        let mut run = |id, pass: &dyn Fn(&mut Vec<GoDeclaration>)| plan.run(id, declarations, pass);
        run(PassId::CarryMaybesApart, &|d| carried_maybes::carry_maybes_apart(d, &boxed_justs));
        run(PassId::BuildReturnedJustsOutsideLoops, &|d| {
            returned_justs::build_returned_justs_outside_loops(d, &boxed_justs)
        });
        run(PassId::SubstituteAliases, &|d| aliases::substitute_aliases(d));
        run(PassId::InlineCalledCellLoops, &|d| inlining::inline_called_cell_loops(d, &structs));
        run(PassId::InlineCellConstructors, &|d| inlining::inline_cell_constructors(d));
        run(PassId::ForwardConstructedFields, &|d| cells::forward_constructed_fields(d));
        run(PassId::SubstituteAliases, &|d| aliases::substitute_aliases(d));
        run(PassId::UpdateStructsInPlace, &|d| in_place::update_structs_in_place(d, &structs));
        run(PassId::PromoteReferences, &|d| references::promote_references(d));
        run(PassId::FuseFilledArrayLoops, &|d| fused_loops::fuse_filled_array_loops(d));
    }

    fn keep_cells_in_locals(&self, plan: &Plan, declarations: &mut [GoDeclaration]) {
        let helpers: FxHashSet<String> = self.support_functions.values().cloned().collect();
        let type_declarations = self.type_declarations.iter();
        let constructors = type_declarations.filter_map(|declaration| match declaration {
            GoDeclaration::Function { name, .. } => Some(name.clone()),
            _ => None,
        });
        let safe_callees: FxHashSet<String> = helpers.iter().cloned().chain(constructors).collect();
        let never_recovering = self.foreign_packages.packages_that_never_recover();
        let mut run = |id, pass: &dyn Fn(&mut [GoDeclaration])| plan.run(id, declarations, pass);
        run(PassId::PromoteArrayParameters, &|d| {
            array_parameters::promote_array_parameters(d, &safe_callees)
        });
        run(PassId::KeepParameterCells, &|d| {
            cells::keep_parameter_cells_in_locals(d, &helpers, &self.effects, &never_recovering)
        });
        run(PassId::JoinSharedUpdates, &|d| joins::join_shared_updates(d));
        run(PassId::ReadElementsInPlace, &|d| ranges::read_elements_in_place(d));
    }

    fn hoist_and_allocate(
        &mut self,
        plan: &Plan,
        declarations: &mut Vec<GoDeclaration>,
        lines_aside: &mut Option<SetAside>,
    ) {
        plan.run(PassId::ReadCodePointsOnce, declarations, |declarations| {
            code_points::read_code_points_once(declarations)
        });
        plan.run(PassId::CountLengthsUpToComparisons, declarations, |declarations| {
            lengths::count_lengths_up_to_comparisons(declarations)
        });
        plan.run(PassId::CountAsciiPrefixesInPlace, declarations, |declarations| {
            prefix_counts::count_ascii_prefixes_in_place(declarations)
        });
        let names = declarations.par_iter_mut().map(GoDeclaration::declared_names);
        let mut names: Vec<DeclarationNames> = names.collect();
        self.walk_strings_by_offset(plan, declarations, &mut names, lines_aside);
        let global_names = &self.global_names;
        let taken = |name: &str| global_names.contains(name) || IMPORTED_PACKAGES.contains(&name);
        if self.imports.contains(GoPackage::Direct.path()) {
            self.imports.insert(GoPackage::Prim.path().into());
        }
        plan.run(PassId::HoistLoopInvariantLengths, declarations, |declarations| {
            lengths::hoist_loop_invariant_lengths(declarations, &mut names, &taken)
        });
        plan.run(PassId::ReadAsciiHeads, declarations, |declarations| {
            ascii_heads::read_ascii_heads(declarations, &mut names, &taken)
        });
        let chunked = plan.run(PassId::AllocateLinkedCellsInChunks, declarations, |declarations| {
            chunks::allocate_linked_cells_in_chunks(declarations, &mut names, &taken)
        });
        let workers = plan.run(PassId::AllocateBuiltCellsInChunks, declarations, |declarations| {
            builders::allocate_built_cells_in_chunks(
                declarations,
                &self.type_declarations,
                &mut names,
                &taken,
            )
        });
        let workers = workers.unwrap_or_default();
        if chunked == Some(true) || !workers.is_empty() {
            self.imports.insert(GoPackage::Alloc.path().into());
        }
        plan.run(PassId::AllocateNestedCellsTogether, declarations, |declarations| {
            blocks::allocate_nested_cells_together(declarations, &mut names, &taken)
        });
        self.adopt_workers(workers, lines_aside);
    }

    fn walk_strings_by_offset(
        &mut self,
        plan: &Plan,
        declarations: &mut Vec<GoDeclaration>,
        names: &mut Vec<DeclarationNames>,
        lines_aside: &mut Option<SetAside>,
    ) {
        let global_names = &self.global_names;
        let taken = |name: &str| global_names.contains(name) || IMPORTED_PACKAGES.contains(&name);
        let walkers = plan.run(PassId::WalkStringsByOffset, declarations, |declarations| {
            string_walks::walk_strings_by_offset(declarations, names, &taken)
        });
        self.adopt_workers(walkers.unwrap_or_default(), lines_aside);
    }

    fn adopt_workers(&mut self, workers: Vec<Worker>, lines_aside: &mut Option<SetAside>) {
        for worker in workers {
            if let Some(aside) = lines_aside {
                aside.share(&worker.builder, &worker.name);
            }
            if let Some(&home) = self.homes.get(&worker.builder) {
                self.homes.insert(worker.name.clone(), home);
            }
            self.global_names.insert(worker.name);
        }
    }

    fn finish_statements(
        &mut self,
        plan: &Plan,
        declarations: &mut Vec<GoDeclaration>,
    ) -> GoResult<()> {
        let char_nothings = self.char_nothings();
        let global_names = &self.global_names;
        let global = |name: &str| global_names.contains(name) || IMPORTED_PACKAGES.contains(&name);
        let forwarders = forwarders::Forwarders::new(self.foreign_packages);
        let mut run = |id, pass: &dyn Fn(&mut Vec<GoDeclaration>)| plan.run(id, declarations, pass);
        run(PassId::EndBlocksAtDivergence, &|d| diverging::end_blocks_at_divergence(d));
        run(PassId::SubstituteAliases, &|d| aliases::substitute_aliases(d));
        run(PassId::JoinRepeatedTests, &|d| merging::join_repeated_tests(d));
        run(PassId::JoinIdenticalCases, &|d| merging::join_identical_cases(d));
        run(PassId::AssignConditions, &|d| {
            conditions::assign_conditions(d, conditions::Arms::Valued)
        });
        run(PassId::CompareCharsWhole, &|d| maybe::compare_chars_whole(d, &char_nothings));
        run(PassId::TestInEachBranch, &|d| branch_tests::test_in_each_branch(d));
        run(PassId::LookUpAndWriteOnce, &|d| upsert::look_up_and_write_once(d, &global));
        run(PassId::ProbeOnce, &|d| probes::probe_once(d, &global));
        run(PassId::CompareStringsOnce, &|d| string_comparisons::compare_strings_once(d, &global));
        run(PassId::CountInsteadOfListingIndices, &|d| {
            index_arrays::count_instead_of_listing_indices(d)
        });
        run(PassId::BuildLookedUpKeysInScratch, &|d| {
            scratch_keys::build_looked_up_keys_in_scratch(d, &global)
        });
        let buffered =
            plan.run(PassId::BuildCarriedStringsInBuffers, declarations, |declarations| {
                buffers::build_carried_strings_in_buffers(declarations, &global)
            });
        if buffered == Some(true) {
            self.imports.insert(GoPackage::Prim.path().into());
        }
        let branched = plan.run(PassId::AppendBranchValues, declarations, |declarations| {
            buffers::append_branch_values(declarations)
        });
        if branched == Some(true) {
            self.imports.insert(GoPackage::Prim.path().into());
        }
        let mut run = |id, pass: &dyn Fn(&mut Vec<GoDeclaration>)| plan.run(id, declarations, pass);
        run(PassId::CallForwarded, &|d| forwarders.call_forwarded(d));
        run(PassId::DropUnreferencedDefinitions, &|d| {
            unreferenced::drop_unreferenced_definitions(d)
        });
        plan.run(PassId::CountUnbuiltRanges, declarations, |declarations| {
            let support = &mut self.type_declarations;
            unbuilt_ranges::count_unbuilt_ranges(declarations, support, &global)
        });
        plan.run(PassId::ReturnFailuresApart, declarations, |declarations| {
            self.return_failures_apart(declarations)
        })
        .transpose()?;
        // A `Right` whose value nothing reads becomes only its failure, `err = EFailure{}`, so
        // the local its value was built in can be left without a reference.
        plan.run(PassId::DropUnreferencedDefinitions, declarations, |declarations| {
            unreferenced::drop_unreferenced_definitions(declarations)
        });
        plan.run(PassId::TestBoundsUnsigned, declarations, |declarations| {
            conditions::test_bounds_unsigned(declarations)
        });
        let structs = scalars::structs_of(&self.type_declarations);
        let filled = plan.run(PassId::FillCountedAppends, declarations, |declarations| {
            counted_appends::fill_counted_appends(declarations, &structs)
        });
        let reserved = plan.run(PassId::ReserveCountedAppends, declarations, |declarations| {
            reserved_appends::reserve_counted_appends(declarations, &structs)
        });
        let appended = plan.run(PassId::WriteAppendsByIndex, declarations, |declarations| {
            appends::write_appends_in_loops_by_index(declarations)
        });
        if [appended, filled, reserved].contains(&Some(true)) {
            self.imports.insert(GoPackage::Slices.path().into());
        }
        plan.run(PassId::StopAtFirstFound, declarations, first_found::stop_at_first_found);
        plan.run(PassId::WalkIndicesInChunks, declarations, |declarations| {
            chunked_walks::walk_indices_in_chunks(declarations, &structs)
        });
        plan.run(PassId::AddInLanes, declarations, |declarations| {
            lanes::add_in_lanes(declarations, &self.array_ranges)
        });
        plan.run(PassId::CountRangesOnce, declarations, |declarations| {
            range_steps::count_ranges_once(declarations)
        });
        let read_only = plan.run(PassId::PassWideStructsByPointer, declarations, |declarations| {
            wide_parameters::pass_wide_structs_by_pointer(
                declarations,
                &mut self.type_declarations,
                &structs,
            )
        });
        plan.run(PassId::PointAtWideElements, declarations, |declarations| {
            let read_only = read_only.unwrap_or_default();
            ranges::point_at_wide_elements(declarations, &structs, &read_only)
        });
        // Last, so that every pass before reads the constructions' fields in their literals.
        plan.run(PassId::CallConstructorFunctions, declarations, |declarations| {
            self.call_constructor_functions(declarations)
        })
        .unwrap_or(Ok(()))
    }

    fn module_homes(&mut self, modules: &Modules) -> FxHashMap<String, ModuleIndex> {
        std::mem::take(&mut self.homes)
            .into_iter()
            .filter_map(|(name, file)| Some((name, modules.index(file)?)))
            .collect()
    }

    fn complete_declarations(
        &mut self,
        plan: &Plan,
        mut declarations: Vec<GoDeclaration>,
        effects: &Effects,
        pure_helpers: &FxHashSet<String>,
    ) -> GoResult<Vec<GoDeclaration>> {
        let spans = std::mem::take(&mut self.spans);
        plan.run(PassId::AttributeSpans, &mut declarations, |declarations| {
            lines::attribute_spans(declarations, spans)
        });
        if plan.enabled(PassId::SettleTypes) {
            self.settle_array_boxes()?;
            self.settle_round_trips(&mut declarations);
            self.spell_out_generic_alias_arguments();
        }
        let mut all = std::mem::take(&mut self.type_declarations);
        all.extend(declarations);
        plan.run(
            PassId::DropUnreachedDeclarations,
            &mut all,
            unreached::drop_unreached_declarations,
        );
        let data_structs: FxHashSet<String> = self
            .data_layouts
            .values()
            .filter(|layout| layout.maybe.is_none())
            .map(|layout| layout.name.clone())
            .collect();
        plan.run(PassId::NarrowIntFields, &mut all, |all| {
            narrow_fields::narrow_int_fields(all, &data_structs, effects, pure_helpers)
        });
        sized_foreign_calls::convert_sized_foreign_calls(&mut all, self.monotypes);
        Ok(all)
    }

    fn place_in_modules(
        &mut self,
        all: Vec<GoDeclaration>,
        homes: &mut FxHashMap<String, ModuleIndex>,
        modules: &Modules,
    ) -> GoResult<Vec<(GoDeclaration, Option<ModuleIndex>)>> {
        let declared = all.iter().flat_map(|declaration| match declaration {
            GoDeclaration::Constants { names, .. } => names.clone(),
            declaration => declaration.name().map(str::to_string).into_iter().collect(),
        });
        let declared: FxHashSet<String> = declared.collect();
        let record_homes = self.spell_pending(modules, &declared)?;
        for (name, file) in record_homes {
            if let Some(home) = modules.index(file) {
                homes.entry(name).or_insert(home);
            }
        }
        let home = |declaration: &GoDeclaration| {
            let name = match declaration {
                GoDeclaration::Constants { names, .. } => names.first().map(String::as_str),
                declaration => declaration.name(),
            };
            name.and_then(|name| homes.get(name)).copied()
        };
        let placed = all.into_iter().map(|declaration| {
            let home = home(&declaration);
            (declaration, home)
        });
        Ok(placed.collect())
    }

    fn split_into_packages(
        &self,
        all: Vec<(GoDeclaration, Option<ModuleIndex>)>,
        modules: &Modules,
        module_path: &str,
    ) -> GoResult<Vec<GoSourceFile>> {
        let typed_records: Vec<Option<String>> = self
            .typed_records
            .iter()
            .map(|monotype| self.record_names.get(monotype).cloned())
            .collect();
        let packaging = Packaging {
            modules,
            module_path,
            spellings: &self.spellings,
            imports: &self.imports,
            typed_records: &typed_records,
        };
        packaging.split(all)
    }
}

fn prove_bounds(
    plan: &Plan,
    declarations: &mut [GoDeclaration],
    effects: &Effects,
    pure_helpers: &FxHashSet<String>,
) {
    let mut run = |id, pass: &dyn Fn(&mut [GoDeclaration])| plan.run(id, declarations, pass);
    run(PassId::TestPackedTags, &|d| unpacked::test_packed_tags_by_their_tests(d));
    run(PassId::ReadHeadersOnce, &|d| headers::read_headers_once(d, effects, pure_helpers));
    run(PassId::GuardAccessesTogether, &|d| {
        guards::guard_accesses_together(d, effects, pure_helpers)
    });
    run(PassId::ProveBounds, &|d| intervals::prove_bounds(d, effects, pure_helpers));
    run(PassId::ReduceConstantDivisions, &|d| divisions::reduce_constant_divisions(d));
    run(PassId::UseShorthands, &|d| shorthands::use_shorthands(d));
}

fn report_any_census(files: &[GoSourceFile]) {
    let mut census = crate::erasure::Census::default();
    let mut textual = 0;
    for file in files {
        let (source, file_census) = file.file.render_with_census();
        census.absorb(file_census);
        let identifier = |character: char| character.is_alphanumeric() || character == '_';
        textual += source
            .match_indices("any")
            .filter(|&(at, _)| {
                !source[..at].chars().next_back().is_some_and(identifier)
                    && !source[at + 3..].chars().next().is_some_and(identifier)
            })
            .count();
    }
    eprint!("{census}");
    eprintln!("  ({textual} `any` in the source text)");
    for (erasure, count) in census.rows() {
        eprintln!("any-cause {} {count}", erasure.name());
    }
}

/// The record fields to spread into slots of their own, by declaration: of those every instance
/// the program builds or matches offers (`None` where one offers none), the ones whose spreading
/// makes the struct of every such instance smaller ([`Emitter::records_worth_spreading`]). Every
/// instance of a declaration spreads the same fields, so that an `unsafeCoerce` between two of
/// them, as `liftF` makes from a functor at its result type to one at `Val`, meets the same
/// fields in both.
pub(crate) fn records_worth_spreading<Q>(
    program: &Program,
    monotypes: &mut Monotypes,
    queries: &Q,
    foreign_packages: &ForeignPackages,
    instances: crate::simplify::spread::Offers,
) -> GoResult<Vec<(Declaration, Vec<Vec<bool>>)>>
where
    Q: checking::ExternalQueries,
{
    let mut probe = Emitter::new(program, monotypes, queries, foreign_packages, Arities::default());
    probe.copied_by_containers = probe.data_copied_by_containers()?;
    // A layout that erases arguments converts to and from the declaration's typed ones field by
    // field, so a declaration any of whose types erases keeps its records whole in all of them.
    let mut refused: FxHashSet<Declaration> = FxHashSet::default();
    let ids: Vec<_> = probe.monotypes.ids().collect();
    for id in ids {
        if let crate::monotype::Monotype::Data(data) | crate::monotype::Monotype::Recursive(data) =
            probe.monotypes.get(id).clone()
            && probe.erases_arguments(&data)?
        {
            refused.insert((data.file_id, data.item));
        }
    }
    let mut chosen: Vec<(Declaration, Vec<Vec<bool>>)> = vec![];
    for (data, offered) in instances {
        let declaration = (data.file_id, data.item);
        if refused.contains(&declaration) {
            continue;
        }
        let worth = match offered {
            Some(offered) => probe.records_worth_spreading(&data, offered)?,
            None => None,
        };
        let Some(worth) = worth else {
            refused.insert(declaration);
            continue;
        };
        match chosen.iter_mut().find(|(other, _)| *other == declaration) {
            Some((_, spread)) => {
                for (spread, worth) in spread.iter_mut().flatten().zip(worth.iter().flatten()) {
                    *spread &= *worth;
                }
            }
            None => chosen.push((declaration, worth)),
        }
    }
    chosen.retain(|(declaration, spread)| {
        !refused.contains(declaration) && spread.iter().flatten().any(|&spread| spread)
    });
    Ok(chosen)
}

/// A data type's declaration: its module's file and its item there.
pub(crate) type Declaration = (files::FileId, indexing::TypeItemId);
