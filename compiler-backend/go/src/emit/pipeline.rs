use rustc_hash::{FxHashMap, FxHashSet};

use super::builders::Worker;
use super::closures::{ClosureSet, Eliminators};
use super::declarations::await_fibers;
use super::hash_maps::explain::Explaining;
use super::headers::Effects;
use super::lines::SetAside;
use super::packages::{GoSourceFile, Packaging};
use super::reuse::Reused;
use super::{
    Emitter, IMPORTED_PACKAGES, aliases, array_parameters, ascii_heads, blocks, branch_tests,
    branches, builders, carried_maybes, cells, chunks, closures, code_points, composites,
    conditions, confined, constant_fields, deduplicate, diverging, divisions, equality, forwarders,
    fresh, groups, guards, hash_maps, headers, immediate, in_place, index_arrays, inlining,
    intervals, invariants, joins, known, labelled, lengths, lines, loads, maybe, merging,
    narrow_fields, presized_objects, probes, ranges, references, reuse, scalars, scratch_keys,
    sharing, shorthands, singletons, stacks, string_walks, swaps, text, unpacked, unreferenced,
    updates, upsert, vector, wrappers,
};
use crate::arity::Arities;
use crate::error::GoResult;
use crate::foreign::{ForeignPackages, GoFunction, LineCoverage};
use crate::maps::KeptOperations;
use crate::modules::{ModuleIndex, Modules};
use crate::monomorphic::{FunctionId, Program};
use crate::monotype::{DataType, MonotypeId, Monotypes};
use crate::ownership::Summaries;
use crate::passes::{PassId, Plan};
use crate::syntax::{DeclarationNames, GoDeclaration, GoPackage};

pub struct EmissionInputs<'a, Q> {
    pub monotypes: &'a mut Monotypes,
    pub eliminators: &'a Eliminators,
    pub queries: &'a Q,
    pub foreign_packages: &'a ForeignPackages,
    pub modules: &'a Modules,
    pub module_path: &'a str,
    pub kept: &'a KeptOperations,
    pub plan: &'a Plan,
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
    emitter.closure_sets = lowered.closure_sets;
    emitter.writes = plan.writes();
    emitter.summaries = lowered.summaries;
    emitter.prepare()?;
    let mut declarations = emitter.declarations()?;
    let mut lines_aside = emitter.await_fibers_and_set_lines_aside(plan, &mut declarations);
    emitter.simplify_statements(plan, &mut declarations);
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
    let (declarations, mut homes) = emitter.deduplicate(plan, declarations, inputs.modules);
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
    closure_sets: FxHashMap<MonotypeId, ClosureSet>,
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
            summaries = Summaries::analyse(&program, self.monotypes, &operations);
            let explaining = plan.explaining().then(|| Explaining::of(self.modules));
            let lines = plan.run(PassId::HashMaps, &mut program, |program| {
                let explaining = explaining.as_ref();
                hash_maps::choose_hash_maps(
                    program,
                    self.monotypes,
                    &operations,
                    &summaries,
                    explaining,
                )
            });
            plan.explain(lines.unwrap_or_default());
            plan.run(PassId::StacksNewestLast, &mut program, |program| {
                stacks::keep_stacks_newest_last(program, self.monotypes)
            });
        }
        let arities = crate::arity::choose(&program, self.monotypes);
        let closure_sets = plan.run(PassId::Defunctionalize, &mut program, |program| {
            closures::defunctionalize(
                program,
                self.monotypes,
                self.queries,
                &arities,
                self.eliminators,
            )
        });
        let closure_sets = closure_sets.transpose()?.unwrap_or_default();
        Ok(Lowered { program, summaries, arities, closure_sets })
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

    fn simplify_statements(&self, plan: &Plan, declarations: &mut Vec<GoDeclaration>) {
        let structs = scalars::structs_of(&self.type_declarations);
        let boxed_justs = self.boxed_justs();
        let mut run = |id, pass: &dyn Fn(&mut Vec<GoDeclaration>)| plan.run(id, declarations, pass);
        run(PassId::InlineWrappers, &|d| wrappers::inline_wrappers(d));
        run(PassId::CompareStructsWhole, &|d| equality::compare_structs_whole(d, &structs));
        run(PassId::UnlabelBlocks, &|d| labelled::unlabel_blocks(d));
        run(PassId::DropKnownTests, &|d| known::drop_known_tests(d));
        run(PassId::MergeIdenticalBranches, &|d| merging::merge_identical_branches(d));
        run(PassId::DropClipsOfFreshSlices, &|d| fresh::drop_clips_of_fresh_slices(d));
        run(PassId::PresizeFilledObjects, &|d| presized_objects::presize_filled_objects(d));
        run(PassId::PromoteReferences, &|d| references::promote_references(d));
        run(PassId::TakeCompositesApart, &|d| composites::take_composites_apart(d));
        run(PassId::ReduceImmediateCalls, &|d| immediate::reduce_immediate_calls(d));
        run(PassId::AssignConditions, &|d| {
            conditions::assign_conditions(d, conditions::Arms::Literal)
        });
        run(PassId::RunChosenSingletons, &|d| singletons::run_bodies_of_chosen_singletons(d));
        run(PassId::SubstituteAliases, &|d| aliases::substitute_aliases(d));
        run(PassId::UpdateInPlace, &|d| updates::update_in_place(d));
        run(PassId::SplitStructLocals, &|d| scalars::split_struct_locals(d, &structs));
        run(PassId::StoreFieldsInPlace, &|d| scalars::store_fields_in_place(d, &structs));
        run(PassId::CarryMaybesApart, &|d| carried_maybes::carry_maybes_apart(d, &boxed_justs));
        run(PassId::SubstituteAliases, &|d| aliases::substitute_aliases(d));
        run(PassId::InlineCalledCellLoops, &|d| inlining::inline_called_cell_loops(d, &structs));
        run(PassId::InlineCellConstructors, &|d| inlining::inline_cell_constructors(d));
        run(PassId::ForwardConstructedFields, &|d| cells::forward_constructed_fields(d));
        run(PassId::SubstituteCellAliases, &|d| cells::substitute_cell_aliases(d));
        run(PassId::SubstituteAliases, &|d| aliases::substitute_aliases(d));
        run(PassId::UpdateStructsInPlace, &|d| in_place::update_structs_in_place(d, &structs));
        run(PassId::PromoteReferences, &|d| references::promote_references(d));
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
        run(PassId::KeepConfinedCells, &|d| {
            confined::keep_confined_cells_in_locals(
                d,
                self.foreign_packages,
                &helpers,
                &self.effects,
                &never_recovering,
            )
        });
        run(PassId::JoinSharedUpdates, &|d| joins::join_shared_updates(d));
        run(PassId::ReadElementsInPlace, &|d| ranges::read_elements_in_place(d));
        run(PassId::SwapCrosswisePokes, &|d| swaps::swap_crosswise_pokes(d));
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
        let names = declarations.iter_mut().map(GoDeclaration::declared_names);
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
        plan.run(PassId::HoistLoopInvariants, declarations, |declarations| {
            invariants::hoist_loop_invariants(declarations, &mut names, &taken)
        });
        plan.run(PassId::ReadAsciiHeads, declarations, |declarations| {
            ascii_heads::read_ascii_heads(declarations, &mut names, &taken)
        });
        let chunked = plan.run(PassId::AllocateLinkedCellsInChunks, declarations, |declarations| {
            chunks::allocate_linked_cells_in_chunks(declarations, &mut names, &taken)
        });
        let workers = plan.run(PassId::AllocateBuiltCellsInChunks, declarations, |declarations| {
            builders::allocate_built_cells_in_chunks(declarations, &mut names, &taken)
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
        run(PassId::ReuseFieldReads, &|d| loads::reuse_field_reads(d));
        run(PassId::SimplifyBranches, &|d| branches::simplify_branches(d));
        run(PassId::SubstituteAliases, &|d| aliases::substitute_aliases(d));
        run(PassId::ReadConstantFields, &|d| constant_fields::read_constant_fields(d));
        run(PassId::JoinRepeatedTests, &|d| merging::join_repeated_tests(d));
        run(PassId::ReadFoundAnswers, &|d| unpacked::read_found_answers(d));
        run(PassId::AssignConditions, &|d| {
            conditions::assign_conditions(d, conditions::Arms::Valued)
        });
        run(PassId::CompareCharsWhole, &|d| maybe::compare_chars_whole(d, &char_nothings));
        run(PassId::TestInEachBranch, &|d| branch_tests::test_in_each_branch(d));
        run(PassId::LookUpAndWriteOnce, &|d| upsert::look_up_and_write_once(d, &global));
        run(PassId::ProbeOnce, &|d| probes::probe_once(d, &global));
        run(PassId::CountInsteadOfListingIndices, &|d| {
            index_arrays::count_instead_of_listing_indices(d)
        });
        run(PassId::BuildLookedUpKeysInScratch, &|d| {
            scratch_keys::build_looked_up_keys_in_scratch(d, &global)
        });
        plan.run(PassId::ShareRepeatedConstructions, declarations, |declarations| {
            let mut record_value_name = |type_name: &str| {
                let (&monotype, _) =
                    self.record_names.iter().find(|(_, name)| *name == type_name)?;
                Some(self.value_base(monotype))
            };
            sharing::share_repeated_constructions(declarations, &mut record_value_name)
        });
        let mut run = |id, pass: &dyn Fn(&mut Vec<GoDeclaration>)| plan.run(id, declarations, pass);
        run(PassId::CallForwarded, &|d| forwarders.call_forwarded(d));
        run(PassId::DropCallsOfEmptyFunctions, &|d| unreferenced::drop_calls_of_empty_functions(d));
        run(PassId::DropUnreferencedDefinitions, &|d| {
            unreferenced::drop_unreferenced_definitions(d)
        });
        run(PassId::DropCallsOfConstantFunctions, &|d| {
            constant_fields::drop_calls_of_constant_functions(d)
        });
        plan.run(PassId::ReturnFailuresApart, declarations, |declarations| {
            self.return_failures_apart(declarations)
        })
        .transpose()?;
        plan.run(PassId::TestBoundsUnsigned, declarations, |declarations| {
            conditions::test_bounds_unsigned(declarations)
        });
        // Last, so that every pass before reads the constructions' fields in their literals.
        plan.run(PassId::CallConstructorFunctions, declarations, |declarations| {
            self.call_constructor_functions(declarations)
        })
        .unwrap_or(Ok(()))
    }

    fn deduplicate(
        &mut self,
        plan: &Plan,
        declarations: Vec<GoDeclaration>,
        modules: &Modules,
    ) -> (Vec<GoDeclaration>, FxHashMap<String, ModuleIndex>) {
        let mut homes: FxHashMap<String, ModuleIndex> = std::mem::take(&mut self.homes)
            .into_iter()
            .filter_map(|(name, file)| Some((name, modules.index(file)?)))
            .collect();
        // The homes of the declarations each declaration stands for.
        let mut merged: FxHashMap<String, Vec<Option<ModuleIndex>>> = FxHashMap::default();
        let mut merge_homes = |from: &str, into: &str| {
            let from_homes = merged.remove(from).unwrap_or_else(|| vec![homes.get(from).copied()]);
            merged
                .entry(into.to_string())
                .or_insert_with(|| vec![homes.get(into).copied()])
                .extend(from_homes);
        };
        let distinct =
            plan.transform(PassId::MergeIdenticalDeclarations, declarations, |declarations| {
                deduplicate::merge_identical_declarations(declarations, &mut merge_homes)
            });
        for (name, merged_homes) in merged {
            match modules.common_home(&merged_homes) {
                Some(home) => homes.insert(name, home),
                None => homes.remove(&name),
            };
        }
        (distinct, homes)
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
            self.settle_round_trips();
            self.spell_out_generic_alias_arguments();
        }
        let mut all = std::mem::take(&mut self.type_declarations);
        all.extend(declarations);
        plan.run(PassId::DropUnreachedFunctions, &mut all, text::drop_unreached_functions);
        let data_structs: FxHashSet<String> = self
            .data_layouts
            .values()
            .filter(|layout| layout.maybe.is_none())
            .map(|layout| layout.name.clone())
            .collect();
        plan.run(PassId::NarrowIntFields, &mut all, |all| {
            narrow_fields::narrow_int_fields(all, &data_structs, effects, pure_helpers)
        });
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
    run(PassId::DropRepeatedBoundsTests, &|d| {
        headers::drop_repeated_bounds_tests(d, effects, pure_helpers)
    });
    run(PassId::GuardAccessesTogether, &|d| {
        guards::guard_accesses_together(d, effects, pure_helpers)
    });
    run(PassId::ProveBounds, &|d| intervals::prove_bounds(d, effects, pure_helpers));
    run(PassId::ReadProvenTests, &|d| unpacked::read_proven_tests(d));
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
