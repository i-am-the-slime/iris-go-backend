//! The pass registry: every rewrite the backend makes after specialization, by name, in the order
//! it runs, with the switches that turn the optional ones off and count what each one does.
//!
//! A pass is a step that takes the program, the monomorphic one or the Go syntax tree, and gives
//! it back rewritten. Each call site runs it through [`Plan::run`], [`Plan::transform`] or
//! [`Plan::enabled`] with its [`PassId`]; the order is still the order of those calls in
//! `lib.rs`, `emit/pipeline.rs` and the lowering in between, and nothing here schedules them.
//! Analyses, which only read the program, are not passes and always run.
//!
//! # Where a new rewrite goes
//!
//! - A representation or calling-convention decision goes in `lower/`, as an annotation on the
//!   monomorphic IR that the emitter reads, not as a Go rewrite that recognises what the emitter
//!   wrote.
//! - Value algebra, a rule that holds of PureScript values whatever Go makes of them, is a
//!   `simplify` rule.
//! - A rewrite for Go's cost model goes in `go/passes`, with an entry here.
//! - No new top-level module.
//!
//! The two most recent landings break this rule and are its first test cases: `unfold_loops.rs`,
//! a top-level module, and `update_structs_in_place`, a representation decision made on the Go
//! syntax tree.
//!
//! # A pass's contract
//!
//! The module doc of every pass says, under these headings:
//!
//! - **Shape in**: the code it looks for.
//! - **Shape out**: what it leaves instead.
//! - **Why not earlier**: why the rewrite cannot be made on an earlier IR or emitted directly.
//! - **Relies on**: the passes before it whose output it reads, and the facts it trusts.
//! - **Leaves for**: what it leaves untidy for a later pass to clean up.
//! - **Pays on**: the benchmark it speeds up, and by how much, as `<benchmark, %>`.
//! - **Fires on**: the fixtures whose output it changes.
//!
//! # Kinds
//!
//! A [`Kind::Required`] pass is one without which the output would not build or would not do
//! what the PureScript says; [`Kind::Optional`] passes only make it faster or tidier, so the
//! output must print the same without any of them. Which passes are required is decided here
//! by reading what each one does; step S2 of the cleanup plan (issue 87) checks it by switching
//! each pass off and vetting the fixtures.
//!
//! # Switches
//!
//! [`Settings::from_environment`] reads them once per compilation:
//!
//! - `IRIS_GO_DISABLE=name,name,…` skips the named optional passes. `@in-place` names the passes
//!   that change values in place and also keeps every value persistent everywhere else, as
//!   [`Writes::Persistent`] says. Naming a required pass, or one that does not exist, is an
//!   error.
//! - `IRIS_GO_PERSISTENT=1` is `IRIS_GO_DISABLE=@in-place`, the differential oracle for the
//!   in-place decisions.
//! - `IRIS_GO_PASS_STATS=path` writes to `path`, for each pass, how often it ran and how often
//!   that changed the program, as tab-separated `pass kind runs changed`. A change is a
//!   difference by `PartialEq`, which sees every flavour of Go's `any` as the same type and
//!   ignores where a monomorphic expression was written; a pass counted only by
//!   [`Plan::enabled`] writes `-` for its changes. Without the variable nothing is compared.
//! - `IRIS_GO_ANY_CENSUS` prints, to standard error, why each `any` in the output is there.
//! - `IRIS_GO_EXPLAIN=path` writes to `path` one line for every `Data.Map`, `Foreign.Object` and
//!   array of maps that a map operation works on, with what it is in Go and, where that is the
//!   persistent tree, the first reason it is ([`crate::emit::hash_maps::explain`]). Without the
//!   variable nothing is noted.
//!
//! A [`Mode::Dev`] compilation, `googoo go --mode dev`, also skips the passes
//! [`Mode::DEV_LEAVES_OUT`] names.
//!
//! `googoo go --list-passes` prints the registry.

use std::cell::RefCell;
use std::fmt::Write as _;
use std::path::PathBuf;

use crate::emit::hash_maps::explain::Line;
use crate::monomorphic::Program;
use crate::ownership::Writes;

/// Whether the output needs a pass to build and do what the PureScript says.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Kind {
    Required,
    Optional,
}

impl Kind {
    fn name(self) -> &'static str {
        match self {
            Kind::Required => "required",
            Kind::Optional => "optional",
        }
    }
}

/// Whether a pass changes values in place, and so is off where every value stays persistent.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Writing {
    InPlace,
    Persistent,
}

macro_rules! passes {
    ($($(#[doc = $doc:literal])+ $id:ident = $name:literal, $kind:ident, $writing:ident;)+) => {
        /// A pass, in the order of its first run.
        #[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
        pub(crate) enum PassId {
            $($(#[doc = $doc])+ $id,)+
        }

        impl PassId {
            pub(crate) const ALL: &[PassId] = &[$(PassId::$id,)+];

            pub(crate) fn name(self) -> &'static str {
                match self {
                    $(PassId::$id => $name,)+
                }
            }

            pub(crate) fn kind(self) -> Kind {
                match self {
                    $(PassId::$id => Kind::$kind,)+
                }
            }

            fn writing(self) -> Writing {
                match self {
                    $(PassId::$id => Writing::$writing,)+
                }
            }

            fn summary(self) -> &'static str {
                match self {
                    $(PassId::$id => concat!($($doc),+).trim_ascii(),)+
                }
            }
        }
    };
}

passes! {
    /// Spreads the record fields of a sum type's constructors into fields of their own, where
    /// their slots shrink its struct.
    SpreadRecords = "spread-records", Optional, Persistent;
    /// Lets a Go map do the `Data.Map` operations of maps nothing else sees, as HASHED variants.
    HashMaps = "hash-maps", Optional, InPlace;
    /// Folds a set by walking its map's tree in order instead of consing its keys into a list.
    SetFolds = "set-folds", Optional, Persistent;
    /// Turns a `Map` into an `Array` of its entries by walking its tree instead of unfolding it.
    MapUnfolds = "map-unfolds", Optional, InPlace;
    /// Turns self-recursive tail calls into loops.
    TailLoops = "tail-loops", Optional, Persistent;
    /// Turns an `unfoldr` whose state holds a `Data.Map` into a loop that appends each step.
    UnfoldLoops = "unfold-loops", Optional, InPlace;
    /// Simplifies the monomorphic program; required, as emission knows only the shapes it leaves.
    Simplify = "simplify", Required, Persistent;
    /// Copies a function for the known functions, constructors and records its calls pass.
    SpecializeCalls = "specialize-calls", Optional, Persistent;
    /// Works out closed Int and Boolean expressions that call functions at compile time.
    EvaluateClosedScalars = "evaluate-closed-scalars", Optional, Persistent;
    /// Folds a list that loops build from a range, filter and map as the array operations
    /// they amount to, which a range folds without the list.
    FoldListPipelines = "fold-list-pipelines", Optional, Persistent;
    /// Builds the values a function makes from constants alone once, as top-level values.
    LiftClosedValues = "lift-closed-values", Optional, Persistent;
    /// Merges monomorphic functions with identical bodies.
    MergeFunctions = "merge-functions", Optional, Persistent;
    /// Runs an Int function that answers an associative operator applied to a call of itself as a
    /// loop that carries the value so far.
    AccumulateRecursions = "accumulate-recursions", Optional, Persistent;
    /// Streams a list a known producer builds into the one consumer that reads it, unbuilt.
    StreamLists = "stream-lists", Optional, InPlace;
    /// Keeps arrays the program only uses as stacks newest last, so a push appends.
    StacksNewestLast = "stacks-newest-last", Optional, InPlace;
    /// Adds function variants that reuse the cells of arguments nothing else sees.
    ReuseCells = "reuse-cells", Optional, InPlace;
    /// Waits for the fibers an `Aff` main starts; required, or main returns before they finish.
    AwaitFibers = "await-fibers", Required, Persistent;
    /// Takes every-line directives out of the code; required, as restore-lines puts them back.
    SetLinesAside = "set-lines-aside", Required, Persistent;
    /// Replaces calls of functions that only hand their parameters on by what they do.
    InlineWrappers = "inline-wrappers", Optional, Persistent;
    /// Drops tests whose outcome the code before them already settled.
    DropKnownTests = "drop-known-tests", Optional, Persistent;
    /// Drops the clip of a slice just made empty, which has no spare capacity.
    DropClipsOfFreshSlices = "drop-clips-of-fresh-slices", Optional, Persistent;
    /// Gives an object that a loop then fills, one poke a step, room for every step.
    PresizeFilledObjects = "presize-filled-objects", Optional, Persistent;
    /// Runs the loop that reads an array, a step at a time, inside the loop that fills it.
    FuseFilledArrayLoops = "fuse-filled-array-loops", Optional, Persistent;
    /// Keeps a reference cell's value in a local where nothing else shares the cell.
    PromoteReferences = "promote-references", Optional, Persistent;
    /// Takes apart composite literals that are only read field by field.
    TakeCompositesApart = "take-composites-apart", Optional, Persistent;
    /// Defines a boolean that an `if` chain of pure tests assigns as one expression.
    AssignConditions = "assign-conditions", Optional, Persistent;
    /// Runs the bodies of the alternatives of a singleton type directly.
    RunChosenSingletons = "run-chosen-singletons", Optional, Persistent;
    /// Substitutes locals that only rename another value.
    SubstituteAliases = "substitute-aliases", Optional, Persistent;
    /// Makes a copy's source the copy where only the copy's field updates read the source.
    UpdateInPlace = "update-in-place", Optional, Persistent;
    /// Keeps a struct local as one Go local per field.
    SplitStructLocals = "split-struct-locals", Optional, Persistent;
    /// Calls a variant returning a record and whether there is one for a Maybe only tested and read.
    ReturnJustsApart = "return-justs-apart", Optional, Persistent;
    /// Carries a local `Maybe` of a record as whether it is a `Just` and the record.
    CarryMaybesApart = "carry-maybes-apart", Optional, Persistent;
    /// Boxes a `Just` of a record that a function's final loop returns once the loop is left.
    BuildReturnedJustsOutsideLoops = "build-returned-justs-outside-loops", Optional, Persistent;
    /// Inlines the loops over cells that a function calls.
    InlineCalledCellLoops = "inline-called-cell-loops", Optional, Persistent;
    /// Inlines the functions that construct cells.
    InlineCellConstructors = "inline-cell-constructors", Optional, Persistent;
    /// Forwards the fields of a constructed cell to their readers.
    ForwardConstructedFields = "forward-constructed-fields", Optional, Persistent;
    /// Writes a large record stepped through a loop in place through a pointer.
    UpdateStructsInPlace = "update-structs-in-place", Optional, InPlace;
    /// Passes arrays a function only reads and writes by pointer.
    PromoteArrayParameters = "promote-array-parameters", Optional, Persistent;
    /// Keeps the cells of parameters in locals.
    KeepParameterCells = "keep-parameter-cells", Optional, Persistent;
    /// Joins updates of a value shared between branches.
    JoinSharedUpdates = "join-shared-updates", Optional, Persistent;
    /// Reads the fields of a range loop's element in place instead of copying it.
    ReadElementsInPlace = "read-elements-in-place", Optional, Persistent;
    /// Passes a wide struct a function only reads by pointer.
    PassWideStructsByPointer = "pass-wide-structs-by-pointer", Optional, Persistent;
    /// Points at a range loop's wide struct element in place instead of copying it.
    PointAtWideElements = "point-at-wide-elements", Optional, Persistent;
    /// Tests a packed `Maybe`'s tag by the test it was packed from.
    TestPackedTags = "test-packed-tags", Optional, Persistent;
    /// Reads a mutable array through one load of its slice.
    ReadHeadersOnce = "read-headers-once", Optional, Persistent;
    /// Guards accesses to the same array by one combined bounds test.
    GuardAccessesTogether = "guard-accesses-together", Optional, Persistent;
    /// Drops the bounds tests that the ranges of the indices prove.
    ProveBounds = "prove-bounds", Optional, Persistent;
    /// Computes Euclidean `div` and `mod` by Go's operators or cheaper helpers where they agree.
    ReduceConstantDivisions = "reduce-constant-divisions", Optional, Persistent;
    /// Writes shorter Go for what emission spells out, such as `max` and `min`.
    UseShorthands = "use-shorthands", Optional, Persistent;
    /// Reads a string's code points once instead of at every test.
    ReadCodePointsOnce = "read-code-points-once", Optional, Persistent;
    /// Counts a prefix of ASCII characters in a loop that calls the predicate directly.
    CountAsciiPrefixesInPlace = "count-ascii-prefixes-in-place", Optional, Persistent;
    /// Counts a string's length only as far as a comparison needs.
    CountLengthsUpToComparisons = "count-lengths-up-to-comparisons", Optional, Persistent;
    /// Walks a string by byte offset instead of by code point index.
    WalkStringsByOffset = "walk-strings-by-offset", Optional, Persistent;
    /// Views the strings a loop indexes, and counts the lengths it keeps, once before it.
    HoistLoopInvariantLengths = "hoist-loop-invariant-lengths", Optional, Persistent;
    /// Reads a string's head as a byte where it is ASCII.
    ReadAsciiHeads = "read-ascii-heads", Optional, Persistent;
    /// Allocates the cells a loop links into a growing structure in chunks.
    AllocateLinkedCellsInChunks = "allocate-linked-cells-in-chunks", Optional, Persistent;
    /// Allocates the cells a recursive function builds into its result in chunks.
    AllocateBuiltCellsInChunks = "allocate-built-cells-in-chunks", Optional, Persistent;
    /// Allocates the cells of one type that one expression nests together.
    AllocateNestedCellsTogether = "allocate-nested-cells-together", Optional, Persistent;
    /// Ends each block at its first diverging statement.
    EndBlocksAtDivergence = "end-blocks-at-divergence", Optional, Persistent;
    /// Joins neighbouring `if`s that test the same thing into one.
    JoinRepeatedTests = "join-repeated-tests", Optional, Persistent;
    /// Joins the cases of a switch that run the same code into one case.
    JoinIdenticalCases = "join-identical-cases", Optional, Persistent;
    /// Compares `Maybe Char`s whole instead of by tag and value.
    CompareCharsWhole = "compare-chars-whole", Optional, Persistent;
    /// Moves a test into each branch it is followed by.
    TestInEachBranch = "test-in-each-branch", Optional, Persistent;
    /// Hashes once for an object's lookup and write of one key.
    LookUpAndWriteOnce = "look-up-and-write-once", Optional, Persistent;
    /// Hashes once for a Go map's membership test and the read of the entry it found.
    ProbeOnce = "probe-once", Optional, Persistent;
    /// Compares two Strings once for a choice among less, equal and greater.
    CompareStringsOnce = "compare-strings-once", Optional, Persistent;
    /// Turns an array of an array's own indices that only a loop reads into its counter.
    CountInsteadOfListingIndices = "count-instead-of-listing-indices", Optional, Persistent;
    /// Builds a concatenated key that is only looked up in a scratch buffer.
    BuildLookedUpKeysInScratch = "build-looked-up-keys-in-scratch", Optional, Persistent;
    /// Builds a string a loop carries and appends to in a byte buffer.
    BuildCarriedStringsInBuffers = "build-carried-strings-in-buffers", Optional, Persistent;
    /// Appends a string a branch picks only for an append to a buffer in the branch instead.
    AppendBranchValues = "append-branch-values", Optional, Persistent;
    /// Calls the Go functions that foreign forwarders forward to directly.
    CallForwarded = "call-forwarded", Optional, Persistent;
    /// Counts through a range that code only measures and walks instead of building its array.
    CountUnbuiltRanges = "count-unbuilt-ranges", Optional, Persistent;
    /// Drops definitions left without a reference; required, as Go rejects an unused local.
    DropUnreferencedDefinitions = "drop-unreferenced-definitions", Required, Persistent;
    /// Returns an `Either` as Go's `(A, EFailure)` instead of a struct.
    ReturnFailuresApart = "return-failures-apart", Optional, Persistent;
    /// Tests `0 <= i && i < n` as one unsigned comparison.
    TestBoundsUnsigned = "test-bounds-unsigned", Optional, Persistent;
    /// Makes room once for what a loop counting to a bound appends and writes it eight a round.
    FillCountedAppends = "fill-counted-appends", Optional, Persistent;
    /// Makes room once for what a counted loop appends at every step among its other work.
    ReserveCountedAppends = "reserve-counted-appends", Optional, Persistent;
    /// Writes an element a loop appends by index into room the slice doubles.
    WriteAppendsByIndex = "write-appends-by-index", Optional, Persistent;
    /// Stops a loop that only fills a `Maybe` while it is `Nothing` at the first element that does.
    StopAtFirstFound = "stop-at-first-found", Optional, Persistent;
    /// Steps an index through a slice four elements a round where each step is small and plain.
    WalkIndicesInChunks = "walk-indices-in-chunks", Optional, Persistent;
    /// Adds up an Int over an array eight elements a round into eight sums.
    AddInLanes = "add-in-lanes", Optional, Persistent;
    /// Works out a range's step and count once, before a loop rather than in every round.
    CountRangesOnce = "count-ranges-once", Optional, Persistent;
    /// Calls a constructor's function where a composite literal of its fields builds it.
    CallConstructorFunctions = "call-constructor-functions", Optional, Persistent;
    /// Puts the directives set-lines-aside took out back; required, or the lines are lost.
    RestoreLines = "restore-lines", Required, Persistent;
    /// Puts the line directives in front of their code; required for the lines the flags ask for.
    AttributeSpans = "attribute-spans", Required, Persistent;
    /// Settles array boxes, round trips and generic aliases; required, or types are left unsettled.
    SettleTypes = "settle-types", Required, Persistent;
    /// Drops the functions, types and constants that no code reaches.
    DropUnreachedDeclarations = "drop-unreached-declarations", Optional, Persistent;
    /// Narrows integer fields to the smallest width their values fit.
    NarrowIntFields = "narrow-int-fields", Optional, Persistent;
}

/// What a compilation is for: a quick edit-and-run loop, or the program as fast as it can be.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Mode {
    /// Compiles a quarter faster, for code that runs a little slower: the passes
    /// [`Mode::DEV_LEAVES_OUT`] names stay off.
    Dev,
    /// Runs every pass.
    #[default]
    Release,
}

impl Mode {
    /// The passes that cost the most compile time for what they speed up by a constant factor,
    /// which a dev compilation leaves out. The Go maps stay, as a map operation on a tree may
    /// take time in proportion to the map's size where a Go map's takes none, so a program that
    /// runs in release would not finish in dev; returning failures apart stays, as it makes the
    /// Go idiomatic.
    pub(crate) const DEV_LEAVES_OUT: &[PassId] =
        &[PassId::SpecializeCalls, PassId::ProveBounds, PassId::NarrowIntFields];

    /// The lines that name their .purs line unless the compilation asks for others: a dev
    /// compilation names only those stack traces and profiles show.
    pub fn line_coverage(self) -> crate::LineCoverage {
        match self {
            Mode::Dev => crate::LineCoverage::Sparse,
            Mode::Release => crate::LineCoverage::Every,
        }
    }

    fn passes_left_out(self) -> &'static [PassId] {
        match self {
            Mode::Dev => Mode::DEV_LEAVES_OUT,
            Mode::Release => &[],
        }
    }
}

/// What a compilation is told by its environment: which passes to skip, whether values may
/// change in place, and what to report.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Settings {
    pub(crate) writes: Writes,
    disabled: Vec<PassId>,
    stats: Option<PathBuf>,
    explain: Option<PathBuf>,
    pub(crate) any_census: bool,
}

/// The name in `IRIS_GO_DISABLE` of the passes that change values in place.
const IN_PLACE_GROUP: &str = "@in-place";

impl Settings {
    /// Every pass on, values changed in place where that is proven safe, nothing reported.
    #[cfg(test)]
    pub(crate) fn all_on() -> Settings {
        Settings {
            writes: Writes::InPlace,
            disabled: vec![],
            stats: None,
            explain: None,
            any_census: false,
        }
    }

    /// The settings of a compilation in `mode`, with the passes it leaves out skipped too, and
    /// what `IRIS_GO_DISABLE`, `IRIS_GO_PERSISTENT`, `IRIS_GO_PASS_STATS`, `IRIS_GO_EXPLAIN` and
    /// `IRIS_GO_ANY_CENSUS` add.
    pub(crate) fn from_environment(mode: Mode) -> Result<Settings, String> {
        let variable = |name: &str| std::env::var_os(name);
        let persistent = variable("IRIS_GO_PERSISTENT").is_some_and(|value| value == "1");
        let disable = variable("IRIS_GO_DISABLE");
        let disable = disable.as_ref().map(|value| value.to_string_lossy());
        let mut settings = Settings::parse(disable.as_deref().unwrap_or(""), persistent)?;
        settings.stats =
            variable("IRIS_GO_PASS_STATS").filter(|path| !path.is_empty()).map(PathBuf::from);
        settings.explain =
            variable("IRIS_GO_EXPLAIN").filter(|path| !path.is_empty()).map(PathBuf::from);
        settings.any_census = variable("IRIS_GO_ANY_CENSUS").is_some();
        settings.leave_out(mode.passes_left_out());
        Ok(settings)
    }

    /// Skips `passes` as well.
    fn leave_out(&mut self, passes: &[PassId]) {
        let new = passes.iter().filter(|id| !self.disabled.contains(id));
        let new: Vec<PassId> = new.copied().collect();
        self.disabled.extend(new);
    }

    /// The settings that skip the comma-separated passes of `disable`, and keep every value
    /// persistent when `persistent` says so.
    fn parse(disable: &str, persistent: bool) -> Result<Settings, String> {
        let names = disable.split(',').map(str::trim).filter(|name| !name.is_empty());
        let mut persistent = persistent;
        let mut disabled = vec![];
        for name in names {
            if name == IN_PLACE_GROUP {
                persistent = true;
                continue;
            }
            disabled.push(optional_pass(name)?);
        }
        let writes = if persistent { Writes::Persistent } else { Writes::InPlace };
        if persistent {
            let in_place = PassId::ALL.iter().filter(|id| id.writing() == Writing::InPlace);
            disabled.extend(in_place);
        }
        Ok(Settings { writes, disabled, stats: None, explain: None, any_census: false })
    }
}

/// The optional pass `name` names, or why it names none.
fn optional_pass(name: &str) -> Result<PassId, String> {
    let Some(&id) = PassId::ALL.iter().find(|id| id.name() == name) else {
        return Err(format!(
            "IRIS_GO_DISABLE names `{name}`, which is not a pass; `googoo go --list-passes` lists them"
        ));
    };
    match id.kind() {
        Kind::Optional => Ok(id),
        Kind::Required => Err(format!(
            "IRIS_GO_DISABLE cannot turn off `{name}`, which is required: {}",
            id.summary()
        )),
    }
}

/// The table `googoo go --list-passes` prints: each pass's name, kind and what it does.
pub fn pass_list() -> String {
    let width = PassId::ALL.iter().map(|id| id.name().len()).max().unwrap_or(0);
    let mut list = String::new();
    for id in PassId::ALL {
        let in_place = match id.writing() {
            Writing::InPlace => " @in-place",
            Writing::Persistent => "",
        };
        let kind = id.kind().name();
        let _ = writeln!(list, "{:width$}  {kind}{in_place:10}  {}", id.name(), id.summary());
    }
    list
}

/// The passes a compilation runs, and what they did, when it is asked to count.
pub(crate) struct Plan {
    settings: Settings,
    counts: Option<RefCell<Vec<Count>>>,
    /// The lines of the `IRIS_GO_EXPLAIN` file, when there is one.
    explanation: Option<RefCell<Vec<Line>>>,
}

/// How often a pass ran, and how often that changed the program, if that was compared.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
struct Count {
    runs: u32,
    changed: Option<u32>,
}

impl Plan {
    pub(crate) fn new(settings: Settings) -> Plan {
        let counts = settings
            .stats
            .is_some()
            .then(|| RefCell::new(vec![Count::default(); PassId::ALL.len()]));
        let explanation = settings.explain.is_some().then(|| RefCell::new(vec![]));
        Plan { settings, counts, explanation }
    }

    pub(crate) fn writes(&self) -> Writes {
        self.settings.writes
    }

    pub(crate) fn any_census(&self) -> bool {
        self.settings.any_census
    }

    /// Whether the compilation explains its maps ([`Plan::explain`]).
    pub(crate) fn explaining(&self) -> bool {
        self.explanation.is_some()
    }

    /// Adds lines to the `IRIS_GO_EXPLAIN` file, if there is one.
    pub(crate) fn explain(&self, lines: Vec<Line>) {
        if let Some(explanation) = &self.explanation {
            explanation.borrow_mut().extend(lines);
        }
    }

    /// Writes the `IRIS_GO_EXPLAIN` file, if there is one, as `render` spells its lines.
    pub(crate) fn write_explanation(
        &self,
        render: impl FnOnce(&[Line]) -> String,
    ) -> std::io::Result<()> {
        let (Some(path), Some(explanation)) = (&self.settings.explain, &self.explanation) else {
            return Ok(());
        };
        std::fs::write(path, render(&explanation.borrow()))
    }

    /// Whether the pass is turned off, for an analysis that only a turned-off pass would read;
    /// nothing is counted.
    pub(crate) fn turned_off(&self, id: PassId) -> bool {
        self.settings.disabled.contains(&id)
    }

    /// Whether the pass runs, counting a run if it does, for a call site that neither `run`
    /// nor `transform` fits.
    pub(crate) fn enabled(&self, id: PassId) -> bool {
        let enabled = !self.settings.disabled.contains(&id);
        if enabled && let Some(counts) = &self.counts {
            counts.borrow_mut()[id as usize].runs += 1;
        }
        enabled
    }

    /// Runs the pass on `target` unless it is turned off, giving back what it returns.
    pub(crate) fn run<T: Observed + ?Sized, R>(
        &self,
        id: PassId,
        target: &mut T,
        pass: impl FnOnce(&mut T) -> R,
    ) -> Option<R> {
        if self.settings.disabled.contains(&id) {
            return None;
        }
        let Some(counts) = &self.counts else { return Some(pass(target)) };
        let before = target.snapshot();
        let result = pass(target);
        count(counts, id, !target.same_as(&before));
        Some(result)
    }

    /// The pass's rewrite of `value`, or `value` itself where the pass is turned off.
    pub(crate) fn transform<T: Observed>(
        &self,
        id: PassId,
        value: T,
        pass: impl FnOnce(T) -> T,
    ) -> T {
        if self.settings.disabled.contains(&id) {
            return value;
        }
        let Some(counts) = &self.counts else { return pass(value) };
        let before = value.snapshot();
        let value = pass(value);
        count(counts, id, !value.same_as(&before));
        value
    }

    /// Counts a run of a pass that `enabled` let run, which `changed` says changed the program.
    pub(crate) fn record(&self, id: PassId, changed: impl FnOnce() -> bool) {
        if let Some(counts) = &self.counts {
            let count = &mut counts.borrow_mut()[id as usize];
            *count.changed.get_or_insert(0) += u32::from(changed());
        }
    }

    /// Writes the counts to the `IRIS_GO_PASS_STATS` file, if there is one.
    pub(crate) fn write_stats(&self) -> std::io::Result<()> {
        let (Some(path), Some(counts)) = (&self.settings.stats, &self.counts) else {
            return Ok(());
        };
        std::fs::write(path, stats_table(&counts.borrow()))
    }
}

fn count(counts: &RefCell<Vec<Count>>, id: PassId, changed: bool) {
    let count = &mut counts.borrow_mut()[id as usize];
    count.runs += 1;
    *count.changed.get_or_insert(0) += u32::from(changed);
}

fn stats_table(counts: &[Count]) -> String {
    let mut table = String::from("pass\tkind\truns\tchanged\n");
    for (id, count) in PassId::ALL.iter().zip(counts) {
        let changed = count.changed.map_or("-".to_string(), |changed| changed.to_string());
        let _ = writeln!(table, "{}\t{}\t{}\t{changed}", id.name(), id.kind().name(), count.runs);
    }
    table
}

/// What a pass rewrites, as far as telling whether it changed anything.
pub(crate) trait Observed {
    type Snapshot;
    fn snapshot(&self) -> Self::Snapshot;
    fn same_as(&self, snapshot: &Self::Snapshot) -> bool;
}

impl<T: Clone + PartialEq> Observed for [T] {
    type Snapshot = Vec<T>;

    fn snapshot(&self) -> Vec<T> {
        self.to_vec()
    }

    fn same_as(&self, snapshot: &Vec<T>) -> bool {
        self == snapshot.as_slice()
    }
}

impl<T: Clone + PartialEq> Observed for Vec<T> {
    type Snapshot = Vec<T>;

    fn snapshot(&self) -> Vec<T> {
        self.clone()
    }

    fn same_as(&self, snapshot: &Vec<T>) -> bool {
        self == snapshot
    }
}

impl Observed for Program {
    type Snapshot = Program;

    fn snapshot(&self) -> Program {
        Program { functions: self.functions.clone(), entry: self.entry }
    }

    fn same_as(&self, snapshot: &Program) -> bool {
        self.entry == snapshot.entry && self.functions == snapshot.functions
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn disabled(disable: &str) -> Vec<PassId> {
        Settings::parse(disable, false).expect("the passes are optional").disabled
    }

    #[test]
    fn disabling_names_the_optional_passes_to_skip() {
        assert_eq!(
            disabled("prove-bounds, tail-loops,,"),
            [PassId::ProveBounds, PassId::TailLoops]
        );
        assert_eq!(disabled(""), []);
    }

    #[test]
    fn disabling_a_required_pass_says_why_it_is_required() {
        let error = Settings::parse("simplify", false).expect_err("simplify is required");
        assert!(error.contains("`simplify`, which is required"), "{error}");
        assert!(error.contains("emission knows only the shapes it leaves"), "{error}");
    }

    #[test]
    fn disabling_an_unknown_pass_is_an_error() {
        let error = Settings::parse("prove-bound", false).expect_err("no such pass");
        assert!(error.contains("`prove-bound`, which is not a pass"), "{error}");
    }

    #[test]
    fn a_dev_compilation_leaves_out_the_slowest_passes_but_not_go_maps_or_returning_failures_apart()
    {
        let mut dev = Settings::parse("prove-bounds", false).expect("optional");
        dev.leave_out(Mode::Dev.passes_left_out());
        for id in [PassId::SpecializeCalls, PassId::NarrowIntFields] {
            assert!(dev.disabled.contains(&id), "{id:?}");
        }
        assert!(!dev.disabled.contains(&PassId::HashMaps));
        assert_eq!(dev.disabled.iter().filter(|&&id| id == PassId::ProveBounds).count(), 1);
        assert!(!dev.disabled.contains(&PassId::ReturnFailuresApart));
        assert!(Mode::Release.passes_left_out().is_empty());
    }

    #[test]
    fn the_in_place_group_is_persistent_writes() {
        let group = Settings::parse("@in-place", false).expect("a group");
        let persistent = Settings::parse("", true).expect("persistent");
        assert_eq!(group, persistent);
        assert_eq!(group.writes, Writes::Persistent);
        for id in [PassId::HashMaps, PassId::UnfoldLoops, PassId::StacksNewestLast] {
            assert!(group.disabled.contains(&id), "{id:?}");
        }
        assert!(!group.disabled.contains(&PassId::ProveBounds));
        assert_eq!(Settings::parse("", false).expect("default").writes, Writes::InPlace);
    }

    #[test]
    fn every_pass_has_a_distinct_kebab_case_name_and_a_summary() {
        for (position, id) in PassId::ALL.iter().enumerate() {
            assert_eq!(*id as usize, position);
            let kebab = id
                .name()
                .chars()
                .all(|character| character.is_ascii_lowercase() || character == '-');
            assert!(kebab, "{}", id.name());
            assert!(!id.summary().is_empty(), "{}", id.name());
            assert_eq!(PassId::ALL.iter().filter(|other| other.name() == id.name()).count(), 1);
        }
    }

    #[test]
    fn the_pass_list_names_each_pass_with_its_kind() {
        let list = pass_list();
        assert_eq!(list.lines().count(), PassId::ALL.len());
        let hash_maps = list.lines().find(|line| line.starts_with("hash-maps ")).expect("listed");
        assert!(hash_maps.contains("optional @in-place"), "{hash_maps}");
        let simplify = list.lines().find(|line| line.starts_with("simplify ")).expect("listed");
        assert!(simplify.contains("required"), "{simplify}");
    }

    fn counting(disable: &str) -> Plan {
        let mut settings = Settings::parse(disable, false).expect("optional passes");
        settings.stats = Some(PathBuf::from("unused"));
        Plan::new(settings)
    }

    #[test]
    fn a_turned_off_pass_leaves_its_target_alone() {
        let plan = counting("tail-loops");
        let mut numbers = vec![1, 2];
        assert_eq!(plan.run(PassId::TailLoops, &mut numbers, |numbers| numbers.push(3)), None);
        assert_eq!(plan.transform(PassId::TailLoops, numbers.clone(), |_| vec![]), [1, 2]);
        assert!(!plan.enabled(PassId::TailLoops));
        assert_eq!(numbers, [1, 2]);
    }

    #[test]
    fn stats_count_the_runs_and_the_runs_that_changed_something() {
        let plan = counting("");
        let mut numbers = vec![1, 2];
        plan.run(PassId::ProveBounds, numbers.as_mut_slice(), |numbers| numbers[0] = 5);
        plan.run(PassId::ProveBounds, numbers.as_mut_slice(), |numbers| numbers[0] = 5);
        let numbers = plan.transform(PassId::TailLoops, numbers, |numbers| numbers);
        if plan.enabled(PassId::SettleTypes) {
            plan.enabled(PassId::ReuseCells);
            plan.record(PassId::ReuseCells, || true);
        }
        assert_eq!(numbers, [5, 2]);
        let table = stats_table(&plan.counts.as_ref().expect("counting").borrow());
        let row = |name: &str| {
            table.lines().find(|line| line.starts_with(&format!("{name}\t"))).map(str::to_string)
        };
        assert_eq!(row("prove-bounds").as_deref(), Some("prove-bounds\toptional\t2\t1"));
        assert_eq!(row("tail-loops").as_deref(), Some("tail-loops\toptional\t1\t0"));
        assert_eq!(row("settle-types").as_deref(), Some("settle-types\trequired\t1\t-"));
        assert_eq!(row("reuse-cells").as_deref(), Some("reuse-cells\toptional\t1\t1"));
        assert_eq!(row("narrow-int-fields").as_deref(), Some("narrow-int-fields\toptional\t0\t-"));
        assert!(table.starts_with("pass\tkind\truns\tchanged\n"));
    }

    #[test]
    fn without_stats_nothing_is_compared() {
        let plan = Plan::new(Settings::all_on());
        let mut numbers = vec![1];
        assert_eq!(plan.run(PassId::ProveBounds, &mut numbers, |numbers| numbers.len()), Some(1));
        assert!(plan.counts.is_none());
        assert!(plan.write_stats().is_ok());
    }

    #[test]
    fn only_a_compilation_told_where_to_explain_its_maps_notes_why() {
        let quiet = Plan::new(Settings::all_on());
        quiet.explain(vec![]);
        assert!(!quiet.explaining());
        assert!(quiet.write_explanation(|_| unreachable!("nothing is written")).is_ok());
        let mut settings = Settings::all_on();
        let path = std::env::temp_dir().join(format!("iris-go-explain-{}", std::process::id()));
        settings.explain = Some(path.clone());
        let explaining = Plan::new(settings);
        assert!(explaining.explaining());
        explaining.write_explanation(|lines| format!("{} lines", lines.len())).expect("written");
        assert_eq!(std::fs::read_to_string(&path).expect("read"), "0 lines");
        let _ = std::fs::remove_file(path);
    }
}
