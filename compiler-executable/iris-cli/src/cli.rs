use std::env;
use std::ffi::OsStr;
use std::io::{self, IsTerminal};
use std::path::PathBuf;

use iris_build::{BuildConfig, ProjectConfig, RunConfig, Teardown, TestConfig};
use iris_package::{AddConfig, NewConfig};
use iris_self_update::{Channel, SelfUpdateConfig};
use iris_watch_server::protocol::{InstanceSearch, Namespace, Query, RefactorKind};
use itertools::Itertools;
use tracing::level_filters::LevelFilter;
use usage::{Args, Subcommands, ValueEnum};

use crate::logging::LoggingFilters;

#[derive(Debug, usage::Cli)]
#[usage(
    bin = "googoo",
    about = env!("CARGO_PKG_DESCRIPTION"),
    version = crate::VERSION,
    unknown_flags = "error",
    args_override_self = false
)]
pub struct Program {
    #[usage(subcommand)]
    pub command: Command,
}

#[derive(Debug, Subcommands)]
pub enum Command {
    /// Create a Spago project in the current directory.
    New(NewOptions),
    /// Add dependencies to a Spago package.
    Add(AddOptions),
    /// Build a Spago package to a Go executable, or with --js a workspace to JavaScript.
    Build(BuildOptions),
    /// Build a Spago workspace or package and rebuild when inputs change.
    Watch(WatchOptions),
    /// Run the language server over standard input and output.
    Lsp(LspOptions),
    /// Print agent skills for using googoo, which match this version.
    Skills(SkillsOptions),
    /// Format a Spago workspace or explicit source files.
    Format(FormatOptions),
    /// Build a Spago package to Go and run it, or with --js run it with Node.js.
    Run {
        #[usage(flatten)]
        options: RunOptions,
    },
    /// Build a Spago package's tests to Go and run them, or with --js test with Node.js.
    Test {
        #[usage(flatten)]
        options: TestOptions,
    },
    /// Manage this installation of googoo.
    #[usage(name = "self")]
    Installation(InstallationOptions),
    /// Compile a Spago workspace from an entry point to a single Go program.
    Go(GoOptions),
}

#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct GoOptions {
    /// Workspace package to compile.
    #[usage(short, long, value_name = "NAME")]
    package: Option<String>,

    /// Qualified entry point. Defaults to Main.main, or without DIR to the one `googoo run`
    /// uses.
    #[usage(long, value_name = "MODULE.NAME")]
    entry: Option<String>,

    /// Directory to write main.go to. Without one, builds the executable that `googoo run`
    /// runs and prints its path.
    #[usage(value_name = "DIR")]
    destination: Option<PathBuf>,

    /// Leaves out of the Go written to DIR the //line comments that make stack traces,
    /// debuggers and profiles point at your .purs files.
    #[usage(long)]
    no_line_directives: bool,

    /// Which Go lines name their .purs line: by default (`every`) a //line comment stands in
    /// front of each statement and declaration, so a debugger such as Delve steps through the
    /// PureScript line by line; `sparse` names only the lines that call a function or can fail,
    /// which is enough for stack traces and profiles.
    #[usage(long, value_enum, value_name = "WHICH", conflicts("--no-line-directives"))]
    line_directives: Option<LineDirectiveChoice>,

    /// `release`, the default, makes the program as fast as the compiler can; `dev` compiles
    /// a quarter faster a program that runs a little slower, with sparse line directives.
    #[usage(long, value_enum, value_name = "MODE")]
    mode: Option<ModeChoice>,

    #[usage(flatten)]
    optimisation: ProfileGuidedOptions,

    /// With DIR, also print how many functions were compiled and what loading and compiling
    /// took.
    #[usage(short, long)]
    verbose: bool,

    /// Print the passes the compiler runs, in order, with whether IRIS_GO_DISABLE may turn
    /// each one off, and compile nothing.
    #[usage(long)]
    list_passes: bool,

    /// Arguments for the --profile run. Defaults to run.execArgs.
    #[usage(double_dash = "required", requires("--profile"))]
    arguments: Vec<String>,
}

#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct ProfileGuidedOptions {
    /// Optimise the executable for this CPU profile (go build -pgo), or `off` to leave out the
    /// one --profile recorded.
    #[usage(long, value_name = "PROFILE")]
    pgo: Option<PathBuf>,

    /// Run the program once while recording a CPU profile, keep it in .spago/go/<package>/
    /// default.pgo and build again optimised for it. Later builds use it until --pgo off.
    #[usage(long, conflicts("--pgo"))]
    profile: bool,
}

impl ProfileGuidedOptions {
    fn pgo(&self) -> iris_go::Pgo {
        match &self.pgo {
            None => iris_go::Pgo::Recorded,
            Some(profile) if profile.as_os_str() == "off" => iris_go::Pgo::Off,
            Some(profile) => iris_go::Pgo::File(profile.clone()),
        }
    }

    fn chosen(&self) -> bool {
        self.pgo.is_some() || self.profile
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, ValueEnum)]
pub enum LineDirectiveChoice {
    /// The lines that call a function or can fail, which traces and profiles show.
    Sparse,
    /// Every statement and declaration.
    Every,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, ValueEnum)]
pub enum ModeChoice {
    /// Compile quickly, for an edit-and-run loop.
    Dev,
    /// Make the program as fast as the compiler can.
    Release,
}

impl ModeChoice {
    /// The mode chosen, or `default` when none was.
    fn or(choice: Option<ModeChoice>, default: iris_go::Mode) -> iris_go::Mode {
        match choice {
            None => default,
            Some(ModeChoice::Dev) => iris_go::Mode::Dev,
            Some(ModeChoice::Release) => iris_go::Mode::Release,
        }
    }
}

/// The mode `googoo run` and `googoo test` compile in unless told: dev, for a quick edit-and-run
/// loop, but release when the run records a CPU profile or is optimised for one, which is about
/// speed.
fn run_mode(choice: Option<ModeChoice>, profiled: bool) -> iris_go::Mode {
    let default = if profiled { iris_go::Mode::Release } else { iris_go::Mode::Dev };
    ModeChoice::or(choice, default)
}

/// What `googoo go` makes: Go sources in a directory with a go.mod, or an executable.
pub enum GoTarget {
    Sources(iris_go::GoConfig),
    Executable(iris_go::ProgramConfig),
    PassList,
}

impl GoOptions {
    pub fn into_target(self) -> Result<GoTarget, String> {
        let version = crate::VERSION.to_string();
        if self.list_passes {
            return Ok(GoTarget::PassList);
        }
        if self.destination.is_some() && self.optimisation.chosen() {
            return Err("--pgo and --profile build the executable, so they take no DIR; build \
                        the Go in DIR with `go build -pgo` yourself"
                .to_string());
        }
        let mode = ModeChoice::or(self.mode, iris_go::Mode::Release);
        Ok(match self.destination {
            Some(destination) => GoTarget::Sources(iris_go::GoConfig {
                package: self.package,
                entry: self.entry.unwrap_or_else(|| "Main.main".to_string()),
                destination,
                version,
                quiet: false,
                verbose: self.verbose,
                line_directives: match (self.no_line_directives, self.line_directives) {
                    (true, _) => None,
                    (false, Some(LineDirectiveChoice::Sparse)) => {
                        Some(iris_go::LineCoverage::Sparse)
                    }
                    (false, Some(LineDirectiveChoice::Every)) => Some(iris_go::LineCoverage::Every),
                    (false, None) => Some(mode.line_coverage()),
                },
                mode,
            }),
            None => GoTarget::Executable(iris_go::ProgramConfig {
                package: self.package,
                entry: self.entry,
                quiet: false,
                version,
                pgo: self.optimisation.pgo(),
                profile: self.optimisation.profile.then_some(self.arguments),
                tests: false,
                mode,
            }),
        })
    }
}

#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct FormatOptions {
    #[usage(arg_group)]
    pub mode: Option<FormatMode>,

    /// Preferred line width. Defaults to 100 columns.
    #[usage(long, value_name = "COLUMNS")]
    pub width: Option<usize>,

    /// Spaces per indentation level. Defaults to 2.
    #[usage(long, value_name = "SPACES")]
    pub indent: Option<usize>,

    /// Use Unicode spellings for built-in operators and forall.
    #[usage(long)]
    pub unicode: bool,

    /// Format only this file, without workspace discovery. Repeat for multiple files; use - for stdin.
    #[usage(long = "file", value_name = "PATH")]
    pub files: Vec<PathBuf>,
}

#[derive(Debug, Clone, Copy, usage::ArgGroup)]
pub enum FormatMode {
    /// Replace files with formatted output. This is the default for workspaces.
    Write,
    /// Report files that are not formatted without changing them.
    Check,
}

pub struct WatchConfig {
    pub project: ProjectConfig,
    pub watch: iris_watch::WatchConfig,
}

#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct NewOptions {
    /// Package name. Defaults to the current directory name.
    #[usage(long, value_name = "NAME")]
    name: Option<String>,
}

impl NewOptions {
    pub fn into_config(self) -> NewConfig {
        NewConfig { name: self.name }
    }
}

#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct AddOptions {
    /// Workspace package whose dependencies should change.
    #[usage(short, long, value_name = "NAME")]
    package: Option<String>,

    /// Add packages as test dependencies.
    #[usage(long)]
    test: bool,

    /// Packages to add.
    #[usage(value_name = "DEPENDENCY", required = true)]
    dependencies: Vec<String>,
}

impl AddOptions {
    pub fn into_config(self) -> AddConfig {
        AddConfig {
            package: self.package,
            dependencies: self.dependencies,
            test_dependencies: self.test,
        }
    }
}

#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct BuildOptions {
    #[usage(flatten)]
    project: ProjectBuildOptions,

    /// Suppress compiler warnings and errors without hiding build progress. Only with --js.
    #[usage(long)]
    no_diagnostics: bool,

    /// Compile the workspace to JavaScript in the output directory instead of building a Go
    /// executable.
    #[usage(long)]
    js: bool,

    /// `release`, the default, makes the executable as fast as the compiler can; `dev` compiles
    /// a quarter faster one that runs a little slower.
    #[usage(long, value_enum, value_name = "MODE", conflicts("--js"), conflicts("--output"))]
    mode: Option<ModeChoice>,
}

/// What `googoo build` builds.
pub enum Build {
    JavaScript(BuildConfig),
    Go(iris_go::ProgramConfig),
}

#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct ProjectBuildOptions {
    /// Workspace package to build.
    #[usage(short, long, value_name = "NAME")]
    package: Option<String>,

    /// Output directory. Defaults to output in the workspace root.
    #[usage(short, long, value_name = "DIR")]
    output: Option<PathBuf>,

    /// Suppress build progress and Spago output.
    #[usage(short, long)]
    quiet: bool,

    /// When to use colors in diagnostics and progress output.
    #[usage(long, value_enum, default = "auto")]
    color: ColorChoice,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, ValueEnum)]
pub enum ColorChoice {
    Auto,
    Always,
    Never,
}

impl BuildOptions {
    /// A Go executable, as `googoo go` builds it, unless --js or --output asks for JavaScript.
    pub fn into_build(self) -> Result<Build, String> {
        if self.js || self.project.output.is_some() {
            return Ok(Build::JavaScript(self.into_config()));
        }
        if self.no_diagnostics {
            return Err("--no-diagnostics is for JavaScript builds, so it needs --js".to_string());
        }
        Ok(Build::Go(iris_go::ProgramConfig {
            package: self.project.package,
            entry: None,
            quiet: self.project.quiet,
            version: crate::VERSION.to_string(),
            pgo: iris_go::Pgo::Recorded,
            profile: None,
            tests: false,
            mode: ModeChoice::or(self.mode, iris_go::Mode::Release),
        }))
    }

    pub fn into_config(self) -> BuildConfig {
        BuildConfig {
            package: self.project.package,
            output: self.project.output,
            quiet: self.project.quiet,
            color: use_color(self.project.color),
            diagnostics: !self.no_diagnostics,
            version: crate::VERSION.to_string(),
            teardown: Teardown::Forget,
        }
    }
}

impl ProjectBuildOptions {
    fn into_project_config(self) -> (ProjectConfig, bool) {
        let project =
            ProjectConfig { package: self.package, output: self.output, quiet: self.quiet };
        (project, use_color(self.color))
    }
}

#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct RunOptions {
    #[usage(flatten)]
    build: ProjectBuildOptions,

    /// Module containing the program entry point.
    #[usage(long, value_name = "MODULE")]
    main: Option<String>,

    /// Run with Node.js instead of compiling to Go.
    #[usage(long, conflicts("--go"))]
    js: bool,

    /// Compile to Go and run the executable, which is what `run` does anyway. Needs Go 1.27 or
    /// later.
    #[usage(long, conflicts("--output"))]
    go: bool,

    /// Qualified entry point, such as Main.main. Defaults to main in --main's module.
    #[usage(long, value_name = "MODULE.NAME", conflicts("--main"), conflicts("--js"))]
    entry: Option<String>,

    #[usage(flatten)]
    optimisation: ProfileGuidedOptions,

    /// `dev`, the default unless --pgo or --profile asks for speed, compiles a quarter faster a
    /// program that runs a little slower, with sparse line directives; `release` makes it as fast
    /// as the compiler can.
    #[usage(long, value_enum, value_name = "MODE", conflicts("--js"), conflicts("--output"))]
    mode: Option<ModeChoice>,

    /// Arguments passed to the program.
    #[usage(double_dash = "required")]
    arguments: Vec<String>,
}

/// How `googoo run` runs the package.
pub enum Run {
    Node(RunConfig),
    Go { config: iris_go::ProgramConfig, arguments: Vec<String> },
}

impl RunOptions {
    pub fn into_run(self) -> Result<Run, String> {
        if !self.js && self.build.output.is_none() {
            let entry = self.entry.or_else(|| self.main.map(|main| format!("{main}.main")));
            let config = iris_go::ProgramConfig {
                package: self.build.package,
                entry,
                quiet: self.build.quiet,
                version: crate::VERSION.to_string(),
                pgo: self.optimisation.pgo(),
                profile: self.optimisation.profile.then(|| self.arguments.clone()),
                tests: false,
                mode: run_mode(self.mode, self.optimisation.chosen()),
            };
            return Ok(Run::Go { config, arguments: self.arguments });
        }
        if self.optimisation.chosen() {
            return Err("--pgo and --profile are for Go, so they don't go with --js".to_string());
        }
        let (project, color) = self.build.into_project_config();
        Ok(Run::Node(RunConfig {
            project,
            color,
            version: crate::VERSION.to_string(),
            main: self.main,
            arguments: self.arguments,
        }))
    }
}

#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct TestOptions {
    #[usage(flatten)]
    build: ProjectBuildOptions,

    /// Module containing the test entry point.
    #[usage(long, value_name = "MODULE")]
    main: Option<String>,

    /// Test with Node.js instead of compiling to Go.
    #[usage(long)]
    js: bool,

    /// `dev`, the default, compiles the tests a quarter faster, into a program that runs a
    /// little slower; `release` compiles them as `googoo build` would.
    #[usage(long, value_enum, value_name = "MODE", conflicts("--js"), conflicts("--output"))]
    mode: Option<ModeChoice>,

    /// Arguments passed to each test program.
    #[usage(double_dash = "required")]
    arguments: Vec<String>,
}

/// How `googoo test` runs the tests.
pub enum Test {
    Node(TestConfig),
    Go { config: iris_go::ProgramConfig, arguments: Vec<String> },
}

impl TestOptions {
    /// The tests on Go, as `googoo run --main Test.Main` runs them, unless --js or --output asks
    /// for Node.js.
    pub fn into_test(self) -> Test {
        if self.js || self.build.output.is_some() {
            return Test::Node(self.into_config());
        }
        let config = iris_go::ProgramConfig {
            package: self.build.package,
            entry: self.main.map(|main| format!("{main}.main")),
            quiet: self.build.quiet,
            version: crate::VERSION.to_string(),
            pgo: iris_go::Pgo::Off,
            profile: None,
            tests: true,
            mode: run_mode(self.mode, false),
        };
        Test::Go { config, arguments: self.arguments }
    }

    fn into_config(self) -> TestConfig {
        let (project, color) = self.build.into_project_config();
        TestConfig {
            project,
            color,
            version: crate::VERSION.to_string(),
            main: self.main,
            arguments: self.arguments,
        }
    }
}

#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct WatchOptions {
    /// Workspace package to build.
    #[usage(short, long, value_name = "NAME")]
    package: Option<String>,

    /// Output directory. Defaults to output in the workspace root.
    #[usage(short, long, value_name = "DIR")]
    output: Option<PathBuf>,

    /// Suppress watch summaries and Spago output.
    #[usage(short, long)]
    quiet: bool,

    /// When to use colors in diagnostics and watch output.
    #[usage(long, value_enum, default = "auto")]
    color: ColorChoice,

    /// Suppress compiler warnings and errors without hiding watch summaries.
    #[usage(long)]
    no_diagnostics: bool,

    #[usage(subcommand)]
    command: Option<WatchCommand>,
}

#[derive(Debug, Subcommands)]
pub enum WatchCommand {
    /// Ask a running `googoo watch` about the project.
    Query(QueryOptions),
    #[usage(help = "Run a type-aware refactoring against a running `googoo watch`.")]
    Refactor(RefactorOptions),
    #[usage(
        help = "Serve the queries and refactorings as MCP tools over standard input and output."
    )]
    Mcp(McpOptions),
}

#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct McpOptions {
    #[usage(
        short,
        long,
        value_name = "DIR",
        help = "Output directory of the watcher. Defaults to output in the workspace root."
    )]
    pub output: Option<PathBuf>,
}

#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct RefactorOptions {
    #[usage(
        short,
        long,
        value_name = "DIR",
        help = "Output directory of the watcher. Defaults to output in the workspace root."
    )]
    pub output: Option<PathBuf>,

    #[usage(long, help = "Print planned changes as a unified diff without modifying files.")]
    pub preview: bool,

    #[usage(long, help = "Print the watcher's response as JSON.")]
    pub json: bool,

    #[usage(subcommand)]
    pub refactor: RefactorCommand,
}

#[derive(Debug, Subcommands)]
pub enum RefactorCommand {
    #[usage(help = "Add type signatures to let and where bindings.")]
    LetSignatures(OptionalQueryName),
}

impl RefactorCommand {
    pub fn has_module(&self) -> bool {
        match self {
            RefactorCommand::LetSignatures(OptionalQueryName { name }) => name.is_some(),
        }
    }

    pub fn into_query(self) -> Query {
        match self {
            RefactorCommand::LetSignatures(OptionalQueryName { name }) => {
                Query::Refactor { refactor: RefactorKind::LetSignatures, module: name }
            }
        }
    }
}

#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct QueryOptions {
    /// Output directory of the watcher. Defaults to output in the workspace root.
    #[usage(short, long, value_name = "DIR")]
    pub output: Option<PathBuf>,

    /// Print the watcher's response as JSON.
    #[usage(long)]
    pub json: bool,

    #[usage(subcommand)]
    pub query: QueryCommand,
}

#[derive(Debug, Subcommands)]
pub enum QueryCommand {
    /// Rescan sources, rebuild if anything changed, and report the build outcome.
    Wait {},
    /// Print the signature of a value, or the kind of a type or class.
    Signature(ItemQuery),
    /// Print a module's exports with their signatures and documentation.
    Module(QueryName),
    /// Print where a value, type, or class is declared.
    Definition(ItemQuery),
    /// Print where a value, type, or class is used.
    References(ItemQuery),
    /// Print the modules that import a module, directly or through other modules.
    Dependents(QueryName),
    /// Print the instances of a class, or the instances whose head mentions a type.
    Instances(InstancesQuery),
    /// Print the declarations whose names match a pattern, best matches first.
    Search(SearchQuery),
    /// Print the diagnostics of one module, or of every module.
    Diagnostics(OptionalQueryName),
    /// Print the JavaScript generated for a module.
    Javascript(QueryName),
}

#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct QueryName {
    /// Qualified name, such as Data.Maybe.fromMaybe or Data.Maybe.
    #[usage(value_name = "NAME")]
    name: String,
}

#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct SearchQuery {
    /// Part of a name, such as foldl or fromMay; letters may be skipped.
    #[usage(value_name = "PATTERN")]
    pattern: String,
}

#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct InstancesQuery {
    #[usage(subcommand)]
    search: InstancesCommand,
}

#[derive(Debug, Subcommands)]
pub enum InstancesCommand {
    /// The instances of a class.
    Class(QueryName),
    /// The instances whose head mentions a type, whatever their class.
    Type(QueryName),
}

/// A query about an item, answered for both the value and the type or class with that name
/// unless a namespace subcommand selects one.
#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct ItemQuery {
    /// Qualified name, such as Data.Maybe.fromMaybe or Data.Maybe.Maybe.
    #[usage(value_name = "NAME")]
    name: Option<String>,

    #[usage(subcommand)]
    namespace: Option<NamespaceCommand>,
}

#[derive(Debug, Subcommands)]
pub enum NamespaceCommand {
    /// Only the value with this name, such as a function or a data constructor.
    Value(QueryName),
    /// Only the type or class with this name.
    Type(QueryName),
}

#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct OptionalQueryName {
    /// Module name, such as Data.Maybe.
    #[usage(value_name = "MODULE")]
    name: Option<String>,
}

impl QueryCommand {
    /// The query the watcher receives, or why the arguments do not form one.
    pub fn into_query(self) -> Result<Query, String> {
        let query = match self {
            QueryCommand::Wait {} => Query::Wait,
            QueryCommand::Signature(item) => {
                let (name, namespace) = item.into_parts()?;
                Query::Signature { name, namespace }
            }
            QueryCommand::Module(QueryName { name }) => Query::Module { name },
            QueryCommand::Definition(item) => {
                let (name, namespace) = item.into_parts()?;
                Query::Definition { name, namespace }
            }
            QueryCommand::References(item) => {
                let (name, namespace) = item.into_parts()?;
                Query::References { name, namespace }
            }
            QueryCommand::Dependents(QueryName { name }) => Query::Dependents { name },
            QueryCommand::Instances(InstancesQuery { search }) => match search {
                InstancesCommand::Class(QueryName { name }) => {
                    Query::Instances { name, search: InstanceSearch::Class }
                }
                InstancesCommand::Type(QueryName { name }) => {
                    Query::Instances { name, search: InstanceSearch::Type }
                }
            },
            QueryCommand::Search(SearchQuery { pattern }) => Query::Search { pattern },
            QueryCommand::Diagnostics(OptionalQueryName { name }) => Query::Diagnostics { name },
            QueryCommand::Javascript(QueryName { name }) => Query::Javascript { name },
        };
        Ok(query)
    }
}

impl ItemQuery {
    fn into_parts(self) -> Result<(String, Option<Namespace>), String> {
        match (self.name, self.namespace) {
            (Some(name), None) => Ok((name, None)),
            (None, Some(NamespaceCommand::Value(QueryName { name }))) => {
                Ok((name, Some(Namespace::Value)))
            }
            (None, Some(NamespaceCommand::Type(QueryName { name }))) => {
                Ok((name, Some(Namespace::Type)))
            }
            (None, None) => Err("expected a qualified name, or `value` or `type` and one".into()),
            (Some(name), Some(_)) => {
                Err(format!("`{name}` must come after the namespace, not before it"))
            }
        }
    }
}

impl WatchOptions {
    /// Takes `googoo watch query`'s options. A query without its own `--output` reads the one given
    /// to `googoo watch`, so a watcher's command line still finds it with `query` appended.
    pub fn take_command(&mut self) -> Option<WatchCommand> {
        let mut command = self.command.take()?;
        let inherited_output = self.output.take();
        match &mut command {
            WatchCommand::Query(query) => {
                query.output = query.output.take().or(inherited_output);
            }
            WatchCommand::Refactor(refactor) => {
                refactor.output = refactor.output.take().or(inherited_output);
            }
            WatchCommand::Mcp(mcp) => {
                mcp.output = mcp.output.take().or(inherited_output);
            }
        }
        Some(command)
    }

    pub fn into_config(self) -> WatchConfig {
        WatchConfig {
            project: ProjectConfig {
                package: self.package,
                output: self.output,
                quiet: self.quiet,
            },
            watch: iris_watch::WatchConfig {
                quiet: self.quiet,
                color: use_color(self.color),
                diagnostics: !self.no_diagnostics,
                version: crate::VERSION.to_string(),
            },
        }
    }
}

#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct SkillsOptions {
    #[usage(subcommand)]
    pub command: Option<SkillsCommand>,
}

#[derive(Debug, Subcommands)]
pub enum SkillsCommand {
    /// List the skills with their descriptions. This is the default.
    List {},
    /// Print a skill.
    Get(SkillName),
}

#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct SkillName {
    /// Skill name, as listed by `googoo skills list`.
    #[usage(value_name = "NAME")]
    pub name: String,
}

#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct InstallationOptions {
    #[usage(subcommand)]
    pub command: InstallationCommand,
}

#[derive(Debug, Subcommands)]
pub enum InstallationCommand {
    /// Replace this googoo with a published release.
    Update(UpdateOptions),
}

#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct UpdateOptions {
    /// Release to install, such as v0.1.6. Defaults to the latest release on this googoo's channel.
    #[usage(value_name = "VERSION", conflicts("--stable", "--canary", "--check"))]
    version: Option<String>,

    #[usage(arg_group)]
    channel: Option<ChannelOption>,

    /// Report whether another release is available without installing it. Exits with 100 when
    /// one is.
    #[usage(long)]
    pub check: bool,
}

#[derive(Debug, Clone, Copy, usage::ArgGroup)]
pub enum ChannelOption {
    /// Follow stable releases. This is the default for stable releases.
    Stable,
    /// Follow canary builds of the main branch. This is the default for canary builds.
    Canary,
}

impl UpdateOptions {
    pub fn into_config(self) -> SelfUpdateConfig {
        let channel = self.channel.map(|channel| match channel {
            ChannelOption::Stable => Channel::Stable,
            ChannelOption::Canary => Channel::Canary,
        });
        SelfUpdateConfig { current: crate::VERSION.to_string(), version: self.version, channel }
    }
}

#[derive(Debug, Args)]
#[usage(args_override_self = false)]
pub struct LspOptions {
    /// Use standard input and output for LSP transport.
    #[usage(long)]
    stdio: bool,

    /// Log level for the query engine.
    #[usage(
        long,
        value_name = "LEVEL",
        default = "off",
        choices("off", "error", "warn", "info", "debug", "trace")
    )]
    query_log: LevelFilter,

    /// Log level for the type checker.
    #[usage(
        long,
        value_name = "LEVEL",
        default = "off",
        choices("off", "error", "warn", "info", "debug", "trace")
    )]
    checking_log: LevelFilter,

    /// Log level for the language server.
    #[usage(
        long,
        value_name = "LEVEL",
        default = "info",
        choices("off", "error", "warn", "info", "debug", "trace")
    )]
    lsp_log: LevelFilter,
}

impl LspOptions {
    pub fn into_config(self) -> LoggingFilters {
        LoggingFilters { query: self.query_log, checking: self.checking_log, lsp: self.lsp_log }
    }
}

fn use_color(choice: ColorChoice) -> bool {
    match choice {
        ColorChoice::Auto => {
            let no_color = env::var_os("NO_COLOR").is_some_and(|value| !value.is_empty());
            io::stderr().is_terminal() && !no_color
        }
        ColorChoice::Always => true,
        ColorChoice::Never => false,
    }
}

impl Program {
    pub fn parse_with_diagnostics() -> Program {
        let arguments = std::env::args_os().collect_vec();
        let arguments = arguments.iter().map(|argument| argument.as_os_str()).collect_vec();
        match Program::try_parse_from(&arguments) {
            Ok(program) => program,
            Err(usage::Error::Help { cmd, long }) => {
                let page = usage::help::render_styled(
                    Program::spec(),
                    cmd,
                    long,
                    usage::help::Style::auto(),
                );
                print!("{}", page.unwrap_or_default());
                std::process::exit(0);
            }
            Err(usage::Error::HelpAll { cmd }) => {
                let page = usage::help::render_all_styled(
                    Program::spec(),
                    cmd,
                    usage::help::Style::auto(),
                );
                print!("{}", page.unwrap_or_default());
                std::process::exit(0);
            }
            Err(usage::Error::Version { .. }) => {
                println!("googoo {}", crate::VERSION);
                std::process::exit(0);
            }
            Err(error) => {
                report_error(&arguments, error);
                std::process::exit(2);
            }
        }
    }
}

fn report_error(arguments: &[&OsStr], error: usage::Error) {
    let report = usage::diagnostic::report(Program::spec(), &arguments[1..], &error);
    eprint!("{}", report.rendered);
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn maps_build_options_to_configuration() {
        let Ok(Build::JavaScript(config)) =
            build(&["build", "--js", "--quiet", "--no-diagnostics"]).into_build()
        else {
            panic!("invariant violated: expected a JavaScript build");
        };

        assert!(config.quiet);
        assert!(!config.diagnostics);
    }

    #[test]
    fn builds_go_unless_javascript_is_asked_for() {
        assert!(matches!(build(&["build"]).into_build(), Ok(Build::Go(_))));
        assert!(matches!(
            build(&["build", "--output", "js"]).into_build(),
            Ok(Build::JavaScript(_))
        ));
        assert!(build(&["build", "--no-diagnostics"]).into_build().is_err());
    }

    #[test]
    fn tests_on_go_unless_node_is_asked_for() {
        assert!(matches!(test(&["test"]).into_test(), Test::Go { .. }));
        assert!(matches!(test(&["test", "--js"]).into_test(), Test::Node(_)));
    }

    #[test]
    fn go_lists_the_passes_instead_of_compiling() {
        let Command::Go(options) = parse(&["go", "--list-passes", "out"]).command else {
            panic!("invariant violated: expected go command");
        };
        assert!(matches!(options.into_target(), Ok(GoTarget::PassList)));
    }

    fn build(arguments: &[&str]) -> BuildOptions {
        match parse(arguments).command {
            Command::Build(options) => options,
            _ => panic!("invariant violated: expected build command"),
        }
    }

    fn test(arguments: &[&str]) -> TestOptions {
        match parse(arguments).command {
            Command::Test { options } => options,
            _ => panic!("invariant violated: expected test command"),
        }
    }

    fn parse(arguments: &[&str]) -> Program {
        let arguments = std::iter::once("googoo").chain(arguments.iter().copied());
        let arguments = arguments.map(OsStr::new).collect_vec();
        Program::try_parse_from(&arguments).unwrap()
    }
}
