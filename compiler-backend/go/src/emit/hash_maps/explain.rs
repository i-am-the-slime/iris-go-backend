//! `IRIS_GO_EXPLAIN=path`: why each map stays the persistent tree.
//!
//! The webs ([`super::Webs`]) note, wherever they make a node a tree, what made it one: a
//! [`Reason`], the code it happened at, and how the reason reached the web ([`How`]): directly,
//! by a tree flowing in from another web, or by a conversion that the web could not afford. Once
//! the webs are decided, every web that some map operation reads or writes is written as one
//! line of the file, with its representation and, when that is the tree, the first reason that
//! made it one. A map type that never gets a web, because its key is no Go key or the program
//! keeps it in a cell or takes its tree apart itself, is a line of its own, of the
//! [`Container::Type`] kind.
//!
//! The file is tab-separated, one header line then one line per web:
//!
//! `container representation reason how web binding operations at detail via`
//!
//! - `container`: `map`, `object` (a `Foreign.Object`), `array` (an array a web holds maps of),
//!   or `type` for a map type that has no web;
//! - `representation`: `go-map`, `ordered` (the B-tree changed in place) or `tree`;
//! - `reason` and `how`: the names of a [`Reason`] and a [`How`], `-` for a native web;
//! - `web` and `binding`: the function, written place and PureScript local of the first map
//!   operation of the web;
//! - `operations`: the map operations the web calls;
//! - `at` and `detail`: where the reason is, and what it is there;
//! - `via`: where it reached this web, for a reason that did not start in it.
//!
//! Places are `Module.function@Module:line:column`; a place whose source the compilation does not
//! see has its byte offset instead of the line. Nothing is noted, and no name is spelled, without
//! the variable.

use std::rc::Rc;
use std::sync::Arc;

use files::FileId;
use rustc_hash::{FxHashMap, FxHashSet};
use smol_str::SmolStr;

use super::uniqueness::Scope;
use super::{
    ConvertedSlot, Decided, Flow, Node, Representation, Settled, SoftEdge, WebSite, Webs,
    pattern_locals,
};
use crate::monomorphic::traversal::{for_each_child, visit};
use crate::monomorphic::{
    Expression, ExpressionKind, Function, FunctionId, FunctionSpelling, Guard, Guarded, Local,
    LocalId, Program, SourcePosition,
};
use crate::monotype::{Monotype, MonotypeId, Monotypes};

/// What a compilation that explains its maps knows that the webs do not.
#[derive(Clone, Copy, Debug, Default)]
pub(crate) struct Explaining {
    /// The file of `Data.Map.Internal`, whose functions that are no Go map operation take the
    /// tree apart.
    pub(crate) map_module: Option<FileId>,
}

macro_rules! named {
    ($(#[$meta:meta])* $vis:vis enum $name:ident { $($(#[doc = $doc:literal])+ $variant:ident = $text:literal,)+ }) => {
        $(#[$meta])*
        $vis enum $name {
            $($(#[doc = $doc])+ $variant,)+
        }

        impl $name {
            #[cfg(test)]
            pub(crate) const ALL: &[$name] = &[$($name::$variant,)+];

            pub(crate) fn name(self) -> &'static str {
                match self {
                    $($name::$variant => $text,)+
                }
            }
        }
    };
}

named! {
    /// What first made a map the tree, where it started: a small fixed set, so that a census of
    /// many programs can count them.
    #[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
    pub(crate) enum Reason {
        /// A `Data.Map` function that no Go map does, such as `union`, `keys` or `fromFoldable`,
        /// takes the tree apart, or the map type is never built by an operation that a Go map does.
        UnsupportedOperation = "unsupported-operation",
        /// The key's `Ord` is not Go's `==` and sort.
        KeyNotHashable = "key-not-hashable",
        /// The program builds or takes apart the map's tree itself, or shows it as a tree.
        TreeBuiltByHand = "tree-built-by-hand",
        /// The program keeps maps of the type in a `Ref` or a mutable array.
        InMutableCell = "in-mutable-cell",
        /// A local holding the map uses it again after handing it on, or reads it after the next
        /// version was made of it.
        SharedUse = "shared-use",
        /// A closure captures the map, or a fold's step closes over it.
        CapturedByClosure = "captured-by-closure",
        /// The map comes from or goes to code that the webs do not follow: a function used as a
        /// value or partly applied, a closure's parameter, a computed function's call.
        UnknownCode = "unknown-code",
        /// A top-level constant, one value that every use shares.
        Constant = "constant",
        /// A foreign function or an effect gives or takes the map.
        ForeignOrEffect = "foreign-or-effect",
        /// The map is stored in, or bound from, a sum type, an array, a named pattern or a value of
        /// another type that is not owned field by field.
        StoredInContainer = "stored-in-container",
        /// The map holds maps, or is held by a map, whose entries its walks hand out.
        NestedMaps = "nested-maps",
        /// The program matches on the map outside `Data.Map`.
        MatchedAsTree = "matched-as-tree",
        /// The map goes where only a tree may go: an expression whose value the webs do not
        /// follow, such as an argument of a function they know nothing of.
        Escapes = "escapes",
        /// The map is only filtered or mapped into maps that are trees or need no Go map.
        OnlyCopied = "only-copied",
        /// The map, which nothing writes, and the maps it is handed to, filtered or mapped into
        /// would be sorted into trees in several places, more than their lookups repay.
        SortedAgain = "sorted-again",
        /// The map is made, but no operation that a Go map does reads or writes it before it goes
        /// where only a tree may go.
        NoGoMapUse = "no-go-map-use",
        /// None of the above was noted: a gap of this diagnostic.
        Unexplained = "unexplained",
    }
}

named! {
    /// How a [`Reason`] reached the web it made a tree.
    #[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
    pub(crate) enum How {
        /// The reason is in the web itself.
        Direct = "direct",
        /// A tree flows into the web from another one, which the reason made a tree.
        FlowsIn = "flows-in",
        /// The web would be converted to or from a tree in code that runs repeatedly.
        ConvertsInLoop = "converts-in-loop",
        /// The web is converted to a tree and then still written or handed on.
        ConvertedThenUsed = "converted-then-used",
        /// The web is only filtered or mapped into trees.
        CopiedIntoTree = "copied-into-tree",
    }
}

/// A place in the program: the function, where it is written, and the PureScript local there.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub(crate) struct Site {
    pub(crate) function: SmolStr,
    pub(crate) origin: Option<FileId>,
    pub(crate) position: Option<SourcePosition>,
    pub(crate) binding: Option<SmolStr>,
    pub(crate) detail: Option<SmolStr>,
}

/// Why a web is a tree.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Explained {
    pub(crate) reason: Reason,
    pub(crate) how: How,
    pub(crate) at: Site,
    pub(crate) via: Option<Site>,
}

/// A tree's explanation, where one is noted.
pub(crate) type Why = Option<Rc<Explained>>;

impl Explained {
    pub(crate) fn direct(reason: Reason, at: Site) -> Rc<Explained> {
        Rc::new(Explained { reason, how: How::Direct, at, via: None })
    }

    /// The same reason, reaching another web `how`, by way of `via`.
    pub(crate) fn reaching(&self, how: How, via: Option<Site>) -> Rc<Explained> {
        Rc::new(Explained { reason: self.reason, how, at: self.at.clone(), via })
    }
}

/// What a web holds.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Container {
    Map,
    Object,
    Array,
    /// A map type that has no web.
    Type,
}

impl Container {
    fn name(self) -> &'static str {
        match self {
            Container::Map => "map",
            Container::Object => "object",
            Container::Array => "array",
            Container::Type => "type",
        }
    }
}

/// One line of the file: a web, or a map type that has none.
#[derive(Clone, Debug)]
pub(crate) struct Line {
    pub(crate) container: Container,
    pub(crate) representation: &'static str,
    pub(crate) explained: Why,
    pub(crate) web: Site,
    /// The PureScript names of the map operations the web calls.
    pub(crate) operations: Vec<SmolStr>,
    /// The names of the functions of those operations, as the kept operations know them.
    pub(crate) operation_functions: Vec<SmolStr>,
}

/// The PureScript name of a function of the program, or its own name where it has none.
pub(crate) fn spelled(program: &Program, monotypes: &Monotypes, id: FunctionId) -> SmolStr {
    spelled_name(monotypes, &program.function(id).name)
}

fn spelled_name(monotypes: &Monotypes, name: &SmolStr) -> SmolStr {
    let base = name.strip_suffix(super::HASHED).unwrap_or(name);
    match monotypes.function_spellings.get(base) {
        Some(FunctionSpelling::Specialized { name, .. }) => name.clone(),
        Some(FunctionSpelling::Lifted { parent, local }) => {
            SmolStr::new(format!("{}.{local}", spelled_name(monotypes, parent)))
        }
        _ => SmolStr::new(base),
    }
}

/// The expression whose child `at` is, in `body`.
pub(crate) fn parent_of(body: &Expression, at: *const Expression) -> Option<&Expression> {
    let mut found = None;
    find_parent(body, at, &mut found);
    found
}

fn find_parent<'p>(
    expression: &'p Expression,
    at: *const Expression,
    found: &mut Option<&'p Expression>,
) {
    for_each_child(expression, &mut |child| {
        if found.is_some() {
            return;
        }
        if std::ptr::eq(child, at) {
            *found = Some(expression);
        } else {
            find_parent(child, at, found);
        }
    });
}

/// The name of the kind of an expression, for a detail.
pub(crate) fn kind_name(expression: &Expression) -> &'static str {
    match &expression.kind {
        ExpressionKind::Literal(_) => "literal",
        ExpressionKind::Array(_) => "array",
        ExpressionKind::Record(_) => "record",
        ExpressionKind::Access { .. } => "field read",
        ExpressionKind::Update { .. } => "record update",
        ExpressionKind::Local(_) => "local",
        ExpressionKind::Function(_) => "function",
        ExpressionKind::Construct { .. } => "constructor",
        ExpressionKind::Foreign { .. } => "foreign",
        ExpressionKind::Apply { .. } => "call",
        ExpressionKind::Lambda { .. } => "closure",
        ExpressionKind::Coerce(_) => "coercion",
        ExpressionKind::Let { .. } => "let",
        ExpressionKind::If { .. } => "if",
        ExpressionKind::Case { .. } => "case",
        ExpressionKind::EffectPure(_) | ExpressionKind::EffectBind { .. } => "effect",
        _ => "expression",
    }
}

/// The name of a foreign, for a detail.
pub(crate) fn foreign_name(foreign: &crate::foreign::Foreign) -> String {
    use crate::foreign::Foreign;
    match foreign {
        Foreign::Call { function, .. }
        | Foreign::Perform { function, .. }
        | Foreign::Constant(function) => function.name.to_string(),
        other => {
            let spelled = format!("{other:?}");
            let end = spelled.find([' ', '(', '{']).unwrap_or(spelled.len());
            spelled[..end].to_string()
        }
    }
}

/// The file: a header, then each line in the order given.
pub(crate) fn render(
    lines: &[Line],
    module_name: impl Fn(FileId) -> Option<String>,
    mut content: impl FnMut(FileId) -> Option<Arc<str>>,
) -> String {
    let mut sources: FxHashMap<FileId, Option<Vec<u32>>> = FxHashMap::default();
    let mut place = |site: &Site| -> String {
        let module = site.origin.and_then(&module_name);
        let mut place = match module {
            Some(module) => format!("{module}.{}", site.function),
            None => site.function.to_string(),
        };
        if let Some(position) = site.position {
            let starts = sources.entry(position.file).or_insert_with(|| {
                let text = content(position.file)?;
                let starts =
                    std::iter::once(0).chain(text.match_indices('\n').map(|(at, _)| at as u32 + 1));
                Some(starts.collect())
            });
            let module = module_name(position.file).unwrap_or_else(|| "?".to_string());
            match starts {
                Some(starts) => {
                    let line = starts.partition_point(|&start| start <= position.offset);
                    let column = position.offset - starts[line - 1] + 1;
                    place.push_str(&format!("@{module}:{line}:{column}"));
                }
                None => place.push_str(&format!("@{module}+{}", position.offset)),
            }
        }
        place
    };
    let mut file = String::from(
        "container\trepresentation\treason\thow\tweb\tbinding\toperations\tat\tdetail\tvia\n",
    );
    for line in lines {
        let binding = line.web.binding.as_deref().unwrap_or("-");
        let operations = match line.operations.is_empty() {
            true => "-".to_string(),
            false => line.operations.join(","),
        };
        let web = place(&line.web);
        let (reason, how, at, detail, via) = match &line.explained {
            None if line.representation == "tree" => {
                (Reason::Unexplained.name(), "-", "-".to_string(), "-".to_string(), "-".to_string())
            }
            None => ("-", "-", "-".to_string(), "-".to_string(), "-".to_string()),
            Some(explained) => {
                let mut at = place(&explained.at);
                if let Some(binding) = &explained.at.binding {
                    at.push_str(&format!(" `{binding}`"));
                }
                let detail = explained.at.detail.as_deref().unwrap_or("-").to_string();
                let via = match &explained.via {
                    None => "-".to_string(),
                    Some(via) => {
                        let mut text = place(via);
                        if let Some(binding) = &via.binding {
                            text.push_str(&format!(" `{binding}`"));
                        }
                        if let Some(detail) = &via.detail {
                            text.push_str(&format!(": {detail}"));
                        }
                        text
                    }
                };
                (explained.reason.name(), explained.how.name(), at, detail, via)
            }
        };
        let fields = [
            line.container.name(),
            line.representation,
            reason,
            how,
            &web,
            binding,
            &operations,
            &at,
            &detail,
            &via,
        ];
        let fields: Vec<String> =
            fields.iter().map(|field| field.replace(['\t', '\n'], " ")).collect();
        file.push_str(&fields.join("\t"));
        file.push('\n');
    }
    file
}

impl<'p> Webs<'p> {
    /// Why a tree is one: `reason` at `at`, in the function being found, for the local
    /// `binding`; nothing when not explaining. A tree made in the code of a function of
    /// `Data.Map.Internal`, which no Go map does where it is called, is made by that function.
    pub(super) fn because(
        &self,
        reason: Reason,
        at: Option<&Expression>,
        binding: Option<&Local>,
        detail: &str,
    ) -> Why {
        self.because_with(reason, at, binding, || detail.to_string())
    }

    /// [`Webs::because`], with a detail spelled only when explaining.
    pub(super) fn because_with(
        &self,
        reason: Reason,
        at: Option<&Expression>,
        binding: Option<&Local>,
        detail: impl FnOnce() -> String,
    ) -> Why {
        let explaining = self.explaining?;
        let binding = binding.map(|local| local.name.clone());
        let mut site = self.site(self.current, at, binding);
        let mut reason = reason;
        let mut detail = detail();
        if let Some(map_module) = explaining.map_module {
            let program = self.program;
            let in_map_module =
                self.current.is_some_and(|id| program.function(id).origin == Some(map_module));
            let from_map_module =
                at.and_then(|at| at.position).is_some_and(|position| position.file == map_module);
            if in_map_module {
                reason = Reason::UnsupportedOperation;
                detail = format!("`{}` of Data.Map takes the tree apart: {detail}", site.function);
            } else if from_map_module {
                reason = Reason::UnsupportedOperation;
                detail = format!("code of Data.Map takes the tree apart: {detail}");
            }
        }
        site.detail = Some(SmolStr::new(detail));
        Some(Explained::direct(reason, site))
    }

    /// The place of `at` in `function`, or of the function where `at` has no place.
    pub(super) fn site(
        &self,
        function: Option<FunctionId>,
        at: Option<&Expression>,
        binding: Option<SmolStr>,
    ) -> Site {
        let program = self.program;
        let (name, origin, position) = match function {
            Some(id) => {
                let function = program.function(id);
                let name = spelled(program, self.monotypes, id);
                (name, function.origin, function.position)
            }
            None => (SmolStr::new("?"), None, None),
        };
        let position = at.and_then(|at| at.position).or(position);
        Site { function: name, origin, position, binding, detail: None }
    }

    /// The place of an expression the webs met, with a detail.
    pub(super) fn site_of_expression(&self, at: *const Expression, detail: &str) -> Site {
        // SAFETY: the program is borrowed for the whole analysis, and `at` is in it.
        let expression = unsafe { &*at };
        let function = self.expression_functions.get(&at).copied();
        let binding = match expression.kind {
            ExpressionKind::Local(id) => self.local_names.get(&id).cloned(),
            _ => None,
        };
        let mut site = self.site(function, Some(expression), binding);
        site.detail = Some(SmolStr::new(detail));
        site
    }

    /// Notes the names of the locals a function binds, and that the expressions found next are
    /// in it, when explaining.
    pub(super) fn enter(&mut self, id: FunctionId, function: &'p Function) {
        if self.explaining.is_none() {
            return;
        }
        self.current = Some(id);
        let names = &mut self.local_names;
        let mut note = |local: &Local| {
            names.insert(local.id, local.name.clone());
        };
        function.parameters.iter().for_each(&mut note);
        visit(&function.body, &mut |expression| match &expression.kind {
            ExpressionKind::Let { bindings, .. } => {
                bindings.iter().for_each(|binding| note(&binding.local));
            }
            ExpressionKind::Lambda { parameters, .. } => parameters.iter().for_each(&mut note),
            ExpressionKind::EffectBind { local, .. }
            | ExpressionKind::EffectEach { element: local, .. } => note(local),
            ExpressionKind::Case { alternatives, .. } => {
                let mut locals = vec![];
                for alternative in alternatives.iter() {
                    for pattern in &alternative.patterns {
                        pattern_locals(pattern, &mut locals);
                    }
                    if let Guarded::Guards(branches) = &alternative.body {
                        for guard in branches.iter().flat_map(|branch| &branch.guards) {
                            if let Guard::Pattern { pattern, .. } = guard {
                                pattern_locals(pattern, &mut locals);
                            }
                        }
                    }
                }
                locals.into_iter().for_each(&mut note);
            }
            _ => {}
        });
    }

    /// Notes where a map operation is called on the map at `node`, for its web's line.
    pub(super) fn note_site(
        &mut self,
        node: Node,
        operation: Result<FunctionId, SmolStr>,
        call: &Expression,
        map: Option<&Expression>,
    ) {
        if self.explaining.is_none() {
            return;
        }
        let binding = match map.map(|map| &map.kind) {
            Some(ExpressionKind::Local(id)) => self.local_names.get(id).cloned(),
            _ => None,
        };
        let site = self.site(self.current, Some(call), binding);
        let map = map.map_or(call.monotype, |map| map.monotype);
        self.web_sites.push(WebSite { node, operation, map, site });
    }

    /// Why a map that goes where only a tree may go, at `at`, must be the tree there: what the
    /// expression around it does with it.
    pub(super) fn escape_why(&self, at: *const Expression) -> Why {
        self.explaining?;
        let program = self.program;
        let function = self.expression_functions.get(&at).copied();
        let parent = function.and_then(|id| parent_of(&program.function(id).body, at));
        let name = |id: FunctionId| spelled(program, self.monotypes, id);
        let (reason, detail) = match parent.map(|parent| &parent.kind) {
            None => (Reason::Escapes, "answered by a function whose result is a tree".to_string()),
            Some(ExpressionKind::Apply { function, .. }) => match function.kind {
                ExpressionKind::Function(id) => match self.operations.get(&id) {
                    Some(operation) if operation.reads_order() => (
                        Reason::UnsupportedOperation,
                        format!("`{}` asks a Go map for its order", name(id)),
                    ),
                    _ => (
                        Reason::UnknownCode,
                        format!("passed to `{}`, partly applied or not followed", name(id)),
                    ),
                },
                _ => (Reason::UnknownCode, "passed to a computed function".to_string()),
            },
            Some(ExpressionKind::Foreign { foreign, .. }) => (
                Reason::ForeignOrEffect,
                format!("passed to the foreign `{}`", foreign_name(foreign)),
            ),
            Some(
                ExpressionKind::Array(_)
                | ExpressionKind::Construct { .. }
                | ExpressionKind::Record(_)
                | ExpressionKind::Update { .. },
            ) => {
                let parent = parent.map_or("expression", kind_name);
                (Reason::StoredInContainer, format!("stored in a {parent} that is not owned"))
            }
            Some(ExpressionKind::Lambda { .. }) => {
                (Reason::CapturedByClosure, "answered by a closure".to_string())
            }
            Some(_) => {
                let parent = parent.map_or("expression", kind_name);
                (Reason::Escapes, format!("used by a {parent} that keeps it"))
            }
        };
        let mut site = self.site_of_expression(at, "");
        site.detail = Some(SmolStr::new(detail));
        Some(Explained::direct(reason, site))
    }

    /// Why a local that holds maps is not linear: a closure that captures it, or a second use.
    pub(super) fn nonlinear_why(&self, local: &Local, scope: Scope<'_>) -> Why {
        self.explaining?;
        let mut uses = Uses { local: local.id, found: vec![], captured: None };
        for expression in scope.expressions() {
            uses.of(expression, None, expression.position.map(|_| expression), false);
        }
        if let Some(closure) = uses.captured {
            return self.because(
                Reason::CapturedByClosure,
                Some(closure),
                Some(local),
                "captured by a closure",
            );
        }
        let program = self.program;
        let users: Vec<String> = uses
            .found
            .iter()
            .map(|&(_, user)| match user.map(|user| &user.kind) {
                Some(ExpressionKind::Apply { function, .. }) => match function.kind {
                    ExpressionKind::Function(id) => {
                        format!("`{}`", spelled(program, self.monotypes, id))
                    }
                    _ => "a computed function".to_string(),
                },
                Some(ExpressionKind::Foreign { foreign, .. }) => {
                    format!("`{}`", foreign_name(foreign))
                }
                Some(_) => format!("a {}", user.map_or("expression", kind_name)),
                None => "the result".to_string(),
            })
            .collect();
        let at = uses.found.get(1).or(uses.found.first()).and_then(|&(at, _)| at);
        self.because_with(Reason::SharedUse, at, Some(local), || {
            format!(
                "used {} times, by {}: a use that is not a read hands it on before another",
                users.len(),
                users.join(", ")
            )
        })
    }

    /// Why the web at `root`, whose `local` is not linear once some of its versions are
    /// converted to trees, is a tree: what the first such conversion converts it for.
    pub(super) fn converted_then_used(&self, settled: &Settled, root: Node, local: LocalId) -> Why {
        self.explaining?;
        let conversion = settled
            .converted_slots
            .iter()
            .filter(|converted| !converted.into_native && self.found_root(converted.from) == root)
            .min_by_key(|converted| position_key(converted.at));
        let binding = self.local_names.get(&local).cloned();
        let Some(converted) = conversion else {
            let mut site = self.site(None, None, binding);
            site.detail = Some(SmolStr::new("converted to a tree, then still used"));
            return Some(Explained::direct(Reason::Unexplained, site));
        };
        let mut via =
            self.site_of_expression(converted.at, "converted to a tree here, then still used");
        via.binding = binding;
        self.conversion_why(settled, converted, How::ConvertedThenUsed, Some(via))
    }

    /// Why a conversion is needed, reaching a web `how`: the reason of its tree side.
    pub(super) fn conversion_why(
        &self,
        settled: &Settled,
        converted: &ConvertedSlot,
        how: How,
        via: Option<Site>,
    ) -> Why {
        self.explaining?;
        let via = via.unwrap_or_else(|| {
            self.site_of_expression(converted.at, "converted between a tree and a Go map here")
        });
        let tree_side = if converted.escaped {
            self.escape_why(converted.at)
        } else if converted.into_native {
            settled.why[self.found_root(converted.from)].clone()
        } else {
            settled.why[self.found_root(converted.to)].clone()
        };
        let tree_side = tree_side.unwrap_or_else(|| {
            let mut site = via.clone();
            site.detail = Some(SmolStr::new("the other side of the conversion is a tree"));
            Explained::direct(Reason::Unexplained, site)
        });
        Some(tree_side.reaching(how, Some(via)))
    }

    /// Why the web at `node` is a tree, being copied only into trees.
    pub(super) fn copied_why(&mut self, settled: &Settled, node: Node) -> Why {
        self.explaining?;
        let root = self.root(node);
        let mut copies = vec![];
        for &(from, made) in &self.copy_nodes.clone() {
            if self.root(from) == root {
                copies.push(self.root(made));
            }
        }
        let made =
            copies.iter().copied().find(|&made| settled.tree[made]).or(copies.first().copied());
        let call = made.and_then(|made| {
            let mut calls = self.copied.iter().filter(|&(_, &copy)| self.found_root(copy) == made);
            calls.next().map(|(&call, _)| call)
        });
        let via =
            call.map(|call| self.site_of_expression(call, "filtered or mapped into a tree here"));
        let made_why = made.and_then(|made| settled.why[made].clone());
        match made_why {
            Some(why) => Some(why.reaching(How::CopiedIntoTree, via)),
            None => {
                let mut site = via.clone().unwrap_or_default();
                site.detail = Some(SmolStr::new("its copies need no Go map"));
                Some(Rc::new(Explained {
                    reason: Reason::OnlyCopied,
                    how: How::CopiedIntoTree,
                    at: site,
                    via,
                }))
            }
        }
    }

    /// Why a family of Go maps that nothing writes is trees, being sorted into trees at `sorts`
    /// ([`Webs::sorted_again`]): the first conversion in the source, and the next one.
    pub(super) fn sorted_again_why(&self, sorts: &FxHashSet<*const Expression>) -> Why {
        self.explaining?;
        let mut sorts: Vec<*const Expression> = sorts.iter().copied().collect();
        sorts.sort_by_key(|&at| position_key(at));
        let at = self.site_of_expression(sorts[0], "sorted into a tree here");
        let via = self.site_of_expression(sorts[1], "and sorted again here");
        Some(Rc::new(Explained {
            reason: Reason::SortedAgain,
            how: How::Direct,
            at,
            via: Some(via),
        }))
    }

    /// The root of a node's web, leaving the way to it as it is.
    fn found_root(&self, node: Node) -> Node {
        let mut node = node;
        while self.parents[node] != node {
            node = self.parents[node];
        }
        node
    }

    /// Why each tree is one, by its root, once the trees of `flows` reached their webs.
    /// The `idle` webs are trees as no operation that a Go map does reads or writes them.
    pub(super) fn settled_why(
        &mut self,
        flows: &[(Node, Node, Option<usize>)],
        idle: &[Node],
    ) -> Vec<Why> {
        if self.explaining.is_none() {
            return vec![];
        }
        let mut why: Vec<Why> = (0..self.parents.len())
            .map(|node| match self.parents[node] == node {
                true => self.cause[node].clone(),
                false => None,
            })
            .collect();
        for &root in idle {
            let site = self.web_sites.iter().find(|site| self.found_root(site.node) == root);
            let mut at = site.map(|site| site.site.clone()).unwrap_or_default();
            at.detail = Some(SmolStr::new(
                "made, but read or written by no operation that a Go map does: it is made as the \
                 tree it goes to",
            ));
            why[root] = Some(Explained::direct(Reason::NoGoMapUse, at));
        }
        for &(to, from, edge) in flows {
            let Some(source) = why[from].clone() else { continue };
            let reached = match edge {
                Some(edge) => source.reaching(How::FlowsIn, Some(self.edge_site(&self.soft[edge]))),
                None => Rc::new(Explained {
                    reason: Reason::NestedMaps,
                    how: How::FlowsIn,
                    at: source.at.clone(),
                    via: None,
                }),
            };
            why[to] = Some(reached);
        }
        why
    }

    pub(super) fn edge_site(&self, edge: &SoftEdge) -> Site {
        let detail = match edge.flow {
            Flow::Argument => "a tree is stored, read or bound here",
            Flow::Call => "a tree is passed to a parameter here",
            Flow::Result => "a tree is answered by a call here",
            Flow::Seed => "a tree seeds a fold here",
        };
        // SAFETY: the program is borrowed for the whole analysis, and the edge is in it.
        let expression = unsafe { &*edge.at };
        let binding = match expression.kind {
            ExpressionKind::Local(id) => self.local_names.get(&id).cloned(),
            _ => None,
        };
        let mut site = self.site(edge.function, Some(expression), binding);
        site.detail = Some(SmolStr::new(detail));
        site
    }
}

/// An order of expressions by where they are written, those written nowhere last.
fn position_key(at: *const Expression) -> (bool, Option<FileId>, u32) {
    // SAFETY: the program is borrowed for the whole analysis, and `at` is in it.
    let position = unsafe { &*at }.position;
    (position.is_none(), position.map(|position| position.file), position.map_or(0, |p| p.offset))
}

/// The uses of a local in an expression, in order, and the first closure that captures it.
struct Uses<'e> {
    local: LocalId,
    /// Each use, by the nearest expression around it that is written somewhere, with the
    /// expression that uses it.
    found: Vec<(Option<&'e Expression>, Option<&'e Expression>)>,
    captured: Option<&'e Expression>,
}

impl<'e> Uses<'e> {
    fn of(
        &mut self,
        expression: &'e Expression,
        user: Option<&'e Expression>,
        written: Option<&'e Expression>,
        in_closure: bool,
    ) {
        let written = expression.position.map(|_| expression).or(written);
        if let ExpressionKind::Local(id) = expression.kind
            && id == self.local
        {
            self.found.push((written, user));
            return;
        }
        let closure = matches!(expression.kind, ExpressionKind::Lambda { .. });
        let before = self.found.len();
        for_each_child(expression, &mut |child| {
            self.of(child, Some(expression), written, in_closure || closure);
        });
        if closure && !in_closure && self.found.len() > before && self.captured.is_none() {
            self.captured = Some(expression);
        }
    }
}

impl Decided {
    /// The line of each web that some operation reads or writes outside `Data.Map.Internal`, in
    /// the order of their first operations there; `original` names the operation a copy of one
    /// copies. The webs only the tree's own functions work on are the tree, and are left out.
    pub(super) fn lines(
        &self,
        program: &Program,
        monotypes: &Monotypes,
        original: &dyn Fn(FunctionId) -> FunctionId,
        explaining: &Explaining,
    ) -> Vec<Line> {
        let inside =
            |site: &Site| explaining.map_module.is_some() && site.origin == explaining.map_module;
        let mut lines: Vec<Line> = vec![];
        let mut of_root: FxHashMap<Node, usize> = FxHashMap::default();
        let outside_first = self.web_sites.iter().filter(|site| !inside(&site.site));
        let inside_after = self.web_sites.iter().filter(|site| inside(&site.site));
        for site in outside_first.chain(inside_after) {
            let root = self.root(site.node);
            if !of_root.contains_key(&root) && inside(&site.site) {
                continue;
            }
            let index = *of_root.entry(root).or_insert_with(|| {
                let representation = self.representation(root);
                let explained = match representation {
                    Representation::Tree => self.why.get(root).cloned().flatten(),
                    Representation::GoMap | Representation::Ordered => None,
                };
                lines.push(Line {
                    container: container(monotypes, site.map),
                    representation: representation_name(representation),
                    explained,
                    web: site.site.clone(),
                    operations: vec![],
                    operation_functions: vec![],
                });
                lines.len() - 1
            });
            let line = &mut lines[index];
            let (name, function) = match &site.operation {
                Ok(id) => {
                    let id = original(*id);
                    (spelled(program, monotypes, id), Some(program.function(id).name.clone()))
                }
                Err(name) => (name.clone(), None),
            };
            if !line.operations.contains(&name) {
                line.operations.push(name);
            }
            if let Some(function) = function
                && !line.operation_functions.contains(&function)
            {
                line.operation_functions.push(function);
            }
        }
        lines
    }
}

fn container(monotypes: &Monotypes, map: MonotypeId) -> Container {
    match monotypes.get(map) {
        Monotype::Object(_) => Container::Object,
        Monotype::Array(_) | Monotype::FixedArray(..) => Container::Array,
        _ => Container::Map,
    }
}

fn representation_name(representation: Representation) -> &'static str {
    match representation {
        Representation::Tree => "tree",
        Representation::GoMap => "go-map",
        Representation::Ordered => "ordered",
    }
}

impl Explaining {
    /// What a compilation of the program's modules explains its maps with.
    pub(crate) fn of(modules: &crate::modules::Modules) -> Explaining {
        let map_module = modules.indices().find(|&module| modules.name(module) == MAP_MODULE);
        Explaining { map_module: map_module.map(|module| modules.file(module)) }
    }
}

const MAP_MODULE: &str = "Data.Map.Internal";

/// The lines of the map types that have no web, one for each type and reason, from the map
/// operations that a Go map does not do at that type: `rejected` gives the map type, the reason,
/// the operation's function and the spelling of the key.
pub(crate) fn type_lines(
    program: &Program,
    monotypes: &Monotypes,
    rejected: Vec<(MonotypeId, Reason, FunctionId, String)>,
) -> Vec<Line> {
    let mut lines: Vec<Line> = vec![];
    let mut of_type: FxHashMap<(MonotypeId, Reason), usize> = FxHashMap::default();
    for (map, reason, id, key) in rejected {
        let function = program.function(id);
        let name = spelled(program, monotypes, id);
        let index = *of_type.entry((map, reason)).or_insert_with(|| {
            let detail = match reason {
                Reason::KeyNotHashable => format!("the key `{key}` has an `Ord` other than Go's"),
                Reason::InMutableCell => {
                    "maps of the type are kept in a Ref or a mutable array".into()
                }
                _ => "the program builds, takes apart or shows the tree itself".into(),
            };
            let at = Site {
                function: name.clone(),
                origin: function.origin,
                position: None,
                binding: None,
                detail: Some(SmolStr::new(detail)),
            };
            let web = Site { binding: Some(SmolStr::new(key)), detail: None, ..at.clone() };
            lines.push(Line {
                container: Container::Type,
                representation: "tree",
                explained: Some(Explained::direct(reason, at)),
                web,
                operations: vec![],
                operation_functions: vec![],
            });
            lines.len() - 1
        });
        if !lines[index].operations.contains(&name) {
            lines[index].operations.push(name);
        }
    }
    lines
}
