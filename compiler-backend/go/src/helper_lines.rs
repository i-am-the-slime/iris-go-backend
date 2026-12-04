//! Which PureScript lines the code of an inlined function names, when a `//line` directive goes
//! in front of every statement ([`LineCoverage::Every`]), so that a debugger stepping through the
//! program stops on the lines its author would step through.
//!
//! - A function of the program's own that is written over several lines is worth stepping into:
//!   its inlined code names the lines it is written on, and a choice it starts with, such as the
//!   `if` of `when (customer == "") (Left NoCustomer)` on its first line, stays on that line in
//!   place of the call.
//! - A one-line helper, such as `twice x = x * 2`, and any function of a dependency, such as
//!   `when`, `bind` or `filter`, is not: its inlined code names no line of its own and is where
//!   the call is, as stepping over the call would show it. Only a test such a function makes to
//!   choose an alternative of a case, as `compare` does for `LT -> …`, names the line of the
//!   alternative it chooses, as a case names its patterns.
//!
//! A dependency's sources are the ones Spago keeps under `.spago`.

use files::FileId;
use rustc_hash::FxHashSet;

use crate::error::GoResult;
use crate::foreign::{LineCoverage, LineDirectives};
use crate::monomorphic::traversal::{for_each_child, for_each_child_mut};
use crate::monomorphic::{Expression, ExpressionKind, FunctionId, Program, SourcePosition};

/// The functions whose inlined code names its own lines, when every statement names one.
pub(crate) fn functions_keeping_their_lines(
    program: &Program,
    directives: Option<&LineDirectives>,
    queries: &impl checking::ExternalQueries,
) -> GoResult<Option<FxHashSet<FunctionId>>> {
    let Some(directives) =
        directives.filter(|directives| directives.coverage == LineCoverage::Every)
    else {
        return Ok(None);
    };
    let own = own_sources(directives);
    let mut lines = SourceLines { queries, starts: Default::default() };
    let mut keeping = FxHashSet::default();
    for (index, function) in program.functions.iter().enumerate() {
        let Some(origin) = function.origin.filter(|origin| own.contains(origin)) else { continue };
        if lines.spans_lines(origin, &function.body)? {
            keeping.insert(FunctionId(index as u32));
        }
    }
    Ok(Some(keeping))
}

/// Takes out of the code of an inlined function, written in `file`, the positions written there,
/// so that the code is where the call is: the simplifier names the call's position in place of
/// none, and so do [`crate::call_sites`] for the code inside it.
pub(crate) fn forget_positions_in(file: FileId, expression: &mut Expression) {
    let written_there =
        |position: &Option<SourcePosition>| position.is_some_and(|position| position.file == file);
    if written_there(&expression.position) {
        expression.position = None;
    }
    if let ExpressionKind::Case { alternatives, .. } = &mut expression.kind {
        let alternatives = alternatives.iter_mut();
        for alternative in alternatives.filter(|alternative| written_there(&alternative.position)) {
            alternative.position = None;
        }
    }
    for_each_child_mut(expression, &mut |child| forget_positions_in(file, child));
}

/// The program's own sources: the ones directives name that are not a dependency's, which
/// Spago keeps under `.spago`.
fn own_sources(directives: &LineDirectives) -> FxHashSet<FileId> {
    let dependency = |path: &str| path.split(['/', '\\']).any(|component| component == ".spago");
    let own = directives.sources.iter().filter(|(_, path)| !dependency(path));
    own.map(|(file, _)| *file).collect()
}

struct SourceLines<'q, Q> {
    queries: &'q Q,
    /// The offset each line of a file starts at.
    starts: rustc_hash::FxHashMap<FileId, Vec<u32>>,
}

impl<Q: checking::ExternalQueries> SourceLines<'_, Q> {
    /// Whether the positions in `body` that are in `file` are on more than one line.
    fn spans_lines(&mut self, file: FileId, body: &Expression) -> GoResult<bool> {
        let mut offsets = vec![];
        positions(body, &mut |position| {
            if position.file == file {
                offsets.push(position.offset);
            }
        });
        let (Some(&first), Some(&last)) = (offsets.iter().min(), offsets.iter().max()) else {
            return Ok(false);
        };
        let starts = match self.starts.get(&file) {
            Some(starts) => starts,
            None => {
                let content = self.queries.content(file)?;
                let starts = std::iter::once(0)
                    .chain(content.match_indices('\n').map(|(at, _)| at as u32 + 1))
                    .collect();
                self.starts.entry(file).or_insert(starts)
            }
        };
        let line = |offset: u32| starts.partition_point(|&start| start <= offset);
        Ok(line(first) != line(last))
    }
}

fn positions(expression: &Expression, visit: &mut impl FnMut(SourcePosition)) {
    expression.position.into_iter().for_each(&mut *visit);
    if let ExpressionKind::Case { alternatives, .. } = &expression.kind {
        alternatives.iter().filter_map(|alternative| alternative.position).for_each(&mut *visit);
    }
    for_each_child(expression, &mut |child| positions(child, visit));
}
