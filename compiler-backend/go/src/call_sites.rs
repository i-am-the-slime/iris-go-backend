use files::FileId;

use crate::monomorphic::traversal::for_each_child_mut;
use crate::monomorphic::{Expression, ExpressionKind, Guarded, Program, SourcePosition};

/// Names, in place of each position outside a function's own module and of none, the nearest
/// one around it that is in its module: code inlined from elsewhere, or written nowhere, is
/// where it is used. An alternative of a case is around the code it chooses.
pub fn attribute_inlined_code_to_call_sites(program: &mut Program) {
    for function in &mut program.functions {
        let Some(home) = function.origin else { continue };
        let enclosing = function.position.filter(|position| position.file == home);
        attribute_to_home(&mut function.body, home, enclosing);
    }
}

fn attribute_to_home(expression: &mut Expression, home: FileId, enclosing: Option<SourcePosition>) {
    let enclosing = match expression.position {
        Some(position) if position.file == home => Some(position),
        Some(position) => {
            expression.position = enclosing.or(Some(position));
            enclosing
        }
        None => {
            expression.position = enclosing;
            enclosing
        }
    };
    let ExpressionKind::Case { scrutinees, alternatives } = &mut expression.kind else {
        for_each_child_mut(expression, &mut |child| attribute_to_home(child, home, enclosing));
        return;
    };
    for scrutinee in scrutinees {
        attribute_to_home(scrutinee, home, enclosing);
    }
    for alternative in alternatives {
        let written = alternative.position.filter(|position| position.file == home);
        let enclosing = written.or(enclosing);
        match &mut alternative.body {
            Guarded::Unconditional(body) => attribute_to_home(body, home, enclosing),
            Guarded::Guards(branches) => {
                for branch in branches {
                    for guard in &mut branch.guards {
                        attribute_to_home(guard.value_mut(), home, enclosing);
                    }
                    attribute_to_home(&mut branch.body, home, enclosing);
                }
            }
        }
    }
}
