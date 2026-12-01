use smol_str::SmolStr;

use crate::context::Context;
use crate::modules::Modules;
use crate::monomorphic::{
    Alternative, Binding, Expression, ExpressionKind, Function, FunctionSpelling, Guarded, Local,
    Pattern, PatternKind, Program, SourcePosition,
};
use crate::monotype::{DataType, Monotype, MonotypeId, Monotypes};

const REC_MODULE: &str = "Control.Monad.Rec.Class";

const ST_MODULE: &str = "Control.Monad.ST.Internal";

pub fn loop_tail_recursions<Q>(
    program: &mut Program,
    monotypes: &mut Monotypes,
    modules: &Modules,
    context: &mut Context<'_, Q>,
    next_local: &mut u32,
) where
    Q: checking::ExternalQueries,
{
    let Some(rec_file) = file_of(modules, REC_MODULE) else { return };
    let st_file = file_of(modules, ST_MODULE);
    let recursions: Vec<(usize, Recursion)> = program
        .functions
        .iter()
        .enumerate()
        .filter(|(_, function)| {
            function.origin.is_some_and(|origin| origin == rec_file || Some(origin) == st_file)
        })
        .filter_map(|(index, function)| {
            Some((index, Recursion::of(function, rec_file, monotypes)?))
        })
        .collect();
    for (index, recursion) in recursions {
        let function = &program.functions[index];
        let Some(step) = Step::of(function, recursion, rec_file, monotypes, context) else {
            continue;
        };
        let mut loops = Loops { step, monotypes, next_local, position: function.position };
        let looped = loops.looped(function, recursion);
        program.functions[index].body = looped;
    }
}

fn file_of(modules: &Modules, name: &str) -> Option<files::FileId> {
    let module = modules.indices().find(|&module| modules.name(module) == name)?;
    Some(modules.file(module))
}

#[derive(Clone, Copy)]
enum Recursion {
    Pure,
    Effectful,
    Failing,
}

impl Recursion {
    fn of(
        function: &Function,
        rec_file: files::FileId,
        monotypes: &Monotypes,
    ) -> Option<Recursion> {
        let spelling = monotypes.function_spellings.get(&function.name);
        let Some(FunctionSpelling::Specialized { name, .. }) = spelling else { return None };
        match (name.as_str(), function.parameters.len()) {
            ("tailRec", 1 | 2) if function.origin == Some(rec_file) => Some(Recursion::Pure),
            ("tailRecM", 2) => match monotypes.get(function.result) {
                Monotype::Effect(_) => Some(Recursion::Effectful),
                Monotype::Data(_) => Some(Recursion::Failing),
                _ => None,
            },
            _ => None,
        }
    }
}

struct Step {
    monotype: MonotypeId,
    data: DataType,
    state: MonotypeId,
    done: MonotypeId,
    loop_constructor: usize,
    done_constructor: usize,
    failing: Option<Failing>,
}

#[derive(Clone)]
struct Failing {
    stepped: MonotypeId,
    step: MonotypeId,
    either: DataType,
    answer: DataType,
    failure: MonotypeId,
    left: usize,
    right: usize,
}

impl Step {
    fn of<Q>(
        function: &Function,
        recursion: Recursion,
        rec_file: files::FileId,
        monotypes: &mut Monotypes,
        context: &mut Context<'_, Q>,
    ) -> Option<Step>
    where
        Q: checking::ExternalQueries,
    {
        let (_, stepped) = monotypes.function_parts(function.parameters[0].monotype)?;
        let failing = match recursion {
            Recursion::Failing => Some(Failing::of(function, stepped, monotypes, context)?),
            _ => None,
        };
        let monotype = match (recursion, monotypes.get(stepped), &failing) {
            (Recursion::Pure, _, _) => stepped,
            (Recursion::Effectful, Monotype::Effect(step), _) => *step,
            (Recursion::Failing, _, Some(failing)) => failing.step,
            _ => return None,
        };
        let Monotype::Data(data) = monotypes.get(monotype).clone() else { return None };
        let named_step =
            context.type_name(data.file_id, data.item).is_ok_and(|name| name == "Step");
        if data.file_id != rec_file || !named_step {
            return None;
        }
        let constructors = monotypes.constructors(context, &data).ok()?;
        let loop_constructor =
            constructors.iter().position(|constructor| constructor.name == "Loop")?;
        let done_constructor =
            constructors.iter().position(|constructor| constructor.name == "Done")?;
        let [state] = constructors[loop_constructor].fields[..] else { return None };
        let [done] = constructors[done_constructor].fields[..] else { return None };
        Some(Step { monotype, data, state, done, loop_constructor, done_constructor, failing })
    }
}

impl Failing {
    fn of<Q>(
        function: &Function,
        stepped: MonotypeId,
        monotypes: &mut Monotypes,
        context: &mut Context<'_, Q>,
    ) -> Option<Failing>
    where
        Q: checking::ExternalQueries,
    {
        let Monotype::Data(either) = monotypes.get(stepped).clone() else { return None };
        let Monotype::Data(answer) = monotypes.get(function.result).clone() else { return None };
        let named_either =
            context.type_name(either.file_id, either.item).is_ok_and(|name| name == "Either");
        if !named_either || (either.file_id, either.item) != (answer.file_id, answer.item) {
            return None;
        }
        let constructors = monotypes.constructors(context, &either).ok()?;
        let left = constructors.iter().position(|constructor| constructor.name == "Left")?;
        let right = constructors.iter().position(|constructor| constructor.name == "Right")?;
        let [failure] = constructors[left].fields[..] else { return None };
        let [step] = constructors[right].fields[..] else { return None };
        Some(Failing { stepped, step, either, answer, failure, left, right })
    }
}

struct Loops<'m> {
    step: Step,
    monotypes: &'m mut Monotypes,
    next_local: &'m mut u32,
    position: Option<SourcePosition>,
}

impl Loops<'_> {
    fn looped(&mut self, function: &Function, recursion: Recursion) -> Expression {
        let step = &function.parameters[0];
        if let Some(seed) = function.parameters.get(1) {
            return self.looping(step, seed.expression(), recursion, function.result);
        }
        let seed = self.local("seed", self.step.state);
        let result = self.monotypes.result_after(function.result, 1);
        let looping = self.looping(step, seed.expression(), recursion, result);
        let lambda = ExpressionKind::Lambda { parameters: vec![seed], body: Box::new(looping) };
        self.located(lambda, function.result)
    }

    fn looping(
        &mut self,
        step: &Local,
        seed: Expression,
        recursion: Recursion,
        result: MonotypeId,
    ) -> Expression {
        let loop_monotype = self.monotypes.function(self.step.state, result);
        let looping = self.local("loop", loop_monotype);
        let state = self.local("state", self.step.state);
        let next = self.local("next", self.step.state);
        let done = self.local("done", self.step.done);
        let onward = self.apply(looping.expression(), vec![next.expression()], result);
        let body = match recursion {
            Recursion::Pure => {
                let stepped =
                    self.apply(step.expression(), vec![state.expression()], self.step.monotype);
                self.case(stepped, &next, onward, &done, done.expression(), result)
            }
            Recursion::Effectful => {
                let action = self.monotypes.intern(Monotype::Effect(self.step.monotype));
                let stepped = self.apply(step.expression(), vec![state.expression()], action);
                let outcome = self.local("step", self.step.monotype);
                let finished = ExpressionKind::EffectPure(Box::new(done.expression()));
                let finished = self.located(finished, result);
                let case = self.case(outcome.expression(), &next, onward, &done, finished, result);
                let bind = ExpressionKind::EffectBind {
                    action: Box::new(stepped),
                    local: outcome,
                    body: Box::new(case),
                };
                self.located(bind, result)
            }
            Recursion::Failing => {
                let failing = self
                    .step
                    .failing
                    .clone()
                    .expect("invariant violated: a failing step without its Either");
                let stepped =
                    self.apply(step.expression(), vec![state.expression()], failing.stepped);
                let failure = self.local("failure", failing.failure);
                let outcome = self.local("step", self.step.monotype);
                let answer = |constructor, local: &Local| ExpressionKind::Construct {
                    data: failing.answer.clone(),
                    constructor,
                    arguments: vec![local.expression()],
                };
                let failed = self.located(answer(failing.left, &failure), result);
                let finished = self.located(answer(failing.right, &done), result);
                let case = self.case(outcome.expression(), &next, onward, &done, finished, result);
                let either = |constructor, local: &Local| Pattern {
                    kind: PatternKind::Constructor {
                        data: failing.either.clone(),
                        constructor,
                        arguments: vec![Pattern {
                            kind: PatternKind::Variable(local.clone()),
                            monotype: local.monotype,
                        }],
                    },
                    monotype: failing.stepped,
                };
                let alternative = |pattern, body| Alternative {
                    patterns: vec![pattern],
                    body: Guarded::Unconditional(body),
                    position: self.position,
                };
                let alternatives = vec![
                    alternative(either(failing.left, &failure), failed),
                    alternative(either(failing.right, &outcome), case),
                ];
                let scrutinees = vec![stepped];
                self.located(ExpressionKind::Case { scrutinees, alternatives }, result)
            }
        };
        let lambda = ExpressionKind::Lambda { parameters: vec![state], body: Box::new(body) };
        let lambda = self.located(lambda, loop_monotype);
        let start = self.apply(looping.expression(), vec![seed], result);
        let bindings = vec![Binding { local: looping, value: lambda }];
        self.located(ExpressionKind::Let { bindings, body: Box::new(start) }, result)
    }

    fn case(
        &mut self,
        scrutinee: Expression,
        next: &Local,
        onward: Expression,
        done: &Local,
        finished: Expression,
        monotype: MonotypeId,
    ) -> Expression {
        let constructor = |constructor, local: &Local| Pattern {
            kind: PatternKind::Constructor {
                data: self.step.data.clone(),
                constructor,
                arguments: vec![Pattern {
                    kind: PatternKind::Variable(local.clone()),
                    monotype: local.monotype,
                }],
            },
            monotype: self.step.monotype,
        };
        let alternative = |pattern, body| Alternative {
            patterns: vec![pattern],
            body: Guarded::Unconditional(body),
            position: self.position,
        };
        let alternatives = vec![
            alternative(constructor(self.step.loop_constructor, next), onward),
            alternative(constructor(self.step.done_constructor, done), finished),
        ];
        let scrutinees = vec![scrutinee];
        self.located(ExpressionKind::Case { scrutinees, alternatives }, monotype)
    }

    fn apply(
        &mut self,
        function: Expression,
        arguments: Vec<Expression>,
        result: MonotypeId,
    ) -> Expression {
        let apply = ExpressionKind::Apply { function: Box::new(function), arguments };
        self.located(apply, result)
    }

    fn local(&mut self, name: &'static str, monotype: MonotypeId) -> Local {
        Local::fresh(self.next_local, SmolStr::new_static(name), monotype)
    }

    fn located(&self, kind: ExpressionKind, monotype: MonotypeId) -> Expression {
        Expression::new(kind, monotype).located(self.position)
    }
}
