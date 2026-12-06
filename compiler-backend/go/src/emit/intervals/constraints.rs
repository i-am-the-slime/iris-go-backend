use crate::syntax::GoType;

pub(super) type Symbol = u32;

/// The constant zero, against which a symbol's own bounds are kept.
pub(super) const ZERO: Symbol = 0;

/// More symbols than this in one state are not given new constraints.
pub(super) const MOST_SYMBOLS: usize = 64;

/// Difference constraints `a - b <= c`, closed under adding paths: every constraint that two
/// others imply is present.
///
/// A state holds a few dozen constraints and is copied at every branch and loop round, so it
/// keeps them in one sorted vector, which copies in one allocation and joins in one merge.
#[derive(Clone, Default, PartialEq, Debug)]
pub(super) struct State {
    pub(super) unreachable: bool,
    /// Each `a - b <= c` as `(a, b, c)`, sorted by `a` and then `b`, one for each pair; never
    /// one of a symbol with itself.
    bounds: Vec<(Symbol, Symbol, i64)>,
    /// When each symbol was last assigned, for the conditions bound to names; 0 when the paths
    /// that meet disagree.
    pub(super) generations: Generations,
    /// When the lengths behind pointers last changed.
    pub(super) heap: u32,
}

impl State {
    pub(super) fn unreachable() -> State {
        State { unreachable: true, ..State::default() }
    }

    pub(super) fn get(&self, a: Symbol, b: Symbol) -> Option<i64> {
        if a == b {
            return Some(0);
        }
        let found = self.bounds.binary_search_by_key(&(a, b), |&(a, b, _)| (a, b));
        found.ok().map(|position| self.bounds[position].2)
    }

    /// The constraints `a - b <= c` of `a`, as `(b, c)`.
    pub(super) fn row(&self, a: Symbol) -> impl Iterator<Item = (Symbol, i64)> + '_ {
        let start = self.bounds.partition_point(|&(x, _, _)| x < a);
        let row = self.bounds[start..].iter().take_while(move |&&(x, _, _)| x == a);
        row.map(|&(_, b, c)| (b, c))
    }

    /// The constraints `a - b <= c` of `b`, as `(a, c)`.
    pub(super) fn column(&self, b: Symbol) -> impl Iterator<Item = (Symbol, i64)> + '_ {
        let column = self.bounds.iter().filter(move |&&(_, y, _)| y == b);
        column.map(|&(a, _, c)| (a, c))
    }

    pub(super) fn mentions(&self, symbol: Symbol) -> bool {
        self.bounds.iter().any(|&(a, b, _)| a == symbol || b == symbol)
    }

    /// Whether some constraint bounds `a - b` for some `b`.
    fn has_row(&self, a: Symbol) -> bool {
        self.row(a).next().is_some()
    }

    /// How many symbols have a constraint of their own.
    fn rows(&self) -> usize {
        let starts = self.bounds.windows(2).filter(|pair| pair[0].0 != pair[1].0).count();
        starts + usize::from(!self.bounds.is_empty())
    }

    /// Every symbol a constraint mentions, in increasing order.
    fn symbols(&self) -> Vec<Symbol> {
        let mut symbols: Vec<Symbol> = self.bounds.iter().flat_map(|&(a, b, _)| [a, b]).collect();
        symbols.sort_unstable();
        symbols.dedup();
        symbols
    }

    /// Lowers `a - b`'s bound to `c` where it is above it or missing.
    fn tighten(&mut self, a: Symbol, b: Symbol, c: i64) {
        match self.bounds.binary_search_by_key(&(a, b), |&(a, b, _)| (a, b)) {
            Ok(position) => {
                let old = &mut self.bounds[position].2;
                *old = (*old).min(c);
            }
            Err(position) => self.bounds.insert(position, (a, b, c)),
        }
    }

    /// Adds `a - b <= c` and every constraint it implies with the others.
    pub(super) fn add(&mut self, a: Symbol, b: Symbol, c: i128) {
        if self.unreachable || c > i64::MAX as i128 {
            return;
        }
        if a == b {
            if c < 0 {
                *self = State::unreachable();
            }
            return;
        }
        if c < i64::MIN as i128 {
            return;
        }
        if let Some(reverse) = self.get(b, a)
            && reverse as i128 + c < 0
        {
            *self = State::unreachable();
            return;
        }
        if self.get(a, b).is_some_and(|old| old as i128 <= c) {
            return;
        }
        if self.bounds.len() >= MOST_SYMBOLS
            && self.rows() >= MOST_SYMBOLS
            && (!self.has_row(a) || !self.has_row(b))
        {
            return;
        }
        let mut before: Vec<(Symbol, i128)> = vec![(a, 0)];
        let into_a = self.column(a).filter(|&(x, _)| x != a);
        before.extend(into_a.map(|(x, to_a)| (x, to_a as i128)));
        let mut after: Vec<(Symbol, i128)> = vec![(b, 0)];
        after.extend(self.row(b).filter(|&(y, _)| y != b).map(|(y, c)| (y, c as i128)));
        for (x, to_a) in &before {
            for (y, from_b) in &after {
                let bound = to_a + c + from_b;
                if x == y {
                    if bound < 0 {
                        *self = State::unreachable();
                        return;
                    }
                    continue;
                }
                if bound > i64::MAX as i128 || bound < i64::MIN as i128 {
                    continue;
                }
                self.tighten(*x, *y, bound as i64);
            }
        }
    }

    pub(super) fn forget(&mut self, symbol: Symbol) {
        self.bounds.retain(|&(a, b, _)| a != symbol && b != symbol);
    }

    /// Keeps only the constraints between symbols that `keep` keeps, and their generations.
    pub(super) fn retain_symbols(&mut self, keep: impl Fn(Symbol) -> bool) {
        self.bounds.retain(|&(a, b, _)| keep(a) && keep(b));
        self.generations.retain(|symbol, _| keep(*symbol));
    }

    /// The constraints both states hold, each as loose as the looser of the two.
    pub(super) fn join(&self, other: &State) -> State {
        if self.unreachable {
            return other.clone();
        }
        if other.unreachable {
            return self.clone();
        }
        let mut bounds = Vec::with_capacity(self.bounds.len().min(other.bounds.len()));
        let (mut left, mut right) = (self.bounds.iter().peekable(), other.bounds.iter().peekable());
        while let (Some(&&(a, b, c)), Some(&&(x, y, d))) = (left.peek(), right.peek()) {
            match (a, b).cmp(&(x, y)) {
                std::cmp::Ordering::Less => {
                    left.next();
                }
                std::cmp::Ordering::Greater => {
                    right.next();
                }
                std::cmp::Ordering::Equal => {
                    bounds.push((a, b, c.max(d)));
                    left.next();
                    right.next();
                }
            }
        }
        let generations = self.generations.join(&other.generations);
        let heap = if self.heap == other.heap { self.heap } else { 0 };
        State { unreachable: false, bounds, generations, heap }
    }

    /// `self`'s constraints that `joined`, its join with a later iteration, keeps as they
    /// were; then closed again.
    pub(super) fn widen(&self, joined: &State) -> State {
        if self.unreachable {
            return joined.clone();
        }
        let kept = self.bounds.iter().filter(|&&(a, b, c)| joined.get(a, b) == Some(c));
        let bounds = kept.copied().collect();
        let generations = joined.generations.clone();
        let mut widened = State { unreachable: joined.unreachable, bounds, generations, ..*joined };
        widened.close();
        widened
    }

    /// Floyd–Warshall over the symbols present.
    fn close(&mut self) {
        let symbols = self.symbols();
        let count = symbols.len();
        let mut matrix: Vec<Option<i64>> = vec![None; count * count];
        for index in 0..count {
            matrix[index * count + index] = Some(0);
        }
        let index_of = |symbol: Symbol| symbols.binary_search(&symbol).unwrap_or_default();
        for &(a, b, c) in &self.bounds {
            matrix[index_of(a) * count + index_of(b)] = Some(c);
        }
        for k in 0..count {
            for i in 0..count {
                let Some(to_k) = matrix[i * count + k] else { continue };
                for j in 0..count {
                    if i == j {
                        continue;
                    }
                    let Some(from_k) = matrix[k * count + j] else { continue };
                    let bound = to_k as i128 + from_k as i128;
                    if bound > i64::MAX as i128 || bound < i64::MIN as i128 {
                        continue;
                    }
                    let old = &mut matrix[i * count + j];
                    if old.is_none_or(|old| bound < old as i128) {
                        *old = Some(bound as i64);
                    }
                }
            }
        }
        for i in 0..count {
            for j in 0..count {
                if let (Some(there), Some(back)) = (matrix[i * count + j], matrix[j * count + i])
                    && i != j
                    && (there as i128 + back as i128) < 0
                {
                    *self = State::unreachable();
                    return;
                }
            }
        }
        self.bounds.clear();
        for i in 0..count {
            for j in 0..count {
                if let Some(c) = matrix[i * count + j]
                    && i != j
                {
                    self.bounds.push((symbols[i], symbols[j], c));
                }
            }
        }
    }

    /// Nothing known but which symbols were assigned, none of them in a known generation.
    pub(super) fn forgetting_all(self) -> State {
        let mut generations = self.generations;
        generations.values_mut().for_each(|generation| *generation = 0);
        State { generations, ..State::default() }
    }

    /// `a <= b + c`.
    pub(super) fn assume_at_most(&mut self, a: Value, b: Value, c: i128) {
        self.add(a.symbol, b.symbol, b.offset as i128 - a.offset as i128 + c);
    }
}

/// When each symbol was last assigned, sorted by symbol.
#[derive(Clone, Default, PartialEq, Debug)]
pub(super) struct Generations(Vec<(Symbol, u32)>);

impl Generations {
    pub(super) fn get(&self, symbol: &Symbol) -> Option<&u32> {
        let found = self.0.binary_search_by_key(symbol, |&(symbol, _)| symbol);
        found.ok().map(|position| &self.0[position].1)
    }

    pub(super) fn insert(&mut self, symbol: Symbol, generation: u32) {
        match self.0.binary_search_by_key(&symbol, |&(symbol, _)| symbol) {
            Ok(position) => self.0[position].1 = generation,
            Err(position) => self.0.insert(position, (symbol, generation)),
        }
    }

    pub(super) fn retain(&mut self, mut keep: impl FnMut(&Symbol, &mut u32) -> bool) {
        self.0.retain_mut(|(symbol, generation)| keep(symbol, generation));
    }

    pub(super) fn values_mut(&mut self) -> impl Iterator<Item = &mut u32> {
        self.0.iter_mut().map(|(_, generation)| generation)
    }

    /// The generations both sides agree on, and 0 for the others either side has.
    fn join(&self, other: &Generations) -> Generations {
        let mut joined = Vec::with_capacity(self.0.len().max(other.0.len()));
        let (mut left, mut right) = (self.0.iter().peekable(), other.0.iter().peekable());
        loop {
            let next = match (left.peek(), right.peek()) {
                (None, None) => break,
                (Some(&&(symbol, _)), None) => {
                    left.next();
                    (symbol, 0)
                }
                (None, Some(&&(symbol, _))) => {
                    right.next();
                    (symbol, 0)
                }
                (Some(&&(a, left_generation)), Some(&&(b, right_generation))) => match a.cmp(&b) {
                    std::cmp::Ordering::Less => {
                        left.next();
                        (a, 0)
                    }
                    std::cmp::Ordering::Greater => {
                        right.next();
                        (b, 0)
                    }
                    std::cmp::Ordering::Equal => {
                        left.next();
                        right.next();
                        let same = left_generation == right_generation;
                        (a, if same { left_generation } else { 0 })
                    }
                },
            };
            joined.push(next);
        }
        Generations(joined)
    }
}

/// `symbol + offset`.
#[derive(Clone, Copy, PartialEq, Debug)]
pub(super) struct Value {
    pub(super) symbol: Symbol,
    pub(super) offset: i64,
}

impl Value {
    pub(super) fn constant(offset: i64) -> Value {
        Value { symbol: ZERO, offset }
    }

    pub(super) fn of(symbol: Symbol) -> Value {
        Value { symbol, offset: 0 }
    }

    pub(super) fn shifted(self, by: i128) -> Option<Value> {
        let offset = self.offset as i128 + by;
        (offset.abs() < 1 << 62).then_some(Value { symbol: self.symbol, offset: offset as i64 })
    }
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub(super) enum Kind {
    Int32,
    Int,
}

impl Kind {
    pub(super) fn range(self) -> (i128, i128) {
        match self {
            Kind::Int32 => (i32::MIN as i128, i32::MAX as i128),
            Kind::Int => (i64::MIN as i128, i64::MAX as i128),
        }
    }
}

/// The integer type of an expression: a Go integer kind, or an untyped constant.
#[derive(Clone, Copy, PartialEq, Debug)]
pub(super) enum Typing {
    Typed(Kind),
    Untyped,
}

pub(super) fn kind_of_type(type_: &GoType) -> Option<Kind> {
    match type_ {
        GoType::Int => Some(Kind::Int),
        GoType::Rune => Some(Kind::Int32),
        GoType::Named(name) if matches!(name.as_str(), "int32" | "rune") => Some(Kind::Int32),
        _ => None,
    }
}
