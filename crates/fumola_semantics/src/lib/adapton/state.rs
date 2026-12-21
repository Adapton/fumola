use crate::adapton::{
    AdaptonState, Error, ForceBeginResult, Navigation, Pointer, RepairStep, Res, Space, Strategy,
    Time,
};
use serde::{Deserialize, Serialize};

use crate::adapton::MetaTime;
use crate::adapton::graphical;
use crate::adapton::graphical::EdgeId;
use crate::adapton::reserved::{self, ReservedSymbol};
use crate::adapton::simple::{self};

use crate::ToMotoko;
use crate::value::{Symbol_, Value_};

#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum InnerState {
    Simple(simple::SimpleState),
    Graphical(graphical::GraphicalState),
}

#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct State {
    inner: InnerState,
    settings: Settings,
    counts: Counts,
    /// The open timed spans, innermost last: each label, the clock at its start (microseconds) and the counts then.
    spans: Vec<(String, u64, [u64; 6])>,
}

#[derive(Clone, Debug, Default, Serialize, Deserialize)]
#[serde(default)]
pub struct Counts {
    pub dependency_signals: u64,
    pub aligned_repairs: u64,
    pub repair_checks: u64,
    pub cells: u64,
    pub non_thunk_cells: u64,
    pub thunk_cells: u64,
    pub put: u64,
    pub put_delay: u64,
    pub get: u64,
    pub force_begin: u64,
    pub force_end: u64,
    pub force_begin_cache_hit: u64,
    pub force_begin_cache_miss: u64,
    /// Puts of what a cell already held: no new version, nothing signaled.
    pub put_matched: u64,
    /// Signaling traversals: puts that changed a cell with readers.
    pub signalings: u64,
    /// Edges marked signaled by those traversals.
    pub edges_signaled: u64,
    /// Repairs: forces of a thunk whose trace held a signaled edge.
    pub repairs: u64,
    /// Edges a repair found consistent and marked aligned again.
    pub edges_aligned: u64,
    /// Thunks a repair re-evaluated.
    pub reevaluations: u64,
    /// Puts refused because one evaluation had used the name for something else.
    pub double_uses: u64,
    /// The program's own forces: every force but those a repair makes to check one of its edges (adapton-lean's
    /// `E-force` and `E-forceAt`; adapton-ml's `forces`). A timed span's third count.
    pub forces: u64,
    /// Forces answered from a cached result, every input unchanged: a hit with a clean trace, or a repair that
    /// realigned every edge (adapton-lean's `Force-hit` and `Repair-aligned`). A timed span's sixth count.
    pub reuses: u64,
}

/// FUMOLA_PERF=1 selects timing only. Opt back into direct counts with FUMOLA_COUNTS=1.
pub(crate) fn counting() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| !crate::vm_prim::perf_mode()
        || std::env::var("FUMOLA_COUNTS").as_deref() == Ok("1"))
}

impl Counts {
    pub fn new() -> Self {
        Self::default()
    }
}

#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Settings {
    pub force_begin_always_misses: bool,
    pub force_end_forgets_result: bool,
    /// A put of what a cell already holds keeps the cell and its readers as they are, and
    /// records only the allocation edge -- Nominal Adapton's `Eval-refClean` / `Eval-thunkClean`.
    /// Off, every put makes a new version and signals the readers of the old one.
    pub put_matches_equal_values: bool,
    /// A put made by a computation, of different contents, under a name that a
    /// thunk still being evaluated had already observed or allocated, is an
    /// error (`Error::DoubleUse`) rather than a quiet edit. Off, it signals
    /// like any other put and the next force repairs whatever it reached.
    pub check_double_use: bool,
}

impl Settings {
    pub fn new() -> Self {
        Settings {
            force_begin_always_misses: false,
            force_end_forgets_result: false,
            put_matches_equal_values: true,
            // Off in the performance mode.
            check_double_use: !crate::vm_prim::perf_mode(),
        }
    }
}

#[derive(Clone, Copy, PartialEq)]
pub enum PutBeh {
    Put,
    Poke,
    Undelay,
}

/// Internal version of `AdaptonState` trait, for different caching strategies to each implement.
pub trait CacheState {
    fn new() -> Self
    where
        Self: Sized;
    fn now(&self) -> Time;
    fn here(&self) -> Space;
    fn put_pointer(
        &mut self,
        settings: &Settings,
        counts: &mut Counts,
        _pointer: Pointer,
        value: Value_,
        beh: PutBeh,
    ) -> Res<()>;
    fn put_symbol(
        &mut self,
        settings: &Settings,
        counts: &mut Counts,
        _symbol: Symbol_,
        value: Value_,
    ) -> Res<Pointer>;
    fn get_pointer(&mut self, pointer: Pointer) -> Res<Value_>;
    /// A projected get: the part `proj` takes of what the cell holds, the edge depending on that part alone
    /// (`proj.rs`).
    fn get_pointer_at(&mut self, pointer: Pointer, proj: Value_) -> Res<Value_>;
    fn put_pointer_delay(&mut self, pointer: Pointer, time: Time, value: Value_) -> Res<()>;
    fn put_symbol_delay(&mut self, symbol: Symbol_, time: Time, value: Value_) -> Res<Pointer>;
    fn force_begin(
        &mut self,
        settings: &Settings,
        counts: &mut Counts,
        _pointer: Pointer,
    ) -> Res<ForceBeginResult>;
    fn force_end(&mut self, settings: &Settings, value: Value_) -> Res<()>;
    fn repair_step(&mut self, counts: &mut Counts) -> Res<RepairStep>;
    fn repair_resume(&mut self, counts: &mut Counts, value: Value_) -> Res<()>;
    fn navigate_begin(&mut self, nav: Navigation, symbol: Symbol_) -> Res<()>;
    fn navigate_end(&mut self) -> Res<()>;
    fn peek(&mut self, pointer: Pointer) -> Res<Option<Value_>>;
    fn peek_cell(&mut self, pointer: Pointer) -> Res<Value_>;
    fn peek_events(&mut self) -> Res<Value_>;
    /// The history itself, unconverted, for `Value::AdaptonHistory`. The simple strategy keeps
    /// no graph, so it answers with an empty one rather than failing: a program that asks how
    /// many nodes differ between two runs of a memo table gets the true answer, zero of each.
    fn history(&self) -> Res<crate::adapton::graphical::History>;
}

impl InnerState {
    /// The strategy in use, as the one interface both implement: every operation but those only the graph has
    /// (its history's timed spans, its component sizes) goes through here.
    fn cache(&self) -> &dyn CacheState {
        match self {
            InnerState::Simple(s) => s,
            InnerState::Graphical(g) => g,
        }
    }
    fn cache_mut(&mut self) -> &mut dyn CacheState {
        match self {
            InnerState::Simple(s) => s,
            InnerState::Graphical(g) => g,
        }
    }
}

impl State {
    /// Each component of the graph, its entries and (when asked) its bytes as JSON.
    pub fn component_sizes(&self, bytes: bool) -> Vec<(String, usize, usize)> {
        match &self.inner {
            InnerState::Graphical(g) => g.component_sizes(bytes),
            InnerState::Simple(_) => vec![],
        }
    }
    /// Which strategy this instance is running.
    ///
    /// Not stored: the inner state IS one or the other, so asking which
    /// variant it is cannot drift from the truth the way a remembered copy
    /// could. `reset` replaces the inner state, so the answer moves with it.
    pub fn strategy(&self) -> Strategy {
        match self.inner {
            InnerState::Simple(_) => Strategy::Simple,
            InnerState::Graphical(_) => Strategy::Graphical,
        }
    }
}

/// Timed spans (the consensus standard's version 3; adapton-ml's `Engine.time_begin`, `time_end`): a span's begin and
/// end are history events, `TimeBegin` and `TimeEnd`, at their place in the history and taking no meta-time, so every
/// implementation times the same spans; the end carries what the engine counted within the span. With no history
/// (FUMOLA_PERF=1), a span only reads the clock.
impl State {
    pub fn count_vector_v8(&self) -> [u64; 10] {
        let c = &self.counts;
        [c.put, c.get, c.forces, c.force_begin_cache_miss, c.reevaluations,
         c.reuses, c.dependency_signals, c.edges_aligned, c.aligned_repairs, c.repair_checks]
    }

    pub fn reset_stats(&mut self) -> Res<()> {
        if !self.spans.is_empty() { return Err(Error::Internal(line!())); }
        self.counts = Counts::new();
        Ok(())
    }

    pub fn checkpoint(&mut self, root: Pointer) -> Res<Value_> {
        match &mut self.inner {
            InnerState::Graphical(g) => g.checkpoint(root),
            _ => Err(Error::Unreachable),
        }
    }

    /// What a span's end reports, as counted so far: puts (new or matched, not pokes), gets (plain and projected), the
    /// program's own forces, misses (bodies run for want of a result, repairs' forces included), re-evaluations, reuses.
    fn span_counts(&self) -> [u64; 6] {
        let c = &self.counts;
        [
            c.put,
            c.get,
            c.forces,
            c.force_begin_cache_miss,
            c.reevaluations,
            c.reuses,
        ]
    }

    /// A timed span begins, the clock reading `now` (microseconds).
    pub fn time_begin(&mut self, label: String, now: u64) {
        if let InnerState::Graphical(g) = &mut self.inner {
            g.log_span_event(graphical::Event::TimeBegin(label.clone()));
        }
        let c = self.span_counts();
        self.spans.push((label, now, c));
    }

    /// The span named `label`, the innermost open one, ends, the clock reading `now`; its `TimeEnd` event carries the
    /// counts within it. Answers the span's microseconds.
    pub fn time_end(&mut self, label: String, now: u64) -> Res<u64> {
        match self.spans.last() {
            Some((l, _, _)) if *l == label => {}
            _ => return Err(Error::Internal(line!())),
        }
        let (_, t0, c0) = self.spans.pop().ok_or(Error::Internal(line!()))?;
        let c = self.span_counts();
        let counts: Vec<u64> = c
            .iter()
            .zip(c0.iter())
            .map(|(a, b)| a.saturating_sub(*b))
            .collect();
        if let InnerState::Graphical(g) = &mut self.inner {
            g.log_span_event(graphical::Event::TimeEnd(label, counts));
        }
        Ok(now.saturating_sub(t0))
    }
}

impl State {
    fn put_reserved_symbol(&mut self, symbol: ReservedSymbol, value: Value_) -> Res<()> {
        let setting = match symbol {
            ReservedSymbol::SettingsForceBeginAlwaysMisses => {
                &mut self.settings.force_begin_always_misses
            }
            ReservedSymbol::SettingsForceEndForgetsResult => {
                &mut self.settings.force_end_forgets_result
            }
            ReservedSymbol::SettingsPutMatchesEqualValues => {
                &mut self.settings.put_matches_equal_values
            }
            ReservedSymbol::SettingsCheckDoubleUse => &mut self.settings.check_double_use,
            _ => return Err(Error::CannotPutReadOnlyReservedSymbol(symbol)),
        };
        *setting = value.as_ref().into_bool_or(Error::TypeMismatch(line!()))?;
        Ok(())
    }

    fn get_reserved_symbol(&mut self, symbol: ReservedSymbol) -> Res<Value_> {
        match symbol {
            ReservedSymbol::State => self.inner.clone().to_motoko_shared(),
            ReservedSymbol::SettingsForceBeginAlwaysMisses => {
                self.settings.force_begin_always_misses.to_motoko_shared()
            }
            ReservedSymbol::SettingsForceEndForgetsResult => {
                self.settings.force_end_forgets_result.to_motoko_shared()
            }
            ReservedSymbol::SettingsPutMatchesEqualValues => {
                self.settings.put_matches_equal_values.to_motoko_shared()
            }
            ReservedSymbol::SettingsCheckDoubleUse => {
                self.settings.check_double_use.to_motoko_shared()
            }
            ReservedSymbol::CountsPutMatched => self.counts.put_matched.to_motoko_shared(),
            ReservedSymbol::CountsSignalings => self.counts.signalings.to_motoko_shared(),
            ReservedSymbol::CountsEdgesSignaled => self.counts.edges_signaled.to_motoko_shared(),
            ReservedSymbol::CountsRepairs => self.counts.repairs.to_motoko_shared(),
            ReservedSymbol::CountsEdgesAligned => self.counts.edges_aligned.to_motoko_shared(),
            ReservedSymbol::CountsReevaluations => self.counts.reevaluations.to_motoko_shared(),
            ReservedSymbol::CountsDoubleUses => self.counts.double_uses.to_motoko_shared(),
            ReservedSymbol::CountsCells => self.counts.cells.to_motoko_shared(),
            ReservedSymbol::CountsThunkCells => self.counts.thunk_cells.to_motoko_shared(),
            ReservedSymbol::CountsNonThunkCells => self.counts.non_thunk_cells.to_motoko_shared(),
            ReservedSymbol::CountsPut => self.counts.put.to_motoko_shared(),
            ReservedSymbol::CountsPutDelay => self.counts.put_delay.to_motoko_shared(),
            ReservedSymbol::CountsGet => self.counts.get.to_motoko_shared(),
            ReservedSymbol::CountsForceBegin => self.counts.force_begin.to_motoko_shared(),
            ReservedSymbol::CountsForceEnd => self.counts.force_end.to_motoko_shared(),
            ReservedSymbol::CountsForceBeginCacheHit => {
                self.counts.force_begin_cache_hit.to_motoko_shared()
            }
            ReservedSymbol::CountsForceBeginCacheMiss => {
                self.counts.force_begin_cache_miss.to_motoko_shared()
            }
            ReservedSymbol::Settings => self.settings.clone().to_motoko_shared(),
            ReservedSymbol::Counts => self.counts.clone().to_motoko_shared(),
        }
        .map_err(|_e| Error::Unreachable)
    }
}

impl State {
    /// Put a saved state back, keeping the counters that name things
    /// monotone.
    ///
    /// Everything that *describes* the session is restored: the nodes, the
    /// edges, the stack, the cursor, the settings. Everything that *names* a
    /// node or an edge goes forward instead -- `meta_time` and `next_edge_id`
    /// keep the larger of the saved and the reached value.
    ///
    /// The distinction is the whole correctness of this operation. A value
    /// computed on a branch can carry node ids and edge ids out with it. If
    /// the counters are rolled back, the session re-issues those exact ids to
    /// different nodes, and the escaped value then reads back somebody else's
    /// content with no error of any kind -- a wrong picture rather than a
    /// failure. Carried forward, an escaped id names nothing, which peeks as
    /// null and is a thing you can find.
    pub fn restore(&mut self, saved: State) {
        let reached = self.naming_high_water();
        *self = saved;
        self.advance_naming_to(reached);
    }

    /// The counters that hand out identities, as they now stand.
    fn naming_high_water(&self) -> Option<(MetaTime, EdgeId)> {
        match &self.inner {
            InnerState::Graphical(g) => Some((g.meta_time.clone(), g.next_edge_id.clone())),
            // The simple semantics keeps no graph, so it names nothing that
            // could escape.
            InnerState::Simple(_) => None,
        }
    }

    fn advance_naming_to(&mut self, reached: Option<(MetaTime, EdgeId)>) {
        let (meta_time, next_edge_id) = match reached {
            Some(pair) => pair,
            None => return,
        };
        if let InnerState::Graphical(g) = &mut self.inner {
            if meta_time.0 > g.meta_time.0 {
                g.meta_time = meta_time;
            }
            if next_edge_id.0 > g.next_edge_id.0 {
                g.next_edge_id = next_edge_id;
            }
        }
    }
}

impl AdaptonState for State {
    fn new(strategy: Strategy) -> Self
    where
        Self: Sized,
    {
        let inner = match strategy {
            Strategy::Simple => InnerState::Simple(simple::SimpleState::new()),
            Strategy::Graphical => InnerState::Graphical(graphical::GraphicalState::new()),
        };
        State {
            inner,
            settings: Settings::new(),
            counts: Counts::new(),
            spans: Vec::new(),
        }
    }

    fn reset(&mut self, s: Strategy) -> Res<()> {
        *self = Self::new(s);
        Ok(())
    }

    fn put_pointer(&mut self, pointer: Pointer, value: Value_) -> Res<()> {
        // check if pointer is reserved.
        if let Some(reserved_symbol) = reserved::into_reserved_symbol(&*pointer.into_symbol()?) {
            self.put_reserved_symbol(reserved_symbol, value)
        } else if reserved::is_future_reserved_symbol(pointer.into_symbol()?.as_ref()) {
            Err(Error::CannotPutFutureReservedSymbol(pointer.into_symbol()?))
        } else {
            if crate::adapton::state::counting() { self.counts.put += 1; }
            let beh = PutBeh::Put;
            self.inner.cache_mut().put_pointer(
                &self.settings,
                &mut self.counts,
                pointer,
                value,
                beh,
            )
        }
    }

    fn put_symbol(&mut self, symbol: Symbol_, value: Value_) -> Res<Pointer> {
        if let Some(reserved_symbol) = reserved::into_reserved_symbol(&symbol) {
            self.put_reserved_symbol(reserved_symbol, value)?;
            Ok(Space::Symbol(symbol))
        } else if reserved::is_future_reserved_symbol(&symbol) {
            Err(Error::CannotPutFutureReservedSymbol(symbol))
        } else {
            if crate::adapton::state::counting() { self.counts.put += 1; }
            self.inner
                .cache_mut()
                .put_symbol(&self.settings, &mut self.counts, symbol, value)
        }
    }

    fn get_pointer(&mut self, pointer: Pointer) -> Res<Value_> {
        // check if pointer is reserved.
        if let Some(reserved_symbol) = reserved::into_reserved_symbol(&*pointer.into_symbol()?) {
            self.get_reserved_symbol(reserved_symbol)
        } else {
            if crate::adapton::state::counting() { self.counts.get += 1; }
            self.inner.cache_mut().get_pointer(pointer)
        }
    }

    fn get_pointer_at(&mut self, pointer: Pointer, proj: Value_) -> Res<Value_> {
        if !super::proj::is_projection(&proj) {
            return Err(Error::TypeMismatch(line!()));
        }
        if crate::adapton::state::counting() { self.counts.get += 1; }
        self.inner.cache_mut().get_pointer_at(pointer, proj)
    }

    fn force_begin(&mut self, pointer: Pointer) -> Res<ForceBeginResult> {
        if crate::adapton::state::counting() { self.counts.force_begin += 1; }
        self.inner
            .cache_mut()
            .force_begin(&self.settings, &mut self.counts, pointer)
    }

    fn force_end(&mut self, value: Value_) -> Res<()> {
        if crate::adapton::state::counting() { self.counts.force_end += 1; }
        self.inner.cache_mut().force_end(&self.settings, value)
    }

    fn repair_step(&mut self) -> Res<RepairStep> {
        self.inner.cache_mut().repair_step(&mut self.counts)
    }

    fn repair_resume(&mut self, value: Value_) -> Res<()> {
        self.inner
            .cache_mut()
            .repair_resume(&mut self.counts, value)
    }

    fn navigate_begin(&mut self, nav: Navigation, symbol: Symbol_) -> Res<()> {
        self.inner.cache_mut().navigate_begin(nav, symbol)
    }

    fn navigate_end(&mut self) -> Res<()> {
        self.inner.cache_mut().navigate_end()
    }

    fn now(&self) -> Time {
        self.inner.cache().now()
    }

    fn here(&self) -> Space {
        self.inner.cache().here()
    }

    fn put_pointer_delay(&mut self, pointer: Pointer, time: Time, value: Value_) -> Res<()> {
        if crate::adapton::state::counting() { self.counts.put_delay += 1; }
        self.inner
            .cache_mut()
            .put_pointer_delay(pointer, time, value)
    }

    fn put_symbol_delay(&mut self, symbol: Symbol_, time: Time, value: Value_) -> Res<Pointer> {
        if crate::adapton::state::counting() { self.counts.put_delay += 1; }
        self.inner.cache_mut().put_symbol_delay(symbol, time, value)
    }

    fn peek(&mut self, pointer: Pointer) -> Res<Option<Value_>> {
        self.inner.cache_mut().peek(pointer)
    }

    fn peek_cell(&mut self, pointer: Pointer) -> Res<Value_> {
        self.inner.cache_mut().peek_cell(pointer)
    }

    fn peek_events(&mut self) -> Res<Value_> {
        self.inner.cache_mut().peek_events()
    }

    fn history(&self) -> Res<crate::adapton::graphical::History> {
        self.inner.cache().history()
    }

    fn poke(&mut self, pointer: Pointer, time: Option<Time>, value: Value_) -> Res<()> {
        match time {
            None => {
                let beh = PutBeh::Poke;
                self.inner.cache_mut().put_pointer(
                    &self.settings,
                    &mut self.counts,
                    pointer,
                    value,
                    beh,
                )
            }
            Some(time) => self
                .inner
                .cache_mut()
                .put_pointer_delay(pointer, time, value),
        }
    }
}
