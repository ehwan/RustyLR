import RustyLR.QueryCursor
import RustyLR.QueryFailure
import RustyLR.QueryDepth
import RustyLR.QueryAlignment
import RustyLR.QuerySharing
import RustyLR.Policy

/-! The complete certificate supplies a ranking for the physical query
    table. The contract covers arbitrary finite snapshots and a stronger
    recognition statement for a complete suspended syntax search. -/
namespace RustyLR.Queries
open DFS Encoding

def symbols (s : Source) (c : Classifier.Evidence) : Symbols :=
  ⟨s.terminals, s.nonterms, c.empty⟩

def engine (s : Source) (t : Table) : Engine :=
  ⟨t, rankingFor s t⟩

theorem safe {s : Source} {rows : Program} (ok : checkProgress s rows = .ok ()) :
    (engine s (table s rows)).safe := by
  unfold checkProgress checkProgressWith at ok
  dsimp only at ok
  split at ok
  · assumption
  · contradiction

/-- A conservative model of possible stack origins. It includes roots,
    nullable moves, action-free replay, synthetic shifts and unwinding.
    Neither the input sequence nor the DFS order needs to be known. -/
inductive Generated (t : Machine) : Stack → Prop
  | root : Generated t [(0, 0)]
  | step {s : Stack} {a : Nat} {m : Move} :
      Generated t s → m ∈ choices t s a → Generated t (next t s a m)
  | pop {q b : Position} {xs : List Position} : Generated t (q :: b :: xs) → Generated t (b :: xs)

theorem Generated.valid {e : Engine} (ok : e.safe) {s : Stack} (h : Generated e.control s) :
    e.valid s := by
  induction h with
  | root =>
    exact .root
  | step _ hit ih =>
    exact (Engine.step ok ih hit).2.1
  | pop _ ih =>
    cases ih with
    | push v =>
      exact v

structure Exact (e : Engine) (c : Classifier.Evidence) (g : Values.Snapshot) (s : Source) : Prop where
  ready : ∀ x : Snapshot, (∀ a ∈ x.active, Generated e.control a) →
    (∀ cp ∈ x.saved, Generated e.control cp.stack) → e.Ready x
  memo : ∀ reuse u a v, e.valid u →
    (v ∈ Memo.explore e u a reuse ↔ v ∈ e.explore u a)
  replay : ∀ reuse stacks xs v, (∀ u ∈ stacks, e.valid u) →
    (v ∈ Memo.replay e reuse stacks xs ↔ ∃ u ∈ stacks, v ∈ e.replay xs u)
  current : ∀ x, e.Ready x → ∀ u, u ∈ e.live s.terminals x ↔ Current e.control s.terminals x u
  saved : ∀ x, e.Ready x → SavedActions.Buffered e.control s.terminals x →
    SavedActions.live e s.terminals x = e.live s.terminals x
  expected : ∀ x, e.Ready x →
    let d := symbols s c
    let pair := e.expected d x
    Sorted pair.1 ∧ Sorted pair.2 ∧
    (∀ a, a ∈ pair.1 ↔ d.Visible a ∧ Shiftable e.control d x a) ∧
    (∀ nt, nt ∈ pair.2 ↔ nt < s.nonterms ∧
      ∃ u, Current e.control d.err x u ∧ Report e.control d u nt) ∧
    (d.err ∈ pair.1 ↔ Shiftable e.control d x d.err) ∧
    (d.eof ∈ pair.1 ↔ e.canAccept d x = true)
  enumerate : ∀ x, e.Ready x →
    Enumeration.expected e (symbols s c) x = e.expected (symbols s c) x
  ordinary : ∀ x, e.Ready x → ∀ k, k < s.terminals →
    let d := symbols s c
    k ∈ (e.expected d x).1 ↔ ∃ token, Classifier.Input.legal g token = true ∧
      Classifier.Input.classOf c token = k ∧ e.canFeed d x c token = true
  literal : Classifier.literal g = true → ∀ x, e.Ready x → ∀ k, k < s.terminals →
    let d := symbols s c
    k ∈ (e.expected d x).1 ↔ ∃ i, Classifier.scalar (g.tokenType == "u8") i = true ∧
      Classifier.lookup c i = k ∧ e.canFeed d x c (.code i) = true
  feed : ∀ x, e.Ready x → ∀ input, Classifier.Input.legal g input = true →
    let d := symbols s c
    let k := Classifier.Input.classOf c input
    (e.canFeed d x c input = true ↔ Shiftable e.control d x k) ∧
    (k ∈ (e.expected d x).1 ↔ e.canFeed d x c input = true)
  accept : ∀ x, e.Ready x → let d := symbols s c
    e.canAccept d x = true ↔ ∃ u, Current e.control d.err x u ∧ Succeeds e.control ⟨u, [d.eof], []⟩
  diagnostics : ∀ log i, (∀ u ∈ failed log i, Generated e.control u) →
    let d := symbols s c
    let out := e.diagnostic d log i
    Enumeration.diagnostic e d log i = out ∧
    (out = none ↔ ¬ ∃ f ∈ log, f.index = i ∧ f.noAction.isSome = true) ∧
    ∀ classes, out = some classes → Sorted classes ∧ ∀ a, a ∈ classes ↔
      d.Visible a ∧ a ≠ d.err ∧ ∃ f ∈ log, f.index = i ∧ ∃ u, f.noAction = some u ∧
        ∃ v, Takes e.control u a v

theorem exact_queries {e : Engine} {c : Classifier.Evidence} {g : Values.Snapshot}
    {other : Nat} {s : Source} (ok : e.safe)
    (cells : Enumeration.Coherent e)
    (cls : Classifier.Valid c g other s.terminals) : Exact e c g s where
  ready _ active saved := ⟨fun stack h => Generated.valid ok (active stack h),
    fun job h => Generated.valid ok (saved job h)⟩
  memo _ _ _ _ h := (Memo.explore_iff ok h ..).trans (Engine.explore_iff ok h ..).symm
  replay reuse _ xs _ h := (Memo.replay_iff ok h reuse xs).trans
    (exists_congr fun u => and_congr_right fun mem => (Engine.replay_iff ok (h u mem)).symm)
  current _ h _ := Engine.live_iff ok h
  saved _ h valid := SavedActions.live_eq cells ok h valid
  expected x h := by
    obtain ⟨a, b⟩ := Engine.normalized e (symbols s c) x
    exact ⟨a, b, fun _ => Engine.expected_iff ok h, fun _ => Engine.report_iff ok h,
      Engine.special ok h cls s.nonterms⟩
  enumerate _ h := Enumeration.expected_eq cells ok h
  ordinary _ h _ lt := Engine.ordinary_iff ok h cls s.nonterms lt
  literal lit _ h _ lt := Engine.literal_iff ok h cls s.nonterms lit lt
  feed _ h _ legal := by
    have test := Engine.feed_iff ok h cls s.nonterms legal
    rw [← (cls.input legal).2.1] at test
    exact test
  accept _ h := Engine.accept_iff ok h
  diagnostics log i ready := by
    have good : ∀ u ∈ failed log i, e.valid u := by
      intro u h
      exact Generated.valid ok (ready u h)
    exact ⟨Enumeration.diagnostic_eq cells ok good, Engine.absent .., fun _ =>
      Engine.diagnostic_iff ok good⟩

def Legal (g : Values.Snapshot) (xs : List Classifier.Input) :=
  ∀ a ∈ xs, Classifier.Input.legal g a = true

def framedPrefix (s : Source) (c : Classifier.Evidence) (i : Nat) (xs : List Classifier.Input) :=
  (s.terminals + 2 + i) :: xs.map (Classifier.Input.classOf c)

theorem Layout.PlainStarts.drop {e : Engine} {n : Nat} {x : Snapshot} {i : Nat}
    {xs : List Nat} (plain : Layout.PlainStarts e.table n)
    (stored : Online.Stored e.control x) (first : x.buffer = (n + 2 + i) :: xs) :
    x.canDrop 1 = true := by
  apply stored.drop_start first
  intro stack
  cases stack with
  | nil =>
    simp [choices, moves, order]
  | cons q _ =>
    have start_cell := plain q (n + 2 + i) (Nat.le_add_right (n + 2) i)
    change (order (e.table.lookup q (n + 2 + i)).plan).length ≤ 1
    generalize (e.table.lookup q (n + 2 + i)).plan = p at start_cell ⊢
    cases hs : p.shift
    all_goals cases hf : p.first
    all_goals simp [order, start_cell, hs, hf]

/-- At an exhaustive online pause, EOF is an exact recognition query
    under the declared policy. A real token asks only for the next shift.
    Specifying a suffix gives a second exact recognition query. -/
def Recognizes (e : Engine) (c : Classifier.Evidence) (a g : Values.Snapshot)
    (s : Source) (policy : LR.Policy) : Prop :=
  ∃ ref, Marked.Established a policy ref ∧
  ∀ i xs, i < a.starts.size → Legal g xs →
  ∀ (w : Window) (parts : List (List Nat)), parts.flatten = framedPrefix s c i xs →
  let start := [Job.visit ⟨[(0, 0)], [], []⟩]
  (∃ n spent jobs, Chunks.suspend e.control w n start parts = some (spent, jobs)) ∧
  ∀ n spent jobs, Chunks.suspend e.control w n start parts = some (spent, jobs) →
    let raw := Online.snapshot parts.flatten jobs
    let x := raw.compact 1 0
    let ids := Classifier.Input.id c policy.otherToken
    let d := symbols s c
    raw.canDrop 1 = true ∧ x.buffer = xs.map (Classifier.Input.classOf c) ∧
    Online.Stored e.control x ∧ e.Ready x ∧
    SavedActions.live e d.err x = e.live d.err x ∧
    Enumeration.Public e d x ∧
    (∀ u, Current e.control d.err x u ↔ Reads e.control [(0, 0)] parts.flatten u) ∧
    Exhausted e d x parts.flatten xs.length ∧
    (e.canAccept d x = true ↔ ref.accept i (xs.map ids)) ∧
    (∀ token, Classifier.Input.legal g token = true →
      (e.canFeed d x c token = true ↔
        Succeeds e.control ⟨[(0, 0)], framedPrefix s c i (xs ++ [token]), []⟩) ∧
      (∀ suffix, Legal g suffix →
        (Completion e.control d x (Classifier.Input.classOf c token)
          (suffix.map (Classifier.Input.classOf c)) ↔ ref.accept i ((xs ++ token :: suffix).map ids))) ∧
      (Completable e.control d x c (Classifier.Input.classOf c token) ↔
        ∃ suffix, Legal g suffix ∧ ref.accept i ((xs ++ token :: suffix).map ids)))

theorem recognizes {e : Engine} {c : Classifier.Evidence} {a g : Values.Snapshot}
    {policy : LR.Policy} {p : Payload} {m : Logical} {rows : Program}
    (ok : e.safe) (bounds : Enumeration.Bounded e (symbols p.source c))
    (cells : Enumeration.Coherent e)
    (source : a.ir.owners.size = g.ir.owners.size)
    (cls : Classifier.Valid c g policy.otherToken p.source.terminals)
    (words : Marked.Preserved a g p policy) (logicalOK : logical p = .ok m)
    (program : decodeProgram p m = .ok rows) (eq : e.control = machine p.source rows) :
    Recognizes e c a g p.source policy := by
  obtain ⟨ref, _, _, est, hm, hrows, each⟩ := words
  rw [logicalOK] at hm
  cases hm
  rw [program] at hrows
  cases hrows
  refine ⟨ref, est, ?_⟩
  intro i xs start legal w parts partition
  let d := symbols p.source c
  have accepts : ∀ input, Legal g input →
      (Succeeds e.control ⟨[(0, 0)], framedPrefix p.source c i input ++ [d.eof], []⟩ ↔
        ref.accept i (input.map (Classifier.Input.id c policy.otherToken))) := by
    intro input h
    obtain ⟨valid, classes⟩ := cls.word h
    rw [eq, framedPrefix, classes, List.cons_append]
    apply each i _ start
    simpa only [Handles.ValidTokens, source] using valid
  refine ⟨(Online.complete ok d.err w parts).1, ?_⟩
  intro n spent jobs stop
  let raw := Online.snapshot parts.flatten jobs
  obtain ⟨paused, all⟩ := (Online.complete ok d.err w parts).2 n spent jobs stop
  simp only [List.nil_append] at paused all
  have first : raw.buffer = framedPrefix p.source c i xs := by
    exact (Online.buffer ..).trans partition
  have drop := bounds.plain.drop paused.stored first
  have ready := paused.ready.compact 1 0
  have same : ∀ u, Current e.control d.err (raw.compact 1 0) u ↔
      Reads e.control [(0, 0)] parts.flatten u := by
    intro u
    rw [← Engine.live_iff ok ready, Engine.live_compact e d.err drop 0,
      Engine.live_iff ok paused.ready, all]
  have active : ∀ u ∈ (raw.compact 1 0).active, Enumeration.Started u := by
    intro u head
    have path := (same u).mp ⟨u, head, .inl rfl⟩
    exact Enumeration.started_reads bounds path (.inl (by simp [partition, framedPrefix]))
  have stored := paused.stored.compact drop 0
  refine ⟨drop, ?_, stored, ready, SavedActions.live_eq cells ok ready (SavedActions.buffered stored _),
    Enumeration.public_keys bounds cells ok ready active, same, exhausted ok ready same xs.length, ?_, ?_⟩
  · change raw.buffer.drop 1 = _
    rw [first]
    rfl
  · rw [Engine.accept_iff ok ready, Online.continuation ok ready same, partition]
    exact accepts xs legal
  intro token good
  constructor
  · rw [Engine.canFeed, Online.prefix_iff ok ready same, partition]
    simp [framedPrefix]
  have tail : ∀ suffix, Legal g suffix →
      (Completion e.control d (raw.compact 1 0) (Classifier.Input.classOf c token)
        (suffix.map (Classifier.Input.classOf c)) ↔
      ref.accept i ((xs ++ token :: suffix).map (Classifier.Input.id c policy.otherToken))) := by
    intro suffix valid
    have all : Legal g (xs ++ token :: suffix) := by
      intro y mem
      rcases List.mem_append.mp mem with h | h
      · exact legal y h
      rcases List.mem_cons.mp h with rfl | h
      · exact good
      · exact valid y h
    rw [Completion, Online.continuation ok ready same, partition, ← accepts (xs ++ token :: suffix) all]
    simp [framedPrefix, d]
  refine ⟨tail, ?_, ?_⟩
  · rintro ⟨ks, feasible, done⟩
    obtain ⟨suffix, valid, rfl⟩ := (cls.suffix ks).mp feasible
    exact ⟨suffix, valid, (tail suffix valid).mp done⟩
  · rintro ⟨suffix, valid, done⟩
    exact ⟨_, (cls.suffix _).mpr ⟨suffix, valid, rfl⟩, (tail suffix valid).mpr done⟩

theorem route {r : Route} {s : Source} {out : Table}
    (sharing : ∀ u ∈ r.sharing, u.Valid s) (checked : r.check s out = true)
    (c : Classifier.Evidence) :
    ∃ f, Preserves (control s r.folded) out.machine (letters s) (symbols s c) f := by
  rw [← out.indexed_eq]
  simp only [Route.check] at checked
  cases h : r.sharing with
  | none =>
    simp only [h, Bool.and_eq_true] at checked
    exact ⟨_, Aligned.sound (d := symbols s c) checked.1 checked.2⟩
  | some u =>
    obtain ⟨mid, built, _, _, _, merge, _⟩ := sharing u h
    simp only [h, built, Bool.and_eq_true] at checked
    have before := Aligned.sound (d := symbols s c) checked.1.1.1 checked.1.1.2
    have after := Aligned.sound (d := symbols s c) checked.1.2.1 checked.1.2.2
    have across := Sharing.sound (d := symbols s c) (key := symbol s) merge built
      (Bool.and_eq_true_iff.mpr checked.2) (letters s)
    exact ⟨_, before.trans (across.trans after)⟩

theorem Origin.generated {t : Machine} {n : Nat} {s : Stack} (h : Origin t n s) :
    Generated t s := by
  induction h with
  | root =>
    exact .root
  | step _ _ hit ih =>
    exact .step ih hit
  | pop _ ih =>
    exact .pop ih

def Corresponds (e : Engine) (t : Machine) (limit : Nat) (d : Symbols) : Prop :=
  ∃ f, Preserves t e.control limit d f ∧
    (∀ log i, (∀ u ∈ failed log i, Origin t limit u) →
      Diagnostic t d log i (e.diagnostic d (log.map (Failure.rename f)) i)) ∧
    ∀ x, Snapshot.Supported t limit x →
    let y := x.rename f
    e.Ready y ∧
    (∀ xs, Alphabet limit xs →
      ((∃ v, Current e.control d.err y v ∧ Succeeds e.control ⟨v, xs, []⟩) ↔
        ∃ u, Current t d.err x u ∧ ∃ v, Reads t u xs v)) ∧
    (∀ a, a ∈ (e.expected d y).1 ↔ d.Visible a ∧ Shiftable t d x a) ∧
    (∀ nt, nt ∈ (e.expected d y).2 ↔ nt < d.nts ∧
      ∃ u, Current t d.err x u ∧ Report t d u nt)

theorem corresponds {e : Engine} {t : Machine} {n : Nat} {d : Symbols}
    {f : Position → Position} (ok : e.safe) (p : Preserves t e.control n d f)
    (bound : d.terms + 2 ≤ n) : Corresponds e t n d := by
  refine ⟨f, p, ?_, ?_⟩
  · intro log i h
    apply (p.diagnostic h bound).mp
    apply Engine.diagnostic_spec ok
    rw [failed_map]
    intro v mem
    obtain ⟨u, hit, rfl⟩ := List.mem_map.mp mem
    exact Generated.valid ok (p.origin (h u hit)).generated
  intro x hx
  have ready : e.Ready (x.rename f) := by
    constructor
    · intro u h
      obtain ⟨a, ha, rfl⟩ := Option.map_eq_some_iff.mp h
      exact Generated.valid ok (p.origin (hx.2.1 a ha)).generated
    · intro cp hc
      obtain ⟨c, mem, rfl⟩ := List.mem_map.mp hc
      exact Generated.valid ok (p.origin (hx.2.2 c mem)).generated
  have error : d.err < n := by
    unfold Symbols.err
    omega
  refine ⟨ready, ?_, ?_, ?_⟩
  · intro xs legal
    apply Iff.trans _ (show (∃ v, ∃ u, Current t d.err x u ∧ Reads t u xs v) ↔ _ by
      exact ⟨fun ⟨v, u, h, path⟩ => ⟨u, h, v, path⟩, fun ⟨u, h, v, path⟩ => ⟨v, u, h, path⟩⟩)
    rw [← (p.continuation hx error legal).exists_iff]
    constructor
    · rintro ⟨s, live, run⟩
      obtain ⟨v, path⟩ := (Engine.succeeds ok (Engine.current_valid ok ready live) xs []).mp run
      exact ⟨v, s, live, path⟩
    · rintro ⟨v, s, live, path⟩
      exact ⟨s, live, (Engine.succeeds ok (Engine.current_valid ok ready live) xs []).mpr ⟨v, path⟩⟩
  · intro a
    rw [Engine.expected_iff ok ready]
    exact and_congr_right fun vis => p.shift hx error (Nat.lt_of_lt_of_le vis.1 bound)
  · intro nt
    rw [Engine.report_iff ok ready]
    exact and_congr_right fun lt => p.report hx error lt

/-- Prefix success is already fixed by the conflict-resolved LR builder.
    Forced unit and terminal folds change the depth at which a shift is
    reached. They cannot change whether the requested shifts all occur. -/
def RawShifts (e : Engine) (before : Machine) (limit : Nat) (d : Symbols) :=
  ∀ (parts : List (List Nat)), Alphabet limit parts.flatten →
  ∀ w n spent jobs,
    Chunks.suspend e.control w n [.visit ⟨[(0, 0)], [], []⟩] parts = some (spent, jobs) →
    let x := Online.snapshot parts.flatten jobs
    ∀ k, k < d.terms + 2 →
      (e.canShift d x k = true ↔ Succeeds before ⟨[(0, 0)], parts.flatten ++ [k], []⟩)

theorem raw_shifts {e : Engine} {before mid : Machine} {limit : Nat}
    {trim : List Nat → Trace → Trace → Prop} {d : Symbols} (ok : e.safe)
    (early : Simulates before mid limit trim) (later : DFS.Correspond mid e.control limit)
    (bound : d.terms + 2 ≤ limit) : RawShifts e before limit d := by
  intro parts legal w n spent jobs stop x k column
  obtain ⟨ready, same⟩ := Online.paused ok stop d.err
  rw [Online.prefix_iff ok ready same]
  have input : Alphabet limit (parts.flatten ++ [k]) := by
    intro i hi
    rcases List.mem_append.mp hi with mem | mem
    · exact legal i mem
    obtain rfl := List.mem_singleton.mp mem
    exact Nat.lt_of_lt_of_le column bound
  have nonempty {xs ys : List Trace} (size : xs.length ≤ ys.length) (h : xs ≠ []) : ys ≠ [] := by
    rintro rfl
    exact h (List.eq_nil_of_length_eq_zero (Nat.eq_zero_of_le_zero size))
  have align := later (parts.flatten ++ [k]) input
  constructor
  · rintro ⟨n, yes⟩
    obtain ⟨depth, lift⟩ := (early (parts.flatten ++ [k]) input n).2
    rw [← align n] at yes
    exact ⟨depth, nonempty lift.length_le yes⟩
  · rintro ⟨depth, yes⟩
    exists depth
    rw [← align depth]
    exact nonempty (early (parts.flatten ++ [k]) input depth).1 yes

def Valid (c : Classifier.Evidence) (a g : Values.Snapshot) (policy : LR.Policy)
    (p : Payload) (r : Route) (raw : Array State) : Prop :=
  ∃ m img, logical p = .ok m ∧ Layout.decode p = .ok img ∧
    img = Layout.logicalImage p.source m ∧ decodeProgram p m = .ok img.program ∧
    let e := engine p.source (img.table p.source)
    (∀ entry ∈ e.table.entries, Layout.coherent entry.cell = true) ∧
    Layout.GotoRows e.table img.states ∧
    Enumeration.Bounded e (symbols p.source c) ∧
    e.safe ∧ Exact e c g p.source ∧ Online.Incremental e p.source.terminals ∧
    LocalDepth e ∧ (∀ d, DFS.Bounded p d → Depth e p.source d) ∧
    RawShifts e (control p.source raw) (letters p.source) (symbols p.source c) ∧
    Recognizes e c a g p.source policy ∧
    Corresponds e (control p.source r.folded) (letters p.source) (symbols p.source c)

theorem verify_sound {c : Classifier.Evidence} {a g : Values.Snapshot} {policy : LR.Policy}
    {p : Payload} {r : Route} {raw : Array State}
    (source : a.ir.owners.size = g.ir.owners.size)
    (dfs : DFS.verify p = .ok ()) (layout : Layout.verify p = .ok ())
    (cls : Classifier.Valid c g policy.otherToken p.source.terminals)
    (words : Marked.Preserved a g p policy)
    (early : Simulates (control p.source raw) (control p.source r.folded) (letters p.source)
      (r.hidden p.source raw))
    (sharing : ∀ u ∈ r.sharing, u.Valid p.source) (aligned : r.checkLayout p = .ok ()) :
    Valid c a g policy p r raw := by
  -- First identify the program and the decoded table used by the engine.
  obtain ⟨m, logicalOK, _, decoded, progress⟩ := DFS.verify_sound dfs
  obtain ⟨image, cells, gotos, bounds⟩ := Layout.sound layout logicalOK
  have same := (DFS.check_sound decoded).2.2.2
  have ok := safe progress

  -- Transport the query results along the checked route to the folded rows.
  simp only [Route.checkLayout, logicalOK, bind, Except.bind, Route.checkRows] at aligned
  split at aligned
  case isFalse =>
    contradiction
  rename_i checked
  obtain ⟨f, transport⟩ := route sharing checked c
  refine ⟨m, Layout.logicalImage p.source m, logicalOK, image, rfl, same, cells, gotos,
    bounds, ok, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
  · exact exact_queries ok cells cls
  · exact Online.incremental ok p.source.terminals
  · exact local_depth ok
  · intro d
    exact depth ok logicalOK same rfl
  · apply raw_shifts ok early (Route.sound sharing checked)
    apply Nat.le_add_right
  · exact recognizes ok bounds cells source cls words logicalOK same rfl
  · apply corresponds ok transport
    apply Nat.le_add_right

end RustyLR.Queries
