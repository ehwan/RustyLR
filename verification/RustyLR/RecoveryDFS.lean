import RustyLR.RecoveryReplay
import RustyLR.RecoveryStack
import RustyLR.Postorder

/-! Use the decoded DFS machine for the single-lookahead query. This
    includes synthetic error, compressed positions and delayed shifts.
    A cutoff cannot authorize a pop, a retry or a discard. -/
namespace RustyLR.Recovery.Table
open Storage

def terminal (count : Nat) (sym : Encoding.Symbol) : Nat :=
  match sym.1 with
  | 0 => sym.2
  | 1 => count
  | 2 => count + 1
  | _ => count + 2 + sym.2

theorem symbol (src : Encoding.Source) (k : Nat) :
    terminal src.terminals (DFS.symbol src k) = k := by
  unfold DFS.symbol
  repeat' first | split | solve | simp [terminal] <;> omega

def request (k : Nat) (s : Stack) : DFS.Config := ⟨s.map unpack,[k],[]⟩

/-- Preserve every reduction ID in execution order. The last shift is
    kept separate so rejection can never change syntactic viability. -/
def project (t : DFS.Machine) (c : DFS.Config) : DFS.Trace → Route
  | .reduce id :: ms =>
    let r := project t (DFS.child t c (.reduce id)) ms
    (id::r.1,r.2)
  | _ => ([],c.stack.map pack)

def query (t : DFS.Machine) (n : Nat) (c : DFS.Config) : Option (List Route) :=
  if DFS.covered t n c then some ((DFS.paths t n c).map (project t c)) else none

def probe (t : DFS.Machine) (count n : Nat) : Probe :=
  fun sym s => query t n (request (terminal count sym) s)

def execute (t : DFS.Machine) (count : Nat) (allow : Permit) : Execute := fun sym r => do
  guard (allow sym r)
  let after ← DFS.transition t (request (terminal count sym) r.2) .shift
  return after.stack.map pack

theorem query_empty {t n c} : query t n c = some [] ↔
    DFS.covered t n c = true ∧ ¬ ∃ ms, DFS.Exec t c ms := by
  rw [← DFS.succeeds_iff]
  unfold query
  split
  · rename_i ok
    have stable := DFS.succeeds_stable (xs := DFS.paths t n c) (n := n)
      (fun _ le => congrArg List.length (DFS.paths_stable ok le))
    simp [ok,stable]
  · simp_all

theorem compatible (t : DFS.Machine) (count a b : Nat) :
    Compatible (probe t count a) (probe t count b) := by
  intro sym s x y left right
  unfold probe query at left right
  split at left <;> try contradiction
  split at right <;> try contradiction
  rename_i l r
  cases left
  cases right
  rcases Nat.le_total a b with h | h
  · rw [DFS.paths_stable l h]
  · rw [DFS.paths_stable r h]

/-- On any stack in the checked graph, the existing DFS proof supplies
    a finite depth. Its LIFO execution restores all older jobs and yields
    exactly the traces used here, including duplicates and failed searches. -/
theorem ordered {t : DFS.Table} {r : DFS.Ranking} (ok : r.checks t = true)
    (c : DFS.Config) (valid : DFS.Ranking.Valid r c.stack) :
    ∃ n paths, query t.machine n c = some (paths.map (project t.machine c)) ∧
      (∀ d ≥ n, DFS.paths t.machine d c = paths) ∧
      ∀ w older, DFS.Runs t.machine w (.visit c :: older) paths older := by
  obtain ⟨n,finite⟩ := DFS.Ranking.complete ok c valid
  exact ⟨n,DFS.paths t.machine n c,by simp [query,finite],
    fun _ => DFS.paths_stable finite,fun w older => DFS.enumerate _ w c n finite older⟩

theorem empty_collect {f : α → Option (List β)} {xs} :
    collect f xs = some [] ↔ ∀ x ∈ xs, f x = some [] := by
  induction xs with
  | nil => simp [collect]
  | cons x xs ih =>
    rw [List.forall_mem_cons,← ih]
    cases h : f x <;> cases j : collect f xs <;> simp [collect,h,j]

theorem gate {t count n enabled sym jobs ss} :
    inspect (probe t count n) enabled sym [] jobs = .panic ss ↔
    jobs.drain = some ss ∧ enabled = true ∧ sym.1 = 0 ∧ ss ≠ [] ∧
    ∀ stack ∈ ss, let c := request (terminal count sym) stack
                  DFS.covered t n c = true ∧ ¬ ∃ ms, DFS.Exec t c ms := by
  simp only [panic_iff,empty_collect,probe,query_empty]

/-- The term_action fast path is safe on chains, even at offset zero.
    Also exclude a synthetic shift from the implicit bottom frame. -/
def errorRows (count : Nat) (w : Width) (t : DFS.Table) : Bool :=
  t.entries.all fun e => e.term != count || (w e.src.1 == 1 && e.src != (0,0))

theorem error_row {count w t q qs n routes}
    (ok : errorRows count w t = true)
    (hit : query t.machine n ⟨q::qs,[count],[]⟩ = some routes) (live : routes ≠ []) :
    w q.1 = 1 ∧ q ≠ (0,0) := by
  have enabled : DFS.order (t.lookup q count).plan ≠ [] := by
    intro miss
    cases n <;> simp [query,DFS.covered,DFS.paths,DFS.accepted,DFS.moves,DFS.Table.machine,
      miss] at hit
    exact live hit
  unfold DFS.Table.lookup at enabled
  split at enabled
  · rename_i e he
    have matchKeys := Array.find?_some he
    simp only [Bool.and_eq_true,beq_iff_eq] at matchKeys
    obtain ⟨rfl,rfl⟩ := matchKeys
    have checked := Array.all_eq_true_iff_forall_mem.mp ok e (Array.mem_of_find?_eq_some he)
    simpa using checked
  · simp [DFS.order] at enabled

def graph (s : Encoding.Source) (t : DFS.Table) :=
  restrict (width s) (DFS.Ranking.synthesize t (s.states.foldl (fun n row => n + row.gotos.size) 0))

/-- The extra check is local to this refinement. The production
    certificate format and the set of accepted grammars stay unchanged. -/
def load (p : Encoding.Payload) : Except String DFS.Table := do
  DFS.verify p
  let m ← Encoding.logical p
  let rows ← DFS.decodeProgram p m
  let t := DFS.table p.source rows
  unless (graph p.source t).checks t && errorRows p.source.terminals (width p.source) t do
    throw "unverified compressed recovery stack"
  return t

theorem load_sound {p t} (ok : load p = .ok t) :
    DFS.Ordered p ∧ (∃ m, Encoding.logical p = .ok m ∧
      DFS.decodeProgram p m = .ok (DFS.reference m) ∧ t = DFS.table p.source (DFS.reference m)) ∧
    (graph p.source t).checks t = true ∧ errorRows p.source.terminals (width p.source) t = true := by
  cases checked : DFS.verify p with
  | error e => simp [load,checked,bind,Except.bind] at ok
  | ok u =>
    obtain ⟨m,logical,_,rows,_⟩ := DFS.verify_sound checked
    have decoded := (DFS.check_sound rows).2.2.2
    simp only [load,checked,logical,decoded,bind,Except.bind] at ok
    split at ok
    · rename_i good
      cases ok
      exact ⟨DFS.verified_prefix checked,⟨m,logical,decoded,rfl⟩,Bool.and_eq_true_iff.mp good⟩
    · contradiction

private theorem recorded {t : DFS.Machine} {m c} (ok : (DFS.transition t c m).isSome = true) :
    let next := DFS.child t c m
    next.history = m :: c.history ∧
    next.input = (if m = .shift then c.input.tail else c.input) ∧
    DFS.transition t {c with history := []} m = some {next with history := [m]} := by
  rcases c with ⟨_|⟨q,qs⟩,_|⟨a,as⟩,h⟩ <;> try solve | simp [DFS.transition] at ok
  cases m with
  | reduce id =>
    cases rule : t.rule id with
    | none => simp [DFS.transition,rule] at ok
    | some arg =>
      obtain ⟨lhs,n⟩ := arg
      simp only [DFS.child,DFS.transition,rule,bind,Option.bind] at ok ⊢
      split at ok
      · rename_i s _ drop
        cases go : t.goto s lhs <;> simp [drop,go] at ok ⊢
      · contradiction
  | shift =>
    cases edge : (t.lookup q a).edge with
    | none => simp [DFS.transition,edge] at ok
    | some e =>
      cases append : e.append with
      | none => simp [DFS.child,DFS.transition,edge,append]
      | some n =>
        by_cases hit : (List.drop n (q::qs)).head? = some e.target <;>
          simp [DFS.child,DFS.transition,edge,append,guard,hit,-List.head?_drop] at ok ⊢
        contradiction

/-- Each projection is an executable sequence of reductions followed by
    exactly one shift. Reconstructing the pre-shift stack and performing
    that shift gives the same post-stack, even at a nonzero chain offset. -/
theorem project_sound {t : DFS.Table} {w r n c k tr}
    (ok : (restrict w r).checks t = true)
    (valid : DFS.Ranking.Valid (restrict w r) c.stack) (one : c.input = [k])
    (hit : tr ∈ DFS.paths t.machine n c) :
    ∃ ms after, tr = c.history.reverse ++ ms ∧ DFS.Exec t.machine c ms ∧
      ms = (project t.machine c ms).1.map DFS.Move.reduce ++ [.shift] ∧
      DFS.Ranking.Valid (restrict w r) after ∧
      (DFS.transition t.machine (request k (project t.machine c ms).2) .shift).map
        (·.stack) = some after := by
  induction n generalizing c with
  | zero => contradiction
  | succ n ih =>
    have notDone : DFS.accepted c = false := by simp [DFS.accepted,one]
    simp only [DFS.paths,notDone,Bool.false_eq_true,↓reduceIte,List.mem_flatMap] at hit
    obtain ⟨m,enabled,more⟩ := hit
    obtain ⟨legal,childOK,_⟩ := DFS.Ranking.step ok valid enabled
    obtain ⟨log,input,step⟩ := recorded legal
    rw [one] at input
    cases m with
    | reduce id =>
      obtain ⟨ms,after,h,run,shape,post,shift⟩ := ih childOK (by simpa using input) more
      refine ⟨.reduce id::ms,after,?_,.step enabled run,?_,post,shift⟩
      · simpa [log] using h
      · simpa [project] using shape
    | shift =>
      let d := DFS.child t.machine c .shift
      have endInput : d.input = [] := by simpa using input
      have live : d.stack ≠ [] := by
        generalize d.stack = xs at *
        cases childOK <;> simp
      have done : DFS.accepted d = true := by simp [DFS.accepted,endInput,live]
      change tr ∈ DFS.paths _ n d at more
      cases n with
      | zero => contradiction
      | succ n =>
        have finish : tr = d.history.reverse := by simpa [DFS.paths,done] using more
        refine ⟨[.shift],d.stack,?_,.step enabled (.done done),rfl,childOK,?_⟩
        · simpa [d,log] using finish
        · have eq : request k (project t.machine c [.shift]).2 = {c with history := []} := by
            simp [project,request,(represented valid).2,one]
          rw [eq,step]
          rfl

/-- Retry the original lookahead once on the shifted error stack. A
    syntactically live retry whose actions all reject yields no result.
    Discard is possible exactly when even unrestricted DFS cannot shift. -/
theorem retry_syntax {t count n act sym popped s out}
    (done : retry (probe t count n) act sym popped s = some out) :
    let c := request (terminal count sym) s
    ((.discard popped,s) ∈ out ↔ ¬ ∃ ms, DFS.Exec t c ms) ∧
    (∀ after, (.retry popped,after) ∈ out ↔
      ∃ tr ∈ DFS.paths t n c, act sym (project t c tr) = some after) := by
  let c := request (terminal count sym) s
  cases q : query t n c with
  | none =>
    have cut : probe t count n sym s = none := q
    simp [retry,cut] at done
  | some routes =>
    have full : DFS.covered t n c = true := by
      unfold query at q
      split at q <;> first | assumption | contradiction
    have absent := query_empty (t := t) (n := n) (c := c)
    rw [q,Option.some.injEq,and_iff_right full] at absent
    have mapped : (DFS.paths t n c).map (project t c) = routes := by
      simpa [query,full] using q
    have ran : probe t count n sym s = some routes := q
    have live (after) : (∃ tr ∈ DFS.paths t n c, act sym (project t c tr) = some after) ↔
        after ∈ routes.filterMap (act sym) := by
      rw [← mapped]
      simp [List.mem_filterMap]
    change (((.discard popped,s) ∈ out ↔ ¬ ∃ ms, DFS.Exec t c ms) ∧
      (∀ after, (.retry popped,after) ∈ out ↔ ∃ tr ∈ DFS.paths t n c, act sym (project t c tr) = some after))
    simp only [← absent,live]
    cases routes <;> simp [retry,ran] at done <;> simp [← done]

end RustyLR.Recovery.Table
