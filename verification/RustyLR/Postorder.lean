import RustyLR.Language
import RustyLR.Shortcut

/-! A syntax tree records its terminals and the exact production index
    at every node. Its postorder is the sequence of shifts and reductions,
    with duplicate right sides still distinguished. -/
namespace RustyLR.Language
open DFS

def catalog (g : Grammar) : Array (Nat × Rhs) :=
  ((List.range g.size).flatMap fun i => (rules g i).map (i,·)).toArray

theorem catalog_iff {g : Grammar} {i p} :
    (∃ id : Nat, (catalog g)[id]? = some (i,p)) ↔ p ∈ rules g i := by
  rw [← Array.mem_iff_getElem?,catalog,List.mem_toArray,List.mem_flatMap]
  constructor
  · rintro ⟨j,_,hit⟩
    obtain ⟨x,mem,h⟩ := List.mem_map.mp hit
    cases h
    exact mem
  · intro h
    refine ⟨i,List.mem_range.mpr ?_,List.mem_map.mpr ⟨p,h,rfl⟩⟩
    apply Classical.byContradiction
    intro bad
    simp [rules,Array.getElem?_eq_none (Nat.le_of_not_gt bad)] at h

inductive Postorder (g : Grammar) : Rhs → Word → Trace → Prop where
  | nil : Postorder g [] [] []
  | token {a ids xs w tr} : a ∈ ids → Postorder g xs w tr →
      Postorder g (.tokens ids::xs) (a::w) (.shift::tr)
  | node {i p id xs u w trace tr} : (catalog g)[id]? = some (i,p) →
      Postorder g p u trace → Postorder g xs w tr →
      Postorder g (.nt i::xs) (u ++ w) (trace ++ .reduce id::tr)

variable {g : Grammar}

theorem Postorder.append {xs ys u v a b} (left : Postorder g xs u a)
    (right : Postorder g ys v b) : Postorder g (xs ++ ys) (u ++ v) (a ++ b) := by
  induction left with
  | nil => exact right
  | token read _ tail => exact .token read tail
  | node prod base _ _ tail =>
    simp only [List.cons_append,List.append_assoc]
    exact .node prod base tail

theorem Postorder.erase {p w tr} (h : Postorder g p w tr) : Seq (Derives g) p w := by
  induction h with
  | nil => exact .nil
  | @token a ids xs w tr read _ tail =>
    exact .cons (u := [a]) ⟨a,read,rfl⟩ tail
  | node prod _ _ first tail =>
    exact .cons (least_closed g _ _ ⟨_,catalog_iff.mp ⟨_,prod⟩,first⟩) tail

theorem Postorder.derives {i w tr} (h : Postorder g [.nt i] w tr) : Derives g i w := by
  cases h.erase with
  | cons read rest =>
    cases rest
    simpa [Reads] using read

def Plain (g : Grammar) := ∀ i p, p ∈ rules g i → Atom.any ∉ p

def Traced (g : Grammar) : Val := fun i w => ∃ tr, Postorder g [.nt i] w tr

private theorem listed {p w} (seq : Seq (Traced g) p w) (plain : Atom.any ∉ p) :
    ∃ tr, Postorder g p w tr := by
  induction seq with
  | nil => exact ⟨[],.nil⟩
  | @cons x xs u v read _ tail =>
    simp only [List.mem_cons,not_or] at plain
    obtain ⟨t,h⟩ := tail plain.2
    cases x with
    | any => exact False.elim (plain.1 rfl)
    | nt i =>
      obtain ⟨tr,first⟩ := read
      exact ⟨_,first.append h⟩
    | tokens ids =>
      obtain ⟨z,hit,rfl⟩ := read
      exact ⟨_,.token hit h⟩

theorem postorder_iff (plain : Plain g) (i w) : Derives g i w ↔ Traced g i w := by
  refine ⟨fun d => d _ ?_,fun ⟨_,tree⟩ => tree.derives⟩
  rintro j u ⟨p,rule,seq⟩
  obtain ⟨id,entry⟩ := catalog_iff.mpr rule
  obtain ⟨tr,tree⟩ := listed seq (plain _ _ rule)
  exact ⟨_,by simpa using Postorder.node entry tree .nil⟩

end RustyLR.Language

namespace RustyLR.DFS

/-- Follow one specified sequence, independently of branch ordering. -/
inductive Exec (t : Machine) : Config → Trace → Prop where
  | done {c} : accepted c = true → Exec t c []
  | step {c m tr} : m ∈ order (moves t c) → Exec t (child t c m) tr → Exec t c (m::tr)

variable {t : Machine} {c : Config}

theorem Exec.succeeds {tr} (h : Exec t c tr) : Succeeds t c := by
  induction h with
  | done endOK => exact ⟨1,by simp [paths,endOK]⟩
  | @step c m tr hit _ ih =>
    obtain ⟨n,live⟩ := ih
    obtain ⟨result,h⟩ := List.exists_mem_of_ne_nil _ live
    refine ⟨n+1,?_⟩
    rw [paths]
    split
    · simp
    · exact List.ne_nil_of_mem (List.mem_flatMap.mpr ⟨m,hit,h⟩ : result ∈ _)

theorem succeeds_iff : Succeeds t c ↔ ∃ tr, Exec t c tr := by
  refine ⟨?_,fun ⟨_,run⟩ => run.succeeds⟩
  rintro ⟨k,live⟩
  induction k generalizing c with
  | zero => contradiction
  | succ k ih =>
    rw [paths] at live
    split at live
    · exact ⟨[],.done (by assumption)⟩
    obtain ⟨result,h⟩ := List.exists_mem_of_ne_nil _ live
    obtain ⟨m,hit,next⟩ := List.mem_flatMap.mp h
    obtain ⟨tr,run⟩ := ih (List.ne_nil_of_mem next)
    exact ⟨_,.step hit run⟩

end RustyLR.DFS
