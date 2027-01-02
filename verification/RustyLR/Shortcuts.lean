import RustyLR.Semantics
import RustyLR.Encoding

/-! Local reference operations for reductions moved onto an incoming edge.
   Factor control (enabled lookaheads) from the payload and extent. -/
namespace RustyLR.Shortcuts
open Semantics

variable {L V : Type}

/-- After a reduction that does not read the child's value the new
    frame has no payload. The symbol still contributes its extent. -/
def unit (action : String) (value : Option V) : Option (Option V) :=
  if action == "Identity(0)" then some value
  else if action == "None" then some none
  else none

def unitPush (action : String) : Option Bool :=
  if action == "Identity(0)" then some true
  else if action == "None" then some false
  else none

theorem unit_sound (loc : Locations L) {action : String} {push : Bool}
    (h : unitPush action = some push) (v : Option V) (span : Option L) :
    (unit action v, extent loc [span]) = (some (if push then v else none), span) := by
  have single : extent loc [span] = span := by
    cases span
    all_goals rfl
  rw [single]
  unfold unitPush at h
  unfold unit
  split
  all_goals simp_all

inductive Op where
  | init | optional | append | emptyInit | emptyAppend
  deriving DecidableEq

def action : Op → Nat → String
  | .init, _ => "VecInit(0)"
  | .optional, _ => "OptionSome(0)"
  | .append, extra => "VecPush { vec_idx: 0, elem_idx: " ++ toString (extra + 1) ++ " }"
  | _, _ => "None"

def tag : Op → Nat
  | .init | .optional => 1
  | .append => 2
  | .emptyAppend => 3
  | .emptyInit => 4

/-- The initializer dispatches on the production id as well as the tag. -/
def matchesFold (op : Op) (body : String) (id extra : Nat) (word : Encoding.Words) : Bool :=
  body == action op extra && word == #[tag op, id, extra]

inductive Payload (V : Type) where
  | empty | optional (x : V) | list (xs : List V)

/-- Direct interpretation of the RHS values. Separator values are dead. -/
def pattern (op : Op) (xs : List V) (x : V) : Payload V :=
  match op with
  | .init => .list [x]
  | .optional => .optional x
  | .append => .list (xs ++ [x])
  | _ => .empty

/-- Decode the selected operation on the retained list and shifted item. -/
def fused (word : Encoding.Words) (body : String) (xs : List V) (x : V) : Option (Payload V) :=
  match word[0]? with
  | some 1 => if body == "OptionSome(0)" then some (.optional x) else some (.list [x])
  | some 2 => some (.list (xs.concat x))
  | some 3 | some 4 => some .empty
  | _ => none

theorem fold_sound {op : Op} {body : String} {id extra : Nat} {word : Encoding.Words}
    (ok : matchesFold op body id extra word = true) (xs : List V) (x : V) :
    fused word body xs x = some (pattern op xs x) ∧ word[1]? = some id ∧ word[2]? = some extra := by
  simp [matchesFold] at ok
  obtain ⟨rfl, rfl⟩ := ok
  cases op
  all_goals simp [pattern, fused, tag, action, List.concat_eq_append]

/-- Folding one more item into a list preserves the source interval,
    including every popped separator and a shifted zero-width token. -/
theorem append_extent (loc : Locations L) (items separators : List (Option L)) (x : L) :
    extent loc (items ++ separators ++ [some x]) =
      cover loc (extent loc items) (extent loc (separators ++ [some x])) := by
  rw [List.append_assoc, extent_append]

end RustyLR.Shortcuts
