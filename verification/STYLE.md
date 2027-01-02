# Lean style for RustyLR

Use these suggestions when writing Lean in `verification/` and `research/`.
Choose the form that makes the argument easy to follow and easy to change.
When editing an existing proof, keep the surrounding style where it reads well.

## Start with the statement

- Start with the conclusion callers need and include only the assumptions
  it relies on. Independent facts are easier to find as separate lemmas.
- Keep facts about a shared witness together. In [`mapped_row`](RustyLR/Tables.lean),
  the lookup, translation and outgoing edges must all refer to the same row.
  Splitting `∃ row, P row ∧ Q row` into two existentials loses that guarantee.
- Let the reader see the inputs and assumptions in the declaration. Explicit
  types and grouped binders such as `{n k : Nat}` often help. Use `variable`
  for context shared by several results.
- In a file with several stages, a short `/-! ... -/` introduction can explain
  how the definitions, verifier and soundness proof fit together.
- Prefer familiar Lean notation. A local `let` can give a repeated expression
  a name without making readers learn new syntax.

## Show the steps that matter

A single calculation can stay on one line.

```lean
example (xs : List Nat) : xs.reverse.length = xs.length := by simp
```

For a longer proof, aim for one idea per line. A blank line and a short
English comment can explain why the next step works. Use ASCII math in
comments and Lean's usual symbols in code.

In [`window_order`](RustyLR/DFS.lean), each preview window has its own fuel
bound. Naming the bounds explains the choice of `max`. The `calc` block
shows the common prefix that connects the two observations.

```lean
theorem window_order (t : Machine) (a b : Window) (c : Config) (n : Nat)
    (finite : covered t n c = true) :
    ∃ bound, ∀ fuel ≥ bound, ∀ k, observe t a c fuel k = observe t b c fuel k := by
  -- Each window has its own fuel bound for the same ordered paths.
  obtain ⟨bound_a, prefix_a⟩ := ordered_prefix t a c n finite
  obtain ⟨bound_b, prefix_b⟩ := ordered_prefix t b c n finite

  -- Once both bounds are met, each window returns the same prefix.
  exists max bound_a bound_b
  intro fuel fuel_ge k
  obtain ⟨enough_a, enough_b⟩ := Nat.max_le.mp fuel_ge
  calc
    observe t a c fuel k = some (requested k (paths t n c)) := prefix_a fuel enough_a k
    _ = observe t b c fuel k := (prefix_b fuel enough_b k).symm
```

## Keep proofs easy to change

- Look for a lemma in RustyLR or Lean's standard library before opening up
  a definition. For example, [`Engine.enabled`](RustyLR/Queries.lean) lets
  [online queries](RustyLR/QueryOnline.lean) relate moves to choices without
  repeating the case split on the stack. Try `exact?` or `apply?` while exploring.
- Use descriptive names such as `prefix_a` and `covered_next` for facts you
  will refer to later. A typed `have` can state a useful intermediate goal.
  When a lemma already makes the result clear, `have name := lemma args` works well.
- Keep a fact local if it depends on a choice made in that branch. In
  [`QueryOnline.lean`](RustyLR/QueryOnline.lean), `projection` uses a local
  `have active` for the current stack. The private lemma `saved_iff` describes
  the remaining jobs, which both `projection` and `Paused.discard` need.
- Prefer named cases or bullets when branches need different arguments.
  If a chain of `;`, `<;>` or `first` makes it hard to see which goal a
  tactic solves, write the branches out. For identical steps, `all_goals`
  can keep the proof short.
- A direct proof such as `:= rfl` often suffices. If an application hides
  several subproofs or needs a long sequence of `_` arguments, try `apply`
  or `refine` and give each obligation its own line.
- Use `rw` for a direct substitution and `calc` when a reader needs to see
  an intermediate expression. Keep choices like a witness or an induction
  visible, then let `simp` or `omega` finish routine steps.
- Try `simpa [...] using h` when a fact nearly matches the goal. If later
  tactics rely on the exact shape of a simplified goal, `simp only [...]`
  makes those dependencies explicit. `simp?` can help find the lemmas.

The [trust boundary](README.md#trust-boundary) and
[development checks](README.md#development-checks) cover proof validation.

## Style references

These sources informed the examples. The suggestions above stand on their own.

- [Rocq / MathComp style guide](https://github.com/ehwan/rocq-mathcomp-numerical-analysis/blob/main/STYLE.md)
  for one idea per line, short comments and practical automation.
- [Trail of Bits, Writing Lean Proofs](https://github.com/trailofbits/skills/blob/main/plugins/writing-lean-proofs/skills/writing-lean-proofs/SKILL.md)
  for designing statements, structuring proofs and extracting lemmas.
- [CBirkbeck, mathlib-quality](https://github.com/CBirkbeck/mathlib-quality)
  for reusing existing lemmas and deciding which claims belong together.
