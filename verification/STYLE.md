# Lean style for RustyLR

Use these suggestions when writing Lean in `verification/` and `research/`.
Choose the form that makes the argument easy to follow and easy to change.
When editing an existing proof, keep the surrounding style where it reads well.

## Make the statement easy to read

- Let the reader see the inputs and assumptions in the declaration. Explicit
  types and grouped binders such as `{n k : Nat}` often help. Use `variable`
  for context shared by several results.
- In a file with several stages, a short `/-! ... -/` introduction can explain
  how the definitions, checker and soundness proof fit together.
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
bound. Naming the bounds makes it clear why their maximum works for both.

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
  rw [prefix_a fuel enough_a k, prefix_b fuel enough_b k]
```

## Keep proofs easy to change

- Use descriptive names such as `prefix_a` and `covered_next` for facts you
  will refer to later. A typed `have` can state a useful intermediate goal.
  When a lemma already makes the result clear, `have name := lemma args` works well.
- Keep a fact local if it depends on a choice made in that branch. Consider
  a private lemma when several proofs unpack the same invariant. In
  [`DFS.lean`](RustyLR/DFS.lean), `covered_children` lets `paths_stable` and
  `enumerate` use the coverage of each child without unfolding `covered` twice.
- Prefer named cases or bullets when branches need different arguments.
  If a chain of `;`, `<;>` or `first` makes it hard to see which goal a
  tactic solves, write the branches out. For identical steps, `all_goals`
  can keep the proof short.
- A short `exact` is often enough. If an application hides several subproofs
  or needs a long sequence of `_` arguments, try `apply` or `refine` and
  give each obligation its own line.
- Group rewrites that perform one calculation. Once the key facts are
  visible, let `simp` handle routine reductions and `omega` handle integer
  bounds.

The [trust boundary](README.md#trust-boundary) and
[development checks](README.md#development-checks) cover proof validation.
