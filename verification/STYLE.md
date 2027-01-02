# Lean style for RustyLR

Write proofs so a reader can follow the argument from top to bottom. These
conventions apply to handwritten Lean in `verification/` and `research/`,
including executable checks and fixtures. Use the [frontend refresh
procedure](Frontend.md) to update the generated `RustyLR/FrontendData.lean`.

## Modules and declarations

- Organize each file around a verification question. In a file with several
  stages, open with a short `/-! ... -/` paragraph describing their order and
  the contract they establish. Keep related definitions and proofs together.
- Give each declaration parameter a type, including implicit parameters.
  Group adjacent parameters of the same type, as in `{n k : Nat}`. Keep the
  argument order and names of existing public declarations stable.
- Use `section` and `variable` for context shared across several declarations.
  State assumptions used by just one theorem on that theorem. Keep public
  statements readable with the original definitions and standard Lean syntax.
- Give local facts descriptive `snake_case` names such as `depth_le`,
  `covered_next` and `prefix_a`. Short names work well for a state, index or
  induction hypothesis if its role is clear. Use a local `let` for a repeated
  expression. Avoid new notation to shorten a proof.

## Proofs

Put one conceptual step on each line. Indent by two spaces. Use a space
after commas and around infix operators such as `::` and `++`. Begin each
logical phase with a blank line and, when the reason for the step is not
obvious, one or two lines of English comments. Use ASCII math in comments.
Keep Lean's usual symbols in code. Explain why a step preserves an invariant
or why a case is impossible. Skip commentary that repeats the tactic.

- Start the tactic sequence on the next line after a declaration's `:= by`,
  a local `have ... := by` or the `=>` of an induction or case alternative.
  Keep the same indentation while a single goal remains. Use named cases or
  `·` for branches. Keep short pattern matches in executable definitions compact.
- Do not chain tactics with `;` or `<;>`, or search through proof branches
  with `first`. Use `all_goals` when every remaining case needs the same
  mechanical step. Keep separate statements in a `do` block on separate lines.
- Write `have name : proposition := by` for a substantive intermediate fact.
  Use `have name := lemma args` when the application already identifies the
  result. Keep facts that depend on a local choice here. Extract a
  `private theorem` when it expresses an independent step or removes repeated
  unpacking. See [how two proofs use `covered_children`](RustyLR/DFS.lean).
- Close a goal directly with `exact` for a short application with up to two
  simple premises. For several premises or a nontrivial argument, prefer
  `apply` and prove the obligations separately. Use `refine` with `?_` for
  dependent witnesses when the surrounding constructor establishes the goal.
- Let Lean infer arguments from the goal. Avoid strings of positional `_`,
  explicit `@` applications and named internal parameters. Name an intermediate
  result or give it a type first. Supply a named argument when a dependent
  index or witness remains ambiguous. Wildcards in patterns and discarded
  hypotheses are fine.
- Group rewrites that perform one calculation. Separate unfolding, applying
  the induction hypothesis and simplifying the result. Use `simp` for local
  computation, `simpa ... using` for a final conversion, and `omega` for
  mechanical integer bounds after stating the facts that matter. Preserve
  the [axiom policy](README.md#trust-boundary).

## Example

In [`window_order`](RustyLR/DFS.lean) each preview window reaches the same
ordered reference result. Naming the two bounds explains why their maximum
suffices for any requested prefix.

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

## Checks

From the repository root, run the syntax check, build the modules and audit
the results. Run the [relevant fixtures](README.md#development-checks) for
the proof or executable you changed.

```sh
(cd verification && lake env lean Style.lean && lake build && lake env lean Audit.lean)
```

[Style.lean](Style.lean) parses the source with the pinned Lean toolchain.
It checks declaration binders, proof layout, tactic chaining, `first` and
statement separators. The [bootstrap job](../scripts/bootstrap_test.sh) runs
the same check. Review names, comments, helper boundaries and the choice of
automation when reading the proof.
