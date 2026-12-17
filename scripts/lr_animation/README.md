# LR(1) & GLR Parsing Animation Generators

Zero-dependency Python 3 generators that construct canonical LR(1) automata (deterministic and non-deterministic) from declarative JSON grammar specifications, simulate shift–reduce or shared-prefix branching GLR parsing, and emit self-contained, GitHub-README-compatible animated SVGs.

## Quick Regeneration

Run these commands from the repository root.

### Deterministic LR(1) Shift–Reduce Animation

```bash
python3 scripts/lr_animation/generate.py \
  --config scripts/lr_animation/examples/expr_precedence.json \
  --output images/lr_shift_reduce.svg \
  --print-trace
```

### Breadth-first GLR illustration

This standalone simulation illustrates shared-prefix branching. RustyLR uses the depth-first algorithm shown below.

```bash
python3 scripts/lr_animation/generate_glr.py \
  --config scripts/lr_animation/examples/glr_arithmetic_pruning.json \
  --output images/glr_branching.svg \
  --print-trace
```

### Non-Deterministic GLR Depth-First Backtracking Animation (DFS)

```bash
python3 scripts/lr_animation/generate_glr_dfs.py \
  --config scripts/lr_animation/examples/glr_arithmetic_pruning.json \
  --output images/glr_dfs.svg \
  --print-trace
```

### DFS merge

```bash
python3 scripts/lr_animation/generate_glr_merge.py --print-trace
```

This illustration uses a fixed layout for `f(x);`. It runs both reductions at CP1 through the DFS simulator and checks that the two paths reach `Name` with the same stack prefix and input position. The animation shows the [merge action](../../SYNTAX.md#merge) combining the values before the parser shifts `)`. Use `--output` to change the destination or `--theme modern-dark` to preview the dark palette.

## Available Examples

- **Deterministic LR(1)** (`generate.py`):
  - `examples/expr_precedence.json` — Arithmetic expression grammar ($E \to E + T \mid T$, $T \to T * F \mid F$, $F \to d$) on `1 + 2 * 3`, highlighting lookahead-driven Shift vs. Reduce decisions.
  - `examples/left_assoc_sum.json` — Ambiguous grammar ($S \to S + S \mid d$) disambiguated via `%left +` precedence on `1 + 2`.
- **Generalized LR / GLR** (`generate_glr.py` for BFS, `generate_glr_dfs.py` for DFS backtracking):
  - `examples/glr_arithmetic_pruning.json` — Dual-wave local ambiguity ($S \to R ; R$, $R \to T + P \mid A + d$, $T \to d$, $P \to d * d$, $A \to d + d$) on `1 + 2 * 3 ; 4 + 5 + 6`, showing two dynamic fork/prune resolutions where the reduce branch survives first (pruning on `*`) and the shift branch survives second over the shared `[R ;]` prefix (pruning on `+`).
  - `examples/glr_ambiguous_expr.json` — Ambiguous expression grammar ($S \to \mathrm{id} = E$, $E \to E + E \mid E * E \mid d$) on `x = 1 + 2 * 3`, producing multiple accepted parses.
- **DFS merge** (`generate_glr_merge.py`) combines two readings of `x` in `f(x);` before building the call.

## Customizing the Grammar or Input

The merge walkthrough has a fixed layout. For the other animations, copy one of the JSON files in `examples/` and edit the following fields.

- `start`: Start non-terminal symbol.
- `productions`: Ordered list of `{ "lhs": "...", "rhs": ["..."] }` productions.
- `precedence` *(LR(1) `generate.py` only, optional)*: Ordered lowest-to-highest list of `{ "assoc": "left" | "right", "symbols": ["..."] }` entries for resolving Shift/Reduce conflicts.
- `tokens`: Input sequence of `{ "symbol": "...", "lexeme": "..." }` (or bare strings when symbol equals lexeme).
- `theme`: `"academic-light"` (default) or `"modern-dark"` (can also be overridden via `--theme`).
- `timing`: Step durations in seconds.

## Embedding an animation in Markdown

```markdown
![LR(1) Shift–Reduce Parsing](images/lr_shift_reduce.svg)
![GLR Parsing with Shared-Prefix Branching](images/glr_branching.svg)
![DFS Backtracking GLR Parsing](images/glr_dfs.svg)
![DFS merging two interpretations of a name](images/glr_merge.svg)
```

The generators use SVG SMIL animations with system fonts and no JavaScript, so the files can play inside GitHub Markdown `<img>` tags.
