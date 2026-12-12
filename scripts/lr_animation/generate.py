#!/usr/bin/env python3
"""
LR(1) Shift-Reduce Parsing Animated SVG Generator.

Constructs a canonical LR(1) automaton from a declarative JSON grammar specification,
simulates shift-reduce parsing on the configured token stream, computes a tidy
bottom-up parse forest layout for every configuration, and emits a self-contained,
GitHub-README-compatible animated SVG (pure SMIL, zero JavaScript, zero external fonts).

Usage:
    python3 scripts/lr_animation/generate.py \
        --config scripts/lr_animation/examples/expr_precedence.json \
        --output images/lr_shift_reduce.svg
"""

from __future__ import annotations

import argparse
import html
import json
import math
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any, Literal

EOF_SYMBOL = "$"
AUGMENTED_START = "__AUGMENTED_START__"

Symbol = str
ActionKind = Literal["initial", "shift", "reduce", "accept"]

EASE_STD = "0.4 0 0.2 1"
EASE_OUT = "0.22 1 0.36 1"
EASE_IN = "0.4 0 1 1"
EASE_LINEAR = "0 0 1 1"


# ---------------------------------------------------------------------------
# Formal Grammar & Canonical LR(1) Automaton
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class Production:
    """A context-free grammar production A -> alpha."""

    index: int
    lhs: Symbol
    rhs: tuple[Symbol, ...]

    def format_rule(self) -> str:
        rhs_str = " ".join(self.rhs) if self.rhs else "\u03b5"
        return f"{self.lhs} \u2192 {rhs_str}"


@dataclass(frozen=True)
class Token:
    """A terminal symbol instance paired with its surface lexeme."""

    symbol: Symbol
    lexeme: str


@dataclass
class DerivationNode:
    """A node in the bottom-up derivation tree / parse forest."""

    node_id: int
    symbol: Symbol
    label: str
    is_terminal: bool
    children: list["DerivationNode"] = field(default_factory=list)
    production_index: int | None = None


@dataclass
class ParseStep:
    """A single transition in the LR(1) shift-reduce derivation."""

    step_index: int
    kind: ActionKind
    consumed_before: int
    consumed_after: int
    action_lookahead_index: int
    lookahead_symbol: Symbol
    lookahead_lexeme: str
    stack_before: list[DerivationNode]
    stack_after: list[DerivationNode]
    production: Production | None = None
    shifted_node_id: int | None = None
    reduced_node_id: int | None = None
    handle_node_ids: list[int] = field(default_factory=list)


class GrammarError(ValueError):
    """Raised when the input grammar or token stream cannot be parsed deterministically."""


class LR1Automaton:
    """Canonical LR(1) parser generator with optional precedence/associativity disambiguation."""

    def __init__(
        self,
        start_symbol: Symbol,
        productions: list[Production],
        precedence: list[dict[str, Any]] | None = None,
    ) -> None:
        self.start_symbol = start_symbol
        self.augmented_prod = Production(0, AUGMENTED_START, (start_symbol,))
        self.productions: list[Production] = [self.augmented_prod] + productions
        self.nonterminals: set[Symbol] = {p.lhs for p in self.productions}
        self.terminals: set[Symbol] = set()
        for prod in self.productions:
            for sym in prod.rhs:
                if sym not in self.nonterminals:
                    self.terminals.add(sym)
        self.terminals.add(EOF_SYMBOL)

        self.prec_rank: dict[Symbol, int] = {}
        self.prec_assoc: dict[Symbol, str] = {}
        for level, entry in enumerate(precedence or [], start=1):
            assoc = entry["assoc"]
            for sym in entry["symbols"]:
                self.prec_rank[sym] = level
                self.prec_assoc[sym] = assoc

        self.first_sets = self._compute_first_sets()
        self.states: list[frozenset[tuple[int, int, Symbol]]] = []
        self.action_table: dict[tuple[int, Symbol], tuple[str, int]] = {}
        self.goto_table: dict[tuple[int, Symbol], int] = {}
        self._build_tables()

    def _compute_first_sets(self) -> dict[Symbol, set[Symbol]]:
        first: dict[Symbol, set[Symbol]] = {t: {t} for t in self.terminals}
        for nt in self.nonterminals:
            first[nt] = set()

        changed = True
        while changed:
            changed = False
            for prod in self.productions:
                if not prod.rhs:
                    if "" not in first[prod.lhs]:
                        first[prod.lhs].add("")
                        changed = True
                    continue
                nullable_prefix = True
                for sym in prod.rhs:
                    before = len(first[prod.lhs])
                    first[prod.lhs].update(first[sym] - {""})
                    if len(first[prod.lhs]) != before:
                        changed = True
                    if "" not in first[sym]:
                        nullable_prefix = False
                        break
                if nullable_prefix and "" not in first[prod.lhs]:
                    first[prod.lhs].add("")
                    changed = True
        return first

    def _first_of_sequence(self, seq: tuple[Symbol, ...]) -> set[Symbol]:
        result: set[Symbol] = set()
        for sym in seq:
            result.update(self.first_sets[sym] - {""})
            if "" not in self.first_sets[sym]:
                return result
        result.add("")
        return result

    def _closure(
        self, items: set[tuple[int, int, Symbol]]
    ) -> frozenset[tuple[int, int, Symbol]]:
        closure = set(items)
        worklist = list(items)
        prods_by_lhs: dict[Symbol, list[Production]] = {}
        for prod in self.productions:
            prods_by_lhs.setdefault(prod.lhs, []).append(prod)

        while worklist:
            prod_idx, dot, lookahead = worklist.pop()
            prod = self.productions[prod_idx]
            if dot >= len(prod.rhs):
                continue
            next_sym = prod.rhs[dot]
            if next_sym not in self.nonterminals:
                continue
            beta_a = prod.rhs[dot + 1 :] + (lookahead,)
            lookaheads = self._first_of_sequence(beta_a) - {""}
            for target_prod in prods_by_lhs.get(next_sym, []):
                for la in lookaheads:
                    new_item = (target_prod.index, 0, la)
                    if new_item not in closure:
                        closure.add(new_item)
                        worklist.append(new_item)
        return frozenset(closure)

    def _goto(
        self, state: frozenset[tuple[int, int, Symbol]], symbol: Symbol
    ) -> frozenset[tuple[int, int, Symbol]]:
        moved: set[tuple[int, int, Symbol]] = set()
        for prod_idx, dot, lookahead in state:
            prod = self.productions[prod_idx]
            if dot < len(prod.rhs) and prod.rhs[dot] == symbol:
                moved.add((prod_idx, dot + 1, lookahead))
        return self._closure(moved) if moved else frozenset()

    def _production_precedence(self, prod: Production) -> tuple[int, str] | None:
        for sym in reversed(prod.rhs):
            if sym in self.prec_rank:
                return (self.prec_rank[sym], self.prec_assoc[sym])
        return None

    def _resolve_conflict(
        self,
        existing: tuple[str, int],
        incoming: tuple[str, int],
        terminal: Symbol,
    ) -> tuple[str, int]:
        if existing == incoming:
            return existing
        actions = {existing[0]: existing, incoming[0]: incoming}
        if "shift" in actions and "reduce" in actions:
            shift_act = actions["shift"]
            reduce_act = actions["reduce"]
            prod = self.productions[reduce_act[1]]
            prod_prec = self._production_precedence(prod)
            tok_rank = self.prec_rank.get(terminal)
            if prod_prec is not None and tok_rank is not None:
                prod_rank, prod_assoc = prod_prec
                if prod_rank > tok_rank:
                    return reduce_act
                if prod_rank < tok_rank:
                    return shift_act
                if prod_assoc == "left":
                    return reduce_act
                if prod_assoc == "right":
                    return shift_act
                raise GrammarError(
                    f"Non-associative conflict on terminal '{terminal}' with {prod.format_rule()}"
                )
        raise GrammarError(
            f"Unresolved LR(1) conflict on terminal '{terminal}': {existing} vs {incoming}"
        )

    def _build_tables(self) -> None:
        start_state = self._closure({(0, 0, EOF_SYMBOL)})
        self.states = [start_state]
        state_index = {start_state: 0}
        queue = [0]

        while queue:
            idx = queue.pop(0)
            state = self.states[idx]
            symbols_after_dot: set[Symbol] = set()
            for prod_idx, dot, _ in state:
                prod = self.productions[prod_idx]
                if dot < len(prod.rhs):
                    symbols_after_dot.add(prod.rhs[dot])

            for sym in sorted(symbols_after_dot):
                target = self._goto(state, sym)
                if not target:
                    continue
                if target not in state_index:
                    state_index[target] = len(self.states)
                    self.states.append(target)
                    queue.append(state_index[target])
                target_idx = state_index[target]
                if sym in self.nonterminals:
                    self.goto_table[(idx, sym)] = target_idx
                else:
                    key = (idx, sym)
                    act = ("shift", target_idx)
                    if key in self.action_table:
                        act = self._resolve_conflict(self.action_table[key], act, sym)
                    self.action_table[key] = act

            for prod_idx, dot, lookahead in state:
                prod = self.productions[prod_idx]
                if dot == len(prod.rhs):
                    if prod_idx == 0 and lookahead == EOF_SYMBOL:
                        self.action_table[(idx, EOF_SYMBOL)] = ("accept", 0)
                    else:
                        key = (idx, lookahead)
                        act = ("reduce", prod_idx)
                        if key in self.action_table:
                            act = self._resolve_conflict(
                                self.action_table[key], act, lookahead
                            )
                        self.action_table[key] = act

    def simulate(self, tokens: list[Token]) -> list[ParseStep]:
        """Execute deterministic LR(1) shift-reduce parsing and record every step."""
        stream = tokens + [Token(EOF_SYMBOL, EOF_SYMBOL)]
        state_stack: list[int] = [0]
        node_stack: list[DerivationNode] = []
        next_node_id = 1
        pos = 0

        steps: list[ParseStep] = [
            ParseStep(
                step_index=0,
                kind="initial",
                consumed_before=0,
                consumed_after=0,
                action_lookahead_index=0,
                lookahead_symbol=stream[0].symbol,
                lookahead_lexeme=stream[0].lexeme,
                stack_before=[],
                stack_after=[],
            )
        ]

        step_num = 0
        while True:
            state = state_stack[-1]
            la = stream[pos]
            action = self.action_table.get((state, la.symbol))
            if action is None:
                expected = sorted(
                    sym for (st, sym) in self.action_table if st == state
                )
                raise GrammarError(
                    f"Syntax error at token #{pos} ('{la.lexeme}' / {la.symbol}); "
                    f"expected one of {expected}"
                )

            step_num += 1
            stack_before = list(node_stack)
            kind, arg = action

            if kind == "shift":
                new_node = DerivationNode(
                    node_id=next_node_id,
                    symbol=la.symbol,
                    label=la.lexeme,
                    is_terminal=True,
                )
                next_node_id += 1
                state_stack.append(arg)
                node_stack.append(new_node)
                consumed_before = pos
                pos += 1
                steps.append(
                    ParseStep(
                        step_index=step_num,
                        kind="shift",
                        consumed_before=consumed_before,
                        consumed_after=pos,
                        action_lookahead_index=consumed_before,
                        lookahead_symbol=stream[pos].symbol,
                        lookahead_lexeme=stream[pos].lexeme,
                        stack_before=stack_before,
                        stack_after=list(node_stack),
                        shifted_node_id=new_node.node_id,
                    )
                )
            elif kind == "reduce":
                prod = self.productions[arg]
                arity = len(prod.rhs)
                if arity > 0:
                    handle = node_stack[-arity:]
                    del node_stack[-arity:]
                    del state_stack[-arity:]
                else:
                    handle = []

                parent = DerivationNode(
                    node_id=next_node_id,
                    symbol=prod.lhs,
                    label=prod.lhs,
                    is_terminal=False,
                    children=list(handle),
                    production_index=prod.index,
                )
                next_node_id += 1
                goto_state = self.goto_table[(state_stack[-1], prod.lhs)]
                state_stack.append(goto_state)
                node_stack.append(parent)
                steps.append(
                    ParseStep(
                        step_index=step_num,
                        kind="reduce",
                        consumed_before=pos,
                        consumed_after=pos,
                        action_lookahead_index=pos,
                        lookahead_symbol=la.symbol,
                        lookahead_lexeme=la.lexeme,
                        stack_before=stack_before,
                        stack_after=list(node_stack),
                        production=prod,
                        reduced_node_id=parent.node_id,
                        handle_node_ids=[n.node_id for n in handle],
                    )
                )
            elif kind == "accept":
                steps.append(
                    ParseStep(
                        step_index=step_num,
                        kind="accept",
                        consumed_before=pos,
                        consumed_after=pos,
                        action_lookahead_index=pos,
                        lookahead_symbol=EOF_SYMBOL,
                        lookahead_lexeme=EOF_SYMBOL,
                        stack_before=stack_before,
                        stack_after=list(node_stack),
                    )
                )
                break

        return steps


# ---------------------------------------------------------------------------
# Tidy Parse Forest Layout Engine
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class LayoutMetrics:
    node_radius: float
    level_dy: float
    leaf_dx: float
    sibling_gap: float
    forest_gap: float
    min_stack_dx: float
    stack_y: float
    stage_x: float
    stage_y: float
    stage_w: float
    stage_h: float

    @property
    def stage_cx(self) -> float:
        return self.stage_x + self.stage_w / 2.0


def tree_depth(node: DerivationNode) -> int:
    if not node.children:
        return 1
    return 1 + max(tree_depth(c) for c in node.children)


def _layout_tree_local(
    node: DerivationNode,
    depth: int,
    metrics: LayoutMetrics,
    coords: dict[int, tuple[float, float]],
) -> float:
    """Layout a single tree in local X coordinates starting at 0; returns subtree width."""
    y = metrics.stack_y + depth * metrics.level_dy
    if not node.children:
        coords[node.node_id] = (metrics.leaf_dx / 2.0, y)
        return metrics.leaf_dx

    cursor_x = 0.0
    child_centers: list[float] = []
    for idx, child in enumerate(node.children):
        if idx > 0:
            cursor_x += metrics.sibling_gap
        child_coords: dict[int, tuple[float, float]] = {}
        w = _layout_tree_local(child, depth + 1, metrics, child_coords)
        for nid, (cx, cy) in child_coords.items():
            coords[nid] = (cx + cursor_x, cy)
        child_centers.append(coords[child.node_id][0])
        cursor_x += w

    root_x = (child_centers[0] + child_centers[-1]) / 2.0
    coords[node.node_id] = (root_x, y)
    return max(cursor_x, metrics.leaf_dx)


def layout_forest(
    roots: list[DerivationNode], metrics: LayoutMetrics
) -> dict[int, tuple[float, float]]:
    """Compute centered (x, y) coordinates for every node in a parsing stack forest."""
    if not roots:
        return {}

    per_tree_coords: list[dict[int, tuple[float, float]]] = []
    per_tree_widths: list[float] = []
    for root in roots:
        c: dict[int, tuple[float, float]] = {}
        w = _layout_tree_local(root, 0, metrics, c)
        per_tree_coords.append(c)
        per_tree_widths.append(w)

    offsets: list[float] = []
    cursor = 0.0
    prev_root_x: float | None = None
    for idx, (root, coords, width) in enumerate(
        zip(roots, per_tree_coords, per_tree_widths)
    ):
        local_root_x = coords[root.node_id][0]
        if idx == 0:
            offset = 0.0
        else:
            offset_by_box = cursor + metrics.forest_gap
            offset_by_spine = (
                (prev_root_x + metrics.min_stack_dx) - local_root_x
                if prev_root_x is not None
                else 0.0
            )
            offset = max(offset_by_box, offset_by_spine)
        offsets.append(offset)
        prev_root_x = offset + local_root_x
        cursor = offset + width

    all_coords: dict[int, tuple[float, float]] = {}
    for coords, offset in zip(per_tree_coords, offsets):
        for nid, (x, y) in coords.items():
            all_coords[nid] = (x + offset, y)

    min_x = min(x for x, _ in all_coords.values())
    max_x = max(x for x, _ in all_coords.values())
    center_shift = metrics.stage_cx - (min_x + max_x) / 2.0

    return {nid: (x + center_shift, y) for nid, (x, y) in all_coords.items()}


def compute_metrics(steps: list[ParseStep]) -> LayoutMetrics:
    """Choose balanced node sizes and spacing so the entire parse trace fits cleanly."""
    stage_x, stage_y, stage_w, stage_h = 24.0, 142.0, 664.0, 376.0
    stack_y = 194.0

    max_depth = 1
    for step in steps:
        for root in step.stack_after:
            max_depth = max(max_depth, tree_depth(root))

    avail_h = (stage_y + stage_h - 60.0) - stack_y
    if max_depth <= 1:
        level_dy = 66.0
    else:
        level_dy = min(66.0, avail_h / (max_depth - 1))

    node_radius = min(20.0, max(14.0, level_dy * 0.31))
    leaf_dx = max(46.0, node_radius * 3.0)
    sibling_gap = 12.0
    forest_gap = 20.0
    min_stack_dx = max(62.0, node_radius * 3.9)

    probe = LayoutMetrics(
        node_radius=node_radius,
        level_dy=level_dy,
        leaf_dx=leaf_dx,
        sibling_gap=sibling_gap,
        forest_gap=forest_gap,
        min_stack_dx=min_stack_dx,
        stack_y=stack_y,
        stage_x=stage_x,
        stage_y=stage_y,
        stage_w=stage_w,
        stage_h=stage_h,
    )

    max_span = 0.0
    for step in steps:
        coords = layout_forest(step.stack_after, probe)
        if coords:
            xs = [x for x, _ in coords.values()]
            max_span = max(max_span, (max(xs) - min(xs)) + 2.0 * node_radius)

    usable_w = stage_w - 64.0
    if max_span > usable_w and max_span > 0:
        scale = usable_w / max_span
        node_radius = max(13.0, node_radius * max(0.75, scale))
        leaf_dx *= scale
        sibling_gap *= scale
        forest_gap *= scale
        min_stack_dx *= scale

    return LayoutMetrics(
        node_radius=round(node_radius, 2),
        level_dy=round(level_dy, 2),
        leaf_dx=round(leaf_dx, 2),
        sibling_gap=round(sibling_gap, 2),
        forest_gap=round(forest_gap, 2),
        min_stack_dx=round(min_stack_dx, 2),
        stack_y=stack_y,
        stage_x=stage_x,
        stage_y=stage_y,
        stage_w=stage_w,
        stage_h=stage_h,
    )


# ---------------------------------------------------------------------------
# Visual Themes
# ---------------------------------------------------------------------------


THEMES: dict[str, dict[str, str]] = {
    "academic-light": {
        "canvas_bg": "#FAFBFD",
        "canvas_border": "#CBD5E1",
        "header_bg": "#FFFFFF",
        "header_border": "#E2E8F0",
        "panel_bg": "#FFFFFF",
        "panel_border": "#E2E8F0",
        "stage_bg": "#FFFFFF",
        "stage_border": "#E2E8F0",
        "stage_grid": "#F1F5F9",
        "text_primary": "#0F172A",
        "text_secondary": "#475569",
        "text_muted": "#94A3B8",
        "stack_rail": "#CBD5E1",
        "spine_edge": "#475569",
        "tree_edge": "#64748B",
        "tree_edge_new": "#C2410C",
        "term_fill": "#EFF6FF",
        "term_stroke": "#1D4ED8",
        "term_text": "#1E3A8A",
        "nonterm_fill": "#FFFBEB",
        "nonterm_stroke": "#B45309",
        "nonterm_text": "#78350F",
        "handle_fill": "#FFEDD5",
        "handle_stroke": "#EA580C",
        "handle_box_fill": "#FFF7ED",
        "handle_box_stroke": "#FB923C",
        "shift_bg": "#EFF6FF",
        "shift_border": "#93C5FD",
        "shift_fg": "#1D4ED8",
        "reduce_bg": "#FFF7ED",
        "reduce_border": "#FDBA74",
        "reduce_fg": "#C2410C",
        "accept_bg": "#F0FDF4",
        "accept_border": "#86EFAC",
        "accept_fg": "#15803D",
        "init_bg": "#F1F5F9",
        "init_border": "#CBD5E1",
        "init_fg": "#334155",
        "tok_bg": "#F8FAFC",
        "tok_border": "#CBD5E1",
        "tok_fg": "#0F172A",
        "tok_consumed_bg": "#F1F5F9",
        "tok_consumed_border": "#E2E8F0",
        "tok_consumed_fg": "#94A3B8",
        "tok_la_bg": "#EFF6FF",
        "tok_la_border": "#2563EB",
        "tok_la_fg": "#1D4ED8",
        "prod_active_bg": "#FFF7ED",
        "prod_active_border": "#FB923C",
        "progress_track": "#E2E8F0",
        "progress_fill": "#2563EB",
    },
    "modern-dark": {
        "canvas_bg": "#0F172A",
        "canvas_border": "#334155",
        "header_bg": "#1E293B",
        "header_border": "#334155",
        "panel_bg": "#1E293B",
        "panel_border": "#334155",
        "stage_bg": "#0B1120",
        "stage_border": "#334155",
        "stage_grid": "#1E293B",
        "text_primary": "#F8FAFC",
        "text_secondary": "#CBD5E1",
        "text_muted": "#64748B",
        "stack_rail": "#334155",
        "spine_edge": "#94A3B8",
        "tree_edge": "#64748B",
        "tree_edge_new": "#FB923C",
        "term_fill": "#172554",
        "term_stroke": "#60A5FA",
        "term_text": "#DBEAFE",
        "nonterm_fill": "#451A03",
        "nonterm_stroke": "#FBBF24",
        "nonterm_text": "#FEF3C7",
        "handle_fill": "#7C2D12",
        "handle_stroke": "#FB923C",
        "handle_box_fill": "#431407",
        "handle_box_stroke": "#F97316",
        "shift_bg": "#172554",
        "shift_border": "#3B82F6",
        "shift_fg": "#93C5FD",
        "reduce_bg": "#431407",
        "reduce_border": "#F97316",
        "reduce_fg": "#FDBA74",
        "accept_bg": "#052E16",
        "accept_border": "#22C55E",
        "accept_fg": "#86EFAC",
        "init_bg": "#1E293B",
        "init_border": "#475569",
        "init_fg": "#CBD5E1",
        "tok_bg": "#0F172A",
        "tok_border": "#475569",
        "tok_fg": "#F1F5F9",
        "tok_consumed_bg": "#0F172A",
        "tok_consumed_border": "#1E293B",
        "tok_consumed_fg": "#475569",
        "tok_la_bg": "#172554",
        "tok_la_border": "#60A5FA",
        "tok_la_fg": "#93C5FD",
        "prod_active_bg": "#431407",
        "prod_active_border": "#F97316",
        "progress_track": "#1E293B",
        "progress_fill": "#60A5FA",
    },
}


# ---------------------------------------------------------------------------
# Timeline Keyframe Track Builder
# ---------------------------------------------------------------------------


def fmt_num(value: float) -> str:
    if abs(value) < 1e-6:
        return "0"
    s = f"{value:.2f}".rstrip("0").rstrip(".")
    return s if s else "0"


def fmt_time(u: float) -> str:
    u = max(0.0, min(1.0, u))
    if u == 0.0:
        return "0"
    if u == 1.0:
        return "1"
    s = f"{u:.5f}".rstrip("0").rstrip(".")
    return s if s else "0"


def build_spline_animate(
    attr: str,
    times: list[float],
    values: list[str],
    splines: list[str],
    total_dur: float,
) -> str | None:
    """Emit a compressed SMIL <animate> tag with strictly increasing keyTimes."""
    if not values or all(v == values[0] for v in values):
        return None

    # Compress interior constant runs while preserving transition endpoints.
    c_times = [times[0]]
    c_values = [values[0]]
    c_splines: list[str] = []

    n = len(values)
    for i in range(1, n - 1):
        if values[i - 1] == values[i] == values[i + 1]:
            continue
        c_times.append(times[i])
        c_values.append(values[i])
        c_splines.append(EASE_LINEAR if c_values[-2] == c_values[-1] else splines[i - 1])

    c_times.append(times[-1])
    c_values.append(values[-1])
    c_splines.append(
        EASE_LINEAR if c_values[-2] == c_values[-1] else splines[-1]
    )

    kt_str = ";".join(fmt_time(t / total_dur) for t in c_times)
    val_str = ";".join(c_values)
    sp_str = ";".join(c_splines)
    return (
        f'<animate attributeName="{attr}" dur="{fmt_num(total_dur)}s" '
        f'repeatCount="indefinite" calcMode="spline" '
        f'keyTimes="{kt_str}" keySplines="{sp_str}" values="{val_str}" />'
    )


def build_discrete_visibility(
    start_t: float, end_t: float, total_dur: float
) -> str:
    """Emit a discrete opacity animation active on [start_t, end_t)."""
    if start_t <= 0.0 and end_t >= total_dur:
        return ""
    kt: list[str] = []
    vals: list[str] = []
    if start_t > 0.0:
        kt.append("0")
        vals.append("0")
        kt.append(fmt_time(start_t / total_dur))
        vals.append("1")
    else:
        kt.append("0")
        vals.append("1")
    if end_t < total_dur:
        kt.append(fmt_time(end_t / total_dur))
        vals.append("0")
    return (
        f'<animate attributeName="opacity" dur="{fmt_num(total_dur)}s" '
        f'repeatCount="indefinite" calcMode="discrete" '
        f'keyTimes="{";".join(kt)}" values="{";".join(vals)}" />'
    )


# ---------------------------------------------------------------------------
# Animated SVG Generator
# ---------------------------------------------------------------------------


def _collect_all_nodes(steps: list[ParseStep]) -> dict[int, DerivationNode]:
    nodes: dict[int, DerivationNode] = {}

    def walk(node: DerivationNode) -> None:
        nodes[node.node_id] = node
        for child in node.children:
            walk(child)

    for step in steps:
        for root in step.stack_after:
            walk(root)
    return nodes


def _collect_all_tree_edges(steps: list[ParseStep]) -> list[tuple[int, int]]:
    edges: list[tuple[int, int]] = []
    seen: set[tuple[int, int]] = set()

    def walk(node: DerivationNode) -> None:
        for child in node.children:
            pair = (node.node_id, child.node_id)
            if pair not in seen:
                seen.add(pair)
                edges.append(pair)
            walk(child)

    for step in steps:
        for root in step.stack_after:
            walk(root)
    return edges


def _collect_all_spine_edges(steps: list[ParseStep]) -> list[tuple[int, int]]:
    edges: list[tuple[int, int]] = []
    seen: set[tuple[int, int]] = set()
    for step in steps:
        roots = step.stack_after
        for a, b in zip(roots, roots[1:]):
            pair = (a.node_id, b.node_id)
            if pair not in seen:
                seen.add(pair)
                edges.append(pair)
    return edges


def _spine_pairs(roots: list[DerivationNode]) -> set[tuple[int, int]]:
    return {(a.node_id, b.node_id) for a, b in zip(roots, roots[1:])}


def _tree_edge_pairs(roots: list[DerivationNode]) -> set[tuple[int, int]]:
    out: set[tuple[int, int]] = set()

    def walk(node: DerivationNode) -> None:
        for c in node.children:
            out.add((node.node_id, c.node_id))
            walk(c)

    for r in roots:
        walk(r)
    return out


def compute_token_cell_centers(
    num_tokens_with_eof: int, strip_x: float = 24.0, strip_w: float = 664.0
) -> tuple[list[float], float]:
    """Compute horizontal centers and cell width for the Input Buffer strip."""
    label_area = 132.0
    avail = strip_w - label_area - 20.0
    gap = 10.0
    cell_w = min(58.0, (avail - gap * max(0, num_tokens_with_eof - 1)) / max(1, num_tokens_with_eof))
    total_w = cell_w * num_tokens_with_eof + gap * max(0, num_tokens_with_eof - 1)
    start_x = strip_x + label_area + (avail - total_w) / 2.0
    centers = [start_x + i * (cell_w + gap) + cell_w / 2.0 for i in range(num_tokens_with_eof)]
    return centers, cell_w


def generate_svg(config: dict[str, Any]) -> tuple[str, list[ParseStep], float]:
    """Compile grammar, run LR(1) simulation, and render a standalone animated SVG."""
    title = config.get("title", "LR(1) Shift\u2013Reduce Parsing")
    subtitle = config.get("subtitle", "Bottom-Up Derivation Tree Construction")
    terminal_note = config.get("terminal_note", "")
    start_symbol = config["start"]
    theme_name = config.get("theme", "academic-light")
    colors = THEMES[theme_name]

    productions = [
        Production(i + 1, p["lhs"], tuple(p["rhs"]))
        for i, p in enumerate(config["productions"])
    ]
    tokens: list[Token] = []
    for entry in config["tokens"]:
        if isinstance(entry, str):
            tokens.append(Token(entry, entry))
        else:
            tokens.append(Token(entry["symbol"], entry.get("lexeme", entry["symbol"])))

    automaton = LR1Automaton(
        start_symbol=start_symbol,
        productions=productions,
        precedence=config.get("precedence", []),
    )
    steps = automaton.simulate(tokens)
    metrics = compute_metrics(steps)

    timing = config.get("timing", {})
    t_initial = float(timing.get("initial_pause", 1.1))
    t_shift = float(timing.get("shift_duration", 1.35))
    t_reduce_unary = float(timing.get("reduce_unary_duration", 1.45))
    t_reduce_nary = float(timing.get("reduce_nary_duration", 2.15))
    t_accept = float(timing.get("accept_pause", 3.4))

    stream = tokens + [Token(EOF_SYMBOL, EOF_SYMBOL)]
    tok_centers, tok_cell_w = compute_token_cell_centers(len(stream))

    all_nodes = _collect_all_nodes(steps)
    all_tree_edges = _collect_all_tree_edges(steps)
    all_spine_edges = _collect_all_spine_edges(steps)

    # Precompute forest layout for every step.
    step_layouts = [layout_forest(step.stack_after, metrics) for step in steps]

    # Build unified timeline milestones.
    kf_times: list[float] = []
    kf_splines: list[str] = []  # length = len(kf_times) - 1

    # Per-element frame samples aligned with kf_times.
    node_x: dict[int, list[float]] = {nid: [] for nid in all_nodes}
    node_y: dict[int, list[float]] = {nid: [] for nid in all_nodes}
    node_op: dict[int, list[float]] = {nid: [] for nid in all_nodes}
    node_r: dict[int, list[float]] = {nid: [] for nid in all_nodes}
    node_halo_op: dict[int, list[float]] = {nid: [] for nid in all_nodes}
    node_halo_color: dict[int, list[str]] = {nid: [] for nid in all_nodes}

    tree_edge_xy: dict[tuple[int, int], list[tuple[float, float, float, float]]] = {
        e: [] for e in all_tree_edges
    }
    tree_edge_op: dict[tuple[int, int], list[float]] = {e: [] for e in all_tree_edges}
    tree_edge_hl: dict[tuple[int, int], list[str]] = {e: [] for e in all_tree_edges}

    spine_edge_xy: dict[tuple[int, int], list[tuple[float, float, float, float]]] = {
        e: [] for e in all_spine_edges
    }
    spine_edge_op: dict[tuple[int, int], list[float]] = {e: [] for e in all_spine_edges}

    handle_box_x: list[float] = []
    handle_box_w: list[float] = []
    handle_box_op: list[float] = []

    # Track last known coordinates so hidden nodes keep sensible anchor coordinates.
    last_pos: dict[int, tuple[float, float]] = {
        nid: (metrics.stage_cx, metrics.stack_y) for nid in all_nodes
    }

    def push_frame(
        t: float,
        easing: str | None,
        positions: dict[int, tuple[float, float]],
        visible_nodes: set[int],
        radius_overrides: dict[int, float] | None,
        halo_map: dict[int, tuple[float, str]] | None,
        visible_tree_edges: set[tuple[int, int]],
        active_tree_edges: set[tuple[int, int]],
        visible_spine_edges: set[tuple[int, int]],
        handle_box: tuple[float, float, float] | None,
    ) -> None:
        if kf_times:
            assert t > kf_times[-1], f"Non-monotonic keyframe time {t} <= {kf_times[-1]}"
            kf_splines.append(easing or EASE_LINEAR)
        kf_times.append(t)

        radius_overrides = radius_overrides or {}
        halo_map = halo_map or {}

        frame_pos: dict[int, tuple[float, float]] = {}
        for nid in all_nodes:
            if nid in positions:
                frame_pos[nid] = positions[nid]
                last_pos[nid] = positions[nid]
            else:
                frame_pos[nid] = last_pos[nid]

            x, y = frame_pos[nid]
            node_x[nid].append(x)
            node_y[nid].append(y)
            node_op[nid].append(1.0 if nid in visible_nodes else 0.0)
            node_r[nid].append(radius_overrides.get(nid, metrics.node_radius))
            if nid in halo_map:
                h_op, h_col = halo_map[nid]
                node_halo_op[nid].append(h_op)
                node_halo_color[nid].append(h_col)
            else:
                node_halo_op[nid].append(0.0)
                node_halo_color[nid].append(colors["handle_stroke"])

        for pair in all_tree_edges:
            u, v = pair
            ux, uy = frame_pos[u]
            vx, vy = frame_pos[v]
            tree_edge_xy[pair].append((ux, uy, vx, vy))
            tree_edge_op[pair].append(1.0 if pair in visible_tree_edges else 0.0)
            tree_edge_hl[pair].append(
                colors["tree_edge_new"] if pair in active_tree_edges else colors["tree_edge"]
            )

        for pair in all_spine_edges:
            u, v = pair
            ux, uy = frame_pos[u]
            vx, vy = frame_pos[v]
            spine_edge_xy[pair].append((ux, uy, vx, vy))
            spine_edge_op[pair].append(1.0 if pair in visible_spine_edges else 0.0)

        if handle_box is not None:
            bx, bw, bop = handle_box
            handle_box_x.append(bx)
            handle_box_w.append(bw)
            handle_box_op.append(bop)
        else:
            prev_bx = handle_box_x[-1] if handle_box_x else metrics.stage_cx - 40.0
            prev_bw = handle_box_w[-1] if handle_box_w else 80.0
            handle_box_x.append(prev_bx)
            handle_box_w.append(prev_bw)
            handle_box_op.append(0.0)

    # Track per-step time windows for discrete HUD overlays.
    step_windows: list[tuple[float, float]] = []
    cur_t = 0.0

    # Step 0: Initial configuration
    step_windows.append((0.0, t_initial))
    push_frame(
        t=0.0,
        easing=None,
        positions={},
        visible_nodes=set(),
        radius_overrides=None,
        halo_map=None,
        visible_tree_edges=set(),
        active_tree_edges=set(),
        visible_spine_edges=set(),
        handle_box=None,
    )
    cur_t = t_initial
    push_frame(
        t=cur_t,
        easing=EASE_LINEAR,
        positions={},
        visible_nodes=set(),
        radius_overrides=None,
        halo_map=None,
        visible_tree_edges=set(),
        active_tree_edges=set(),
        visible_spine_edges=set(),
        handle_box=None,
    )

    for idx in range(1, len(steps)):
        step = steps[idx]
        prev_layout = step_layouts[idx - 1]
        next_layout = step_layouts[idx]
        prev_nodes = set(prev_layout.keys())
        next_nodes = set(next_layout.keys())
        prev_tree_edges = _tree_edge_pairs(step.stack_before)
        next_tree_edges = _tree_edge_pairs(step.stack_after)
        prev_spine = _spine_pairs(step.stack_before)
        next_spine = _spine_pairs(step.stack_after)

        t0 = cur_t

        if step.kind == "shift":
            dur = t_shift
            assert step.shifted_node_id is not None
            new_nid = step.shifted_node_id
            spawn_x = tok_centers[step.action_lookahead_index]
            spawn_y = 128.0

            # Frame A: Spawn circular terminal node right below the lookahead token.
            t_spawn = t0 + 0.04 * dur
            pos_a = dict(prev_layout)
            pos_a[new_nid] = (spawn_x, spawn_y)
            push_frame(
                t=t_spawn,
                easing=EASE_LINEAR,
                positions=pos_a,
                visible_nodes=prev_nodes,
                radius_overrides={new_nid: metrics.node_radius * 0.72},
                halo_map={new_nid: (0.0, colors["shift_fg"])},
                visible_tree_edges=prev_tree_edges,
                active_tree_edges=set(),
                visible_spine_edges=prev_spine,
                handle_box=None,
            )

            t_appear = t0 + 0.14 * dur
            push_frame(
                t=t_appear,
                easing=EASE_OUT,
                positions=pos_a,
                visible_nodes=next_nodes,
                radius_overrides={new_nid: metrics.node_radius},
                halo_map={new_nid: (0.85, colors["shift_fg"])},
                visible_tree_edges=prev_tree_edges,
                active_tree_edges=set(),
                visible_spine_edges=prev_spine,
                handle_box=None,
            )

            # Frame B: Glide onto the right end of the parsing stack + connect spine edge.
            t_land = t0 + 0.62 * dur
            push_frame(
                t=t_land,
                easing=EASE_STD,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map={new_nid: (0.55, colors["shift_fg"])},
                visible_tree_edges=next_tree_edges,
                active_tree_edges=set(),
                visible_spine_edges=next_spine,
                handle_box=None,
            )

            # Frame C: Settle highlight and hold.
            t_settle = t0 + 0.78 * dur
            push_frame(
                t=t_settle,
                easing=EASE_OUT,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=None,
                visible_tree_edges=next_tree_edges,
                active_tree_edges=set(),
                visible_spine_edges=next_spine,
                handle_box=None,
            )

            t_end = t0 + dur
            push_frame(
                t=t_end,
                easing=EASE_LINEAR,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=None,
                visible_tree_edges=next_tree_edges,
                active_tree_edges=set(),
                visible_spine_edges=next_spine,
                handle_box=None,
            )
            step_windows.append((t0, t_end))
            cur_t = t_end

        elif step.kind == "reduce":
            arity = len(step.handle_node_ids)
            dur = t_reduce_nary if arity >= 2 else t_reduce_unary
            assert step.reduced_node_id is not None
            parent_id = step.reduced_node_id
            handle_ids = step.handle_node_ids

            # Compute bounding box of the handle on the stack before reduction.
            if handle_ids:
                h_xs = [prev_layout[hid][0] for hid in handle_ids]
                box_x = min(h_xs) - metrics.node_radius - 12.0
                box_w = (max(h_xs) - min(h_xs)) + 2.0 * (metrics.node_radius + 12.0)
                parent_spawn_x = (min(h_xs) + max(h_xs)) / 2.0
            else:
                parent_spawn_x = next_layout[parent_id][0]
                box_x = parent_spawn_x - metrics.node_radius - 12.0
                box_w = 2.0 * (metrics.node_radius + 12.0)

            # Spine edges that survive detachment (everything strictly left of handle).
            handle_set = set(handle_ids)
            detached_spine = {
                (u, v)
                for (u, v) in prev_spine
                if u not in handle_set and v not in handle_set
            }
            new_tree_edges = {(parent_id, hid) for hid in handle_ids}

            # Frame A0: Anchor parent_id & handle box cleanly before fading them in.
            t_prep = t0 + 0.03 * dur
            pos_prep = dict(prev_layout)
            pos_prep[parent_id] = (parent_spawn_x, metrics.stack_y)
            push_frame(
                t=t_prep,
                easing=EASE_LINEAR,
                positions=pos_prep,
                visible_nodes=prev_nodes,
                radius_overrides={parent_id: metrics.node_radius * 0.45},
                halo_map=None,
                visible_tree_edges=prev_tree_edges,
                active_tree_edges=set(),
                visible_spine_edges=prev_spine,
                handle_box=(box_x, box_w, 0.0),
            )

            # Frame A1: Identify handle on stack and detach handle spine edges.
            t_detach = t0 + 0.24 * dur
            handle_halos = {hid: (0.9, colors["handle_stroke"]) for hid in handle_ids}
            push_frame(
                t=t_detach,
                easing=EASE_OUT,
                positions=pos_prep,
                visible_nodes=prev_nodes,
                radius_overrides={parent_id: metrics.node_radius * 0.45},
                halo_map=handle_halos,
                visible_tree_edges=prev_tree_edges,
                active_tree_edges=set(),
                visible_spine_edges=detached_spine,
                handle_box=(box_x, box_w, 1.0),
            )

            # Frame B0: New parent A pops to full opacity quickly on STACK_Y so edges never bleed through.
            t_pop = t0 + 0.34 * dur
            pos_pop = {}
            frac = 0.22
            for nid in next_nodes:
                sx, sy = pos_prep.get(nid, next_layout[nid])
                ex, ey = next_layout[nid]
                pos_pop[nid] = (sx + (ex - sx) * frac, sy + (ey - sy) * frac)
            pop_halos = {
                parent_id: (0.95, colors["handle_stroke"]),
                **{hid: (0.7, colors["handle_stroke"]) for hid in handle_ids},
            }
            push_frame(
                t=t_pop,
                easing=EASE_OUT,
                positions=pos_pop,
                visible_nodes=next_nodes,
                radius_overrides={parent_id: metrics.node_radius * 0.92},
                halo_map=pop_halos,
                visible_tree_edges=next_tree_edges,
                active_tree_edges=new_tree_edges,
                visible_spine_edges=next_spine,
                handle_box=(box_x, box_w, 0.35),
            )

            # Frame B1: Drop handle (and subtrees) beneath new parent A, push A on stack!
            t_drop = t0 + 0.72 * dur
            drop_halos = {
                parent_id: (0.95, colors["handle_stroke"]),
                **{hid: (0.35, colors["handle_stroke"]) for hid in handle_ids},
            }
            push_frame(
                t=t_drop,
                easing=EASE_STD,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides={parent_id: metrics.node_radius},
                halo_map=drop_halos,
                visible_tree_edges=next_tree_edges,
                active_tree_edges=new_tree_edges,
                visible_spine_edges=next_spine,
                handle_box=(box_x, box_w, 0.0),
            )

            # Frame C: Settle highlight cleanly.
            t_settle = t0 + 0.86 * dur
            push_frame(
                t=t_settle,
                easing=EASE_OUT,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=None,
                visible_tree_edges=next_tree_edges,
                active_tree_edges=set(),
                visible_spine_edges=next_spine,
                handle_box=None,
            )

            # Frame D: Hold before next step.
            t_end = t0 + dur
            push_frame(
                t=t_end,
                easing=EASE_LINEAR,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=None,
                visible_tree_edges=next_tree_edges,
                active_tree_edges=set(),
                visible_spine_edges=next_spine,
                handle_box=None,
            )
            step_windows.append((t0, t_end))
            cur_t = t_end

        elif step.kind == "accept":
            dur = t_accept
            root_id = step.stack_after[0].node_id if step.stack_after else None
            acc_halo = {root_id: (1.0, colors["accept_fg"])} if root_id else None

            t_glow = t0 + 0.14 * dur
            push_frame(
                t=t_glow,
                easing=EASE_OUT,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=acc_halo,
                visible_tree_edges=next_tree_edges,
                active_tree_edges=set(),
                visible_spine_edges=next_spine,
                handle_box=None,
            )

            t_hold = t0 + 0.88 * dur
            push_frame(
                t=t_hold,
                easing=EASE_LINEAR,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=acc_halo,
                visible_tree_edges=next_tree_edges,
                active_tree_edges=set(),
                visible_spine_edges=next_spine,
                handle_box=None,
            )

            # Gentle fade-out at the very end for a seamless loop restart.
            t_end = t0 + dur
            push_frame(
                t=t_end,
                easing=EASE_IN,
                positions=next_layout,
                visible_nodes=set(),
                radius_overrides=None,
                halo_map=None,
                visible_tree_edges=set(),
                active_tree_edges=set(),
                visible_spine_edges=set(),
                handle_box=None,
            )
            step_windows.append((t0, t_end))
            cur_t = t_end

    total_dur = cur_t

    # -----------------------------------------------------------------------
    # Assemble SVG Document
    # -----------------------------------------------------------------------

    W, H = 980, 558
    svg_parts: list[str] = []
    svg_parts.append(
        f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {W} {H}" '
        f'width="{W}" height="{H}" role="img" '
        f'aria-label="{html.escape(title)} animation">'
    )

    # Embedded styles (system font stacks only — safe inside <img> tags on GitHub).
    svg_parts.append(
        f"""  <defs>
    <filter id="card-shadow" x="-2%" y="-2%" width="104%" height="108%">
      <feDropShadow dx="0" dy="1" stdDeviation="2" flood-color="#0F172A" flood-opacity="0.06"/>
    </filter>
    <filter id="node-shadow" x="-25%" y="-25%" width="150%" height="150%">
      <feDropShadow dx="0" dy="2" stdDeviation="2.2" flood-color="#0F172A" flood-opacity="0.10"/>
    </filter>
    <style>
      .font-ui {{ font-family: -apple-system, BlinkMacSystemFont, "Segoe UI", Helvetica, Arial, sans-serif; }}
      .font-serif {{ font-family: "STIX Two Text", "Cambria Math", "Times New Roman", Georgia, serif; }}
      .font-mono {{ font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace; }}
      .section-cap {{ font-size: 10px; font-weight: 700; letter-spacing: 0.08em; fill: {colors["text_muted"]}; }}
    </style>
  </defs>"""
    )

    # Outer canvas frame (explicit opaque card so it renders cleanly in Light & Dark GitHub themes).
    svg_parts.append(
        f'  <rect x="1" y="1" width="{W - 2}" height="{H - 2}" rx="12" '
        f'fill="{colors["canvas_bg"]}" stroke="{colors["canvas_border"]}" stroke-width="1.2"/>'
    )

    # Top Header Bar.
    svg_parts.append(
        f'  <path d="M 13 1 H {W - 13} A 12 12 0 0 1 {W - 1} 13 V 56 H 1 V 13 A 12 12 0 0 1 13 1 Z" '
        f'fill="{colors["header_bg"]}"/>'
    )
    svg_parts.append(
        f'  <line x1="1" y1="56" x2="{W - 1}" y2="56" stroke="{colors["header_border"]}" stroke-width="1"/>'
    )
    svg_parts.append(
        f'  <text x="24" y="27" class="font-ui" font-size="16" font-weight="700" '
        f'fill="{colors["text_primary"]}">{html.escape(title)}</text>'
    )
    svg_parts.append(
        f'  <text x="24" y="44" class="font-ui" font-size="11.5" '
        f'fill="{colors["text_secondary"]}">{html.escape(subtitle)}</text>'
    )

    # Input Buffer container (x: 24..688, y: 68..130).
    svg_parts.append(
        f'  <rect x="24" y="68" width="664" height="62" rx="8" '
        f'fill="{colors["panel_bg"]}" stroke="{colors["panel_border"]}" stroke-width="1" filter="url(#card-shadow)"/>'
    )
    svg_parts.append(
        '  <text x="38" y="96" class="font-ui section-cap">INPUT BUFFER</text>'
    )
    svg_parts.append(
        f'  <text x="38" y="112" class="font-ui" font-size="10.5" fill="{colors["text_secondary"]}">Lookahead stream</text>'
    )

    # Main Parsing Stage container (x: 24..688, y: 142..518).
    svg_parts.append(
        f'  <rect x="{fmt_num(metrics.stage_x)}" y="{fmt_num(metrics.stage_y)}" '
        f'width="{fmt_num(metrics.stage_w)}" height="{fmt_num(metrics.stage_h)}" rx="8" '
        f'fill="{colors["stage_bg"]}" stroke="{colors["stage_border"]}" stroke-width="1" filter="url(#card-shadow)"/>'
    )
    svg_parts.append(
        f'  <text x="{fmt_num(metrics.stage_x + 14)}" y="{fmt_num(metrics.stage_y + 20)}" '
        f'class="font-ui section-cap">PARSING STACK &amp; DERIVATION FOREST</text>'
    )
    svg_parts.append(
        f'  <text x="{fmt_num(metrics.stage_x + metrics.stage_w - 14)}" y="{fmt_num(metrics.stage_y + 20)}" '
        f'text-anchor="end" class="font-ui" font-size="10.5" fill="{colors["text_muted"]}">'
        f'bottom  &#x2192;  top of stack</text>'
    )
    # Subtle horizontal stack rail line at y = STACK_Y.
    svg_parts.append(
        f'  <line x1="{fmt_num(metrics.stage_x + 18)}" y1="{fmt_num(metrics.stack_y)}" '
        f'x2="{fmt_num(metrics.stage_x + metrics.stage_w - 18)}" y2="{fmt_num(metrics.stack_y)}" '
        f'stroke="{colors["stack_rail"]}" stroke-width="1.2" stroke-dasharray="4 4"/>'
    )
    svg_parts.append(
        f'  <text x="{fmt_num(metrics.stage_x + 18)}" y="{fmt_num(metrics.stack_y - 8)}" '
        f'class="font-ui" font-size="9.5" font-weight="600" fill="{colors["text_muted"]}">STACK LEVEL</text>'
    )

    # Right Sidebar Panels (x: 704..956, width: 252).
    panel_x, panel_w = 704, 252

    # Card 1: Grammar Productions (y: 68..264).
    prod_row_h = 26
    prod_list_top = 98
    prod_card_h = max(172, 42 + len(productions) * prod_row_h + (22 if terminal_note else 6))
    prod_card_h = min(prod_card_h, 224)
    svg_parts.append(
        f'  <rect x="{panel_x}" y="68" width="{panel_w}" height="{prod_card_h}" rx="8" '
        f'fill="{colors["panel_bg"]}" stroke="{colors["panel_border"]}" stroke-width="1" filter="url(#card-shadow)"/>'
    )
    svg_parts.append(
        f'  <text x="{panel_x + 14}" y="87" class="font-ui section-cap">GRAMMAR PRODUCTIONS</text>'
    )
    # Render active production highlight bars BEHIND the crisp rule text.
    svg_parts.append('  <g id="prod-highlight-layer">')
    for step, (st, et) in zip(steps, step_windows):
        if step.kind == "reduce" and step.production is not None:
            ry = prod_list_top + (step.production.index - 1) * prod_row_h
            vis_anim = build_discrete_visibility(st, et, total_dur)
            svg_parts.append('    <g opacity="0">')
            if vis_anim:
                svg_parts.append(f"      {vis_anim}")
            svg_parts.append(
                f'      <rect x="{panel_x + 10}" y="{ry - 1}" width="{panel_w - 20}" height="24" rx="5" '
                f'fill="{colors["prod_active_bg"]}" stroke="{colors["prod_active_border"]}" stroke-width="1.2"/>'
            )
            svg_parts.append(
                f'      <rect x="{panel_x + 10}" y="{ry + 2}" width="3.5" height="18" rx="1.5" '
                f'fill="{colors["reduce_fg"]}"/>'
            )
            svg_parts.append("    </g>")
    svg_parts.append("  </g>")
    for idx_p, prod in enumerate(productions):
        ry = prod_list_top + idx_p * prod_row_h
        svg_parts.append(
            f'  <text x="{panel_x + 18}" y="{ry + 16}" class="font-mono" font-size="11" '
            f'fill="{colors["text_muted"]}">({prod.index})</text>'
        )
        # Render LHS italic serif + arrow + RHS with nonterminals italic serif & terminals mono.
        rule_spans = [
            f'<tspan class="font-serif" font-style="italic" font-weight="700" font-size="14" fill="{colors["nonterm_text"]}">{html.escape(prod.lhs)}</tspan>',
            f'<tspan class="font-ui" font-size="13" fill="{colors["text_secondary"]}">\u00a0\u00a0\u2192\u00a0\u00a0</tspan>',
        ]
        for s_i, sym in enumerate(prod.rhs):
            if s_i > 0:
                rule_spans.append('<tspan>\u00a0\u00a0</tspan>')
            if sym in automaton.nonterminals:
                rule_spans.append(
                    f'<tspan class="font-serif" font-style="italic" font-weight="700" font-size="14" fill="{colors["nonterm_text"]}">{html.escape(sym)}</tspan>'
                )
            else:
                rule_spans.append(
                    f'<tspan class="font-mono" font-weight="700" font-size="12.5" fill="{colors["term_text"]}">{html.escape(sym)}</tspan>'
                )
        svg_parts.append(
            f'  <text x="{panel_x + 48}" y="{ry + 16}">{"".join(rule_spans)}</text>'
        )
    if terminal_note:
        svg_parts.append(
            f'  <line x1="{panel_x + 14}" y1="{68 + prod_card_h - 24}" '
            f'x2="{panel_x + panel_w - 14}" y2="{68 + prod_card_h - 24}" '
            f'stroke="{colors["header_border"]}" stroke-width="1"/>'
        )
        svg_parts.append(
            f'  <text x="{panel_x + 14}" y="{68 + prod_card_h - 9}" class="font-mono" '
            f'font-size="9.3" fill="{colors["text_secondary"]}">{html.escape(terminal_note)}</text>'
        )

    # Card 2: Current Action / Trace Description.
    act_y = 68 + prod_card_h + 12
    act_h = 122
    svg_parts.append(
        f'  <rect x="{panel_x}" y="{act_y}" width="{panel_w}" height="{act_h}" rx="8" '
        f'fill="{colors["panel_bg"]}" stroke="{colors["panel_border"]}" stroke-width="1" filter="url(#card-shadow)"/>'
    )
    svg_parts.append(
        f'  <text x="{panel_x + 14}" y="{act_y + 19}" class="font-ui section-cap">TRANSITION DETAIL</text>'
    )

    # Card 3: Notation Legend.
    leg_y = act_y + act_h + 12
    leg_h = 518 - leg_y
    svg_parts.append(
        f'  <rect x="{panel_x}" y="{leg_y}" width="{panel_w}" height="{leg_h}" rx="8" '
        f'fill="{colors["panel_bg"]}" stroke="{colors["panel_border"]}" stroke-width="1" filter="url(#card-shadow)"/>'
    )
    svg_parts.append(
        f'  <text x="{panel_x + 14}" y="{leg_y + 19}" class="font-ui section-cap">NOTATION</text>'
    )
    # Legend items (2x2 or clean vertical list).
    ly1 = leg_y + 38
    ly2 = leg_y + 62
    ly3 = leg_y + 84
    ly4 = leg_y + 104
    if leg_h >= 116:
        rows = [
            (ly1, "term", "Terminal symbol (token)"),
            (ly2, "nonterm", "Non-terminal symbol (LHS)"),
            (ly3, "spine", "Parsing stack adjacency"),
            (ly4, "tree", "Derivation tree edge"),
        ]
    else:
        rows = [
            (leg_y + 36, "term", "Terminal symbol (token)"),
            (leg_y + 56, "nonterm", "Non-terminal symbol"),
            (leg_y + 75, "spine", "Parsing stack spine"),
            (leg_y + 92, "tree", "Derivation tree edge"),
        ]
    for ry, kind_l, desc_l in rows:
        if kind_l == "term":
            svg_parts.append(
                f'  <circle cx="{panel_x + 24}" cy="{ry - 3}" r="8.2" '
                f'fill="{colors["term_fill"]}" stroke="{colors["term_stroke"]}" stroke-width="1.7"/>'
            )
            svg_parts.append(
                f'  <text x="{panel_x + 24}" y="{ry}" text-anchor="middle" class="font-mono" '
                f'font-size="8.5" font-weight="700" fill="{colors["term_text"]}">d</text>'
            )
        elif kind_l == "nonterm":
            svg_parts.append(
                f'  <circle cx="{panel_x + 24}" cy="{ry - 3}" r="8.2" '
                f'fill="{colors["nonterm_fill"]}" stroke="{colors["nonterm_stroke"]}" stroke-width="1.7"/>'
            )
            svg_parts.append(
                f'  <text x="{panel_x + 24}" y="{ry + 0.2}" text-anchor="middle" class="font-serif" '
                f'font-style="italic" font-size="8.8" font-weight="700" fill="{colors["nonterm_text"]}">A</text>'
            )
        elif kind_l == "spine":
            svg_parts.append(
                f'  <line x1="{panel_x + 15}" y1="{ry - 3}" x2="{panel_x + 33}" y2="{ry - 3}" '
                f'stroke="{colors["spine_edge"]}" stroke-width="2.6" stroke-linecap="round"/>'
            )
        elif kind_l == "tree":
            svg_parts.append(
                f'  <line x1="{panel_x + 24}" y1="{ry - 9}" x2="{panel_x + 24}" y2="{ry + 3}" '
                f'stroke="{colors["tree_edge"]}" stroke-width="1.8" stroke-linecap="round"/>'
            )
        svg_parts.append(
            f'  <text x="{panel_x + 42}" y="{ry + 1}" class="font-ui" font-size="11" '
            f'fill="{colors["text_secondary"]}">{html.escape(desc_l)}</text>'
        )

    # -----------------------------------------------------------------------
    # Animated Handle Bracket Box (behind nodes on STACK_Y)
    # -----------------------------------------------------------------------
    box_y = metrics.stack_y - metrics.node_radius - 11.0
    box_h = 2.0 * (metrics.node_radius + 11.0)
    svg_parts.append('  <g id="handle-box-layer">')
    box_anims = [
        build_spline_animate(
            "x", kf_times, [fmt_num(v) for v in handle_box_x], kf_splines, total_dur
        ),
        build_spline_animate(
            "width", kf_times, [fmt_num(v) for v in handle_box_w], kf_splines, total_dur
        ),
        build_spline_animate(
            "opacity", kf_times, [fmt_num(v) for v in handle_box_op], kf_splines, total_dur
        ),
    ]
    svg_parts.append(
        f'    <rect x="{fmt_num(handle_box_x[0])}" y="{fmt_num(box_y)}" '
        f'width="{fmt_num(handle_box_w[0])}" height="{fmt_num(box_h)}" rx="14" '
        f'fill="{colors["handle_box_fill"]}" stroke="{colors["handle_box_stroke"]}" '
        f'stroke-width="1.6" stroke-dasharray="5 3" opacity="0">'
    )
    for a in box_anims:
        if a:
            svg_parts.append(f"      {a}")
    svg_parts.append("    </rect>")
    # Tiny "handle" tag above the dashed box.
    label_xs = [bx + bw / 2.0 for bx, bw in zip(handle_box_x, handle_box_w)]
    lbl_anims = [
        build_spline_animate(
            "x", kf_times, [fmt_num(v) for v in label_xs], kf_splines, total_dur
        ),
        build_spline_animate(
            "opacity", kf_times, [fmt_num(v) for v in handle_box_op], kf_splines, total_dur
        ),
    ]
    svg_parts.append(
        f'    <text x="{fmt_num(label_xs[0])}" y="{fmt_num(box_y - 5)}" text-anchor="middle" '
        f'class="font-ui" font-size="9.5" font-weight="700" letter-spacing="0.06em" '
        f'fill="{colors["reduce_fg"]}" opacity="0">HANDLE'
    )
    for a in lbl_anims:
        if a:
            svg_parts.append(f"      {a}")
    svg_parts.append("    </text>")
    svg_parts.append("  </g>")

    # -----------------------------------------------------------------------
    # Animated Edges Layer (Stack Spine Edges + Derivation Tree Edges)
    # -----------------------------------------------------------------------
    svg_parts.append('  <g id="edges-layer">')

    # Stack spine edges (horizontal links connecting consecutive stack roots).
    for pair in all_spine_edges:
        coords_list = spine_edge_xy[pair]
        ops = spine_edge_op[pair]
        x1_0, y1_0, x2_0, y2_0 = coords_list[0]
        anims = [
            build_spline_animate("x1", kf_times, [fmt_num(c[0]) for c in coords_list], kf_splines, total_dur),
            build_spline_animate("y1", kf_times, [fmt_num(c[1]) for c in coords_list], kf_splines, total_dur),
            build_spline_animate("x2", kf_times, [fmt_num(c[2]) for c in coords_list], kf_splines, total_dur),
            build_spline_animate("y2", kf_times, [fmt_num(c[3]) for c in coords_list], kf_splines, total_dur),
            build_spline_animate("opacity", kf_times, [fmt_num(v) for v in ops], kf_splines, total_dur),
        ]
        svg_parts.append(
            f'    <line x1="{fmt_num(x1_0)}" y1="{fmt_num(y1_0)}" '
            f'x2="{fmt_num(x2_0)}" y2="{fmt_num(y2_0)}" '
            f'stroke="{colors["spine_edge"]}" stroke-width="2.8" stroke-linecap="round" '
            f'opacity="{fmt_num(ops[0])}">'
        )
        for a in anims:
            if a:
                svg_parts.append(f"      {a}")
        svg_parts.append("    </line>")

    # Derivation tree edges (parent -> child).
    for pair in all_tree_edges:
        coords_list = tree_edge_xy[pair]
        ops = tree_edge_op[pair]
        strokes = tree_edge_hl[pair]
        x1_0, y1_0, x2_0, y2_0 = coords_list[0]
        anims = [
            build_spline_animate("x1", kf_times, [fmt_num(c[0]) for c in coords_list], kf_splines, total_dur),
            build_spline_animate("y1", kf_times, [fmt_num(c[1]) for c in coords_list], kf_splines, total_dur),
            build_spline_animate("x2", kf_times, [fmt_num(c[2]) for c in coords_list], kf_splines, total_dur),
            build_spline_animate("y2", kf_times, [fmt_num(c[3]) for c in coords_list], kf_splines, total_dur),
            build_spline_animate("opacity", kf_times, [fmt_num(v) for v in ops], kf_splines, total_dur),
            build_spline_animate("stroke", kf_times, strokes, kf_splines, total_dur),
        ]
        svg_parts.append(
            f'    <line x1="{fmt_num(x1_0)}" y1="{fmt_num(y1_0)}" '
            f'x2="{fmt_num(x2_0)}" y2="{fmt_num(y2_0)}" '
            f'stroke="{strokes[0]}" stroke-width="1.9" stroke-linecap="round" '
            f'opacity="{fmt_num(ops[0])}">'
        )
        for a in anims:
            if a:
                svg_parts.append(f"      {a}")
        svg_parts.append("    </line>")

    svg_parts.append("  </g>")

    # -----------------------------------------------------------------------
    # Animated Nodes Layer
    # -----------------------------------------------------------------------
    svg_parts.append('  <g id="nodes-layer">')
    for nid, node in all_nodes.items():
        xs = node_x[nid]
        ys = node_y[nid]
        ops = node_op[nid]
        rs = node_r[nid]
        h_ops = node_halo_op[nid]
        h_cols = node_halo_color[nid]

        fill_col = colors["term_fill"] if node.is_terminal else colors["nonterm_fill"]
        stroke_col = colors["term_stroke"] if node.is_terminal else colors["nonterm_stroke"]
        text_col = colors["term_text"] if node.is_terminal else colors["nonterm_text"]

        # Halo ring (subtle outer highlight during Shift / Reduce / Accept).
        halo_rs = [r + 5.0 for r in rs]
        halo_anims = [
            build_spline_animate("cx", kf_times, [fmt_num(v) for v in xs], kf_splines, total_dur),
            build_spline_animate("cy", kf_times, [fmt_num(v) for v in ys], kf_splines, total_dur),
            build_spline_animate("r", kf_times, [fmt_num(v) for v in halo_rs], kf_splines, total_dur),
            build_spline_animate("opacity", kf_times, [fmt_num(v * 0.35) for v in h_ops], kf_splines, total_dur),
            build_spline_animate("stroke", kf_times, h_cols, kf_splines, total_dur),
        ]
        svg_parts.append(
            f'    <circle cx="{fmt_num(xs[0])}" cy="{fmt_num(ys[0])}" r="{fmt_num(halo_rs[0])}" '
            f'fill="none" stroke="{h_cols[0]}" stroke-width="4" opacity="0">'
        )
        for a in halo_anims:
            if a:
                svg_parts.append(f"      {a}")
        svg_parts.append("    </circle>")

        # Main circular node.
        circ_anims = [
            build_spline_animate("cx", kf_times, [fmt_num(v) for v in xs], kf_splines, total_dur),
            build_spline_animate("cy", kf_times, [fmt_num(v) for v in ys], kf_splines, total_dur),
            build_spline_animate("r", kf_times, [fmt_num(v) for v in rs], kf_splines, total_dur),
            build_spline_animate("opacity", kf_times, [fmt_num(v) for v in ops], kf_splines, total_dur),
        ]
        svg_parts.append(
            f'    <circle cx="{fmt_num(xs[0])}" cy="{fmt_num(ys[0])}" r="{fmt_num(rs[0])}" '
            f'fill="{fill_col}" stroke="{stroke_col}" stroke-width="2" '
            f'filter="url(#node-shadow)" opacity="{fmt_num(ops[0])}">'
        )
        for a in circ_anims:
            if a:
                svg_parts.append(f"      {a}")
        svg_parts.append("    </circle>")

        # Node symbol label centered inside circle.
        font_cls = "font-mono" if node.is_terminal else "font-serif"
        font_style = "" if node.is_terminal else ' font-style="italic"'
        label_len = len(node.label)
        base_fs = metrics.node_radius * (0.82 if node.is_terminal else 0.92)
        if label_len >= 3:
            base_fs *= 0.72
        elif label_len == 2:
            base_fs *= 0.85
        text_ys = [y + base_fs * 0.34 for y in ys]
        text_anims = [
            build_spline_animate("x", kf_times, [fmt_num(v) for v in xs], kf_splines, total_dur),
            build_spline_animate("y", kf_times, [fmt_num(v) for v in text_ys], kf_splines, total_dur),
            build_spline_animate("opacity", kf_times, [fmt_num(v) for v in ops], kf_splines, total_dur),
        ]
        svg_parts.append(
            f'    <text x="{fmt_num(xs[0])}" y="{fmt_num(text_ys[0])}" text-anchor="middle" '
            f'class="{font_cls}"{font_style} font-size="{fmt_num(base_fs)}" font-weight="700" '
            f'fill="{text_col}" opacity="{fmt_num(ops[0])}">{html.escape(node.label)}'
        )
        for a in text_anims:
            if a:
                svg_parts.append(f"      {a}")
        svg_parts.append("    </text>")

    svg_parts.append("  </g>")

    # -----------------------------------------------------------------------
    # Discrete Per-Step HUD Overlays (Header Badge, Input Buffer, Active Rule, Detail Card)
    # -----------------------------------------------------------------------
    total_steps = len(steps) - 1
    svg_parts.append('  <g id="step-hud-layer">')

    for step, (st, et) in zip(steps, step_windows):
        vis_anim = build_discrete_visibility(st, et, total_dur)
        init_op = "1" if st == 0.0 else "0"
        svg_parts.append(f'    <g opacity="{init_op}">')
        if vis_anim:
            svg_parts.append(f"      {vis_anim}")

        # 1. Header Step Counter & Action Pill.
        if step.kind == "initial":
            pill_bg, pill_bd, pill_fg = colors["init_bg"], colors["init_border"], colors["init_fg"]
            pill_text = "Initial State"
        elif step.kind == "shift":
            pill_bg, pill_bd, pill_fg = colors["shift_bg"], colors["shift_border"], colors["shift_fg"]
            shifted_lex = stream[step.action_lookahead_index].lexeme
            pill_text = f"Shift  '{shifted_lex}'"
        elif step.kind == "reduce":
            assert step.production is not None
            pill_bg, pill_bd, pill_fg = colors["reduce_bg"], colors["reduce_border"], colors["reduce_fg"]
            pill_text = f"Reduce  ({step.production.index})  {step.production.format_rule()}"
        else:
            pill_bg, pill_bd, pill_fg = colors["accept_bg"], colors["accept_border"], colors["accept_fg"]
            pill_text = "Accept"

        step_label = f"Step {step.step_index:02d} / {total_steps:02d}"
        pill_w = max(118, min(280, len(pill_text) * 8.2 + 28))
        pill_x = W - 24 - pill_w
        svg_parts.append(
            f'      <text x="{fmt_num(pill_x - 14)}" y="33" text-anchor="end" class="font-mono" '
            f'font-size="11.5" font-weight="600" fill="{colors["text_secondary"]}">{step_label}</text>'
        )
        svg_parts.append(
            f'      <rect x="{fmt_num(pill_x)}" y="14" width="{fmt_num(pill_w)}" height="28" rx="14" '
            f'fill="{pill_bg}" stroke="{pill_bd}" stroke-width="1.2"/>'
        )
        svg_parts.append(
            f'      <text x="{fmt_num(pill_x + pill_w / 2.0)}" y="32" text-anchor="middle" '
            f'class="font-ui" font-size="12" font-weight="700" fill="{pill_fg}">'
            f'{html.escape(pill_text)}</text>'
        )

        # 2. Input Buffer Tokens + Lookahead Pointer.
        # During a shift step, highlight the token currently being consumed; during reduce/accept, highlight lookahead.
        active_tok_idx = step.action_lookahead_index
        consumed_cutoff = step.consumed_before if step.kind == "shift" else step.consumed_after

        for t_i, tok in enumerate(stream):
            cx = tok_centers[t_i]
            bx = cx - tok_cell_w / 2.0
            by = 79.0
            bh = 30.0
            if t_i < consumed_cutoff:
                c_bg = colors["tok_consumed_bg"]
                c_bd = colors["tok_consumed_border"]
                c_fg = colors["tok_consumed_fg"]
                sw = "1"
            elif t_i == active_tok_idx:
                if step.kind == "accept":
                    c_bg, c_bd, c_fg = colors["accept_bg"], colors["accept_fg"], colors["accept_fg"]
                elif step.kind == "reduce":
                    c_bg, c_bd, c_fg = colors["reduce_bg"], colors["reduce_fg"], colors["reduce_fg"]
                else:
                    c_bg, c_bd, c_fg = colors["tok_la_bg"], colors["tok_la_border"], colors["tok_la_fg"]
                sw = "1.8"
            else:
                c_bg, c_bd, c_fg = colors["tok_bg"], colors["tok_border"], colors["tok_fg"]
                sw = "1"

            svg_parts.append(
                f'      <rect x="{fmt_num(bx)}" y="{fmt_num(by)}" width="{fmt_num(tok_cell_w)}" '
                f'height="{fmt_num(bh)}" rx="6" fill="{c_bg}" stroke="{c_bd}" stroke-width="{sw}"/>'
            )
            svg_parts.append(
                f'      <text x="{fmt_num(cx)}" y="{fmt_num(by + 19.5)}" text-anchor="middle" '
                f'class="font-mono" font-size="13.5" font-weight="700" fill="{c_fg}">'
                f'{html.escape(tok.lexeme)}</text>'
            )

        # Lookahead chevron indicator below active token cell.
        la_cx = tok_centers[active_tok_idx]
        la_color = (
            colors["accept_fg"]
            if step.kind == "accept"
            else (colors["reduce_fg"] if step.kind == "reduce" else colors["shift_fg"])
        )
        la_caption = "shifting" if step.kind == "shift" else "lookahead"
        svg_parts.append(
            f'      <polygon points="{fmt_num(la_cx)},111 {fmt_num(la_cx - 4.5)},116.5 {fmt_num(la_cx + 4.5)},116.5" '
            f'fill="{la_color}"/>'
        )
        svg_parts.append(
            f'      <text x="{fmt_num(la_cx)}" y="125.5" text-anchor="middle" class="font-ui" '
            f'font-size="9" font-weight="700" letter-spacing="0.04em" fill="{la_color}">{la_caption}</text>'
        )

        # 3. Transition Detail Card text.
        dx = panel_x + 14
        if step.kind == "initial":
            d_title = "Initial Configuration"
            d_color = colors["text_primary"]
            d_lines = [
                "Parsing stack is empty.",
                f"Initial lookahead: '{stream[0].lexeme}'.",
                "Scan input tokens left-to-right.",
            ]
        elif step.kind == "shift":
            shifted_tok = stream[step.action_lookahead_index]
            d_title = f"Shift  '{shifted_tok.lexeme}'"
            d_color = colors["shift_fg"]
            sym_desc = (
                f"token '{shifted_tok.lexeme}' ({shifted_tok.symbol})"
                if shifted_tok.lexeme != shifted_tok.symbol
                else f"terminal '{shifted_tok.lexeme}'"
            )
            d_lines = [
                f"Consume {sym_desc}.",
                "Push leaf node onto stack top.",
                f"Next lookahead: '{step.lookahead_lexeme}'.",
            ]
        elif step.kind == "reduce":
            assert step.production is not None
            arity = len(step.production.rhs)
            d_title = f"Reduce  {step.production.format_rule()}"
            d_color = colors["reduce_fg"]
            d_lines = [
                f"Pop {arity}-symbol handle from stack.",
                f"Push '{step.production.lhs}'; attach handle below.",
                f"Lookahead remains '{step.lookahead_lexeme}'.",
            ]
        else:
            d_title = "Accept"
            d_color = colors["accept_fg"]
            d_lines = [
                f"Start symbol '{start_symbol}' reached on '$'.",
                "Derivation tree complete.",
                "Input accepted: w \u2208 L(G).",
            ]

        svg_parts.append(
            f'      <text x="{dx}" y="{act_y + 42}" class="font-ui" font-size="13.5" '
            f'font-weight="700" fill="{d_color}">{html.escape(d_title)}</text>'
        )
        for l_i, line_txt in enumerate(d_lines):
            svg_parts.append(
                f'      <text x="{dx}" y="{act_y + 64 + l_i * 19}" class="font-ui" font-size="11.2" '
                f'fill="{colors["text_secondary"]}">{html.escape(line_txt)}</text>'
            )

        # Stack symbolic summary at bottom-left of stage.
        before_syms = [n.label for n in step.stack_before]
        after_syms = [n.label for n in step.stack_after]
        fmt_stack = lambda syms: "[ " + " ".join(syms) + " ]" if syms else "[ \u03b5 ]"
        if step.kind == "reduce":
            stack_summary = f"Stack: {fmt_stack(before_syms)}  \u21d2  {fmt_stack(after_syms)}"
        elif step.kind == "shift":
            stack_summary = f"Stack: {fmt_stack(before_syms)}  \u2192  {fmt_stack(after_syms)}"
        else:
            stack_summary = f"Stack: {fmt_stack(after_syms)}"
        svg_parts.append(
            f'      <text x="{fmt_num(metrics.stage_x + 14)}" y="{fmt_num(metrics.stage_y + metrics.stage_h - 12)}" '
            f'class="font-mono" font-size="11" fill="{colors["text_secondary"]}">'
            f'{html.escape(stack_summary)}</text>'
        )

        svg_parts.append("    </g>")

    svg_parts.append("  </g>")

    # -----------------------------------------------------------------------
    # Bottom Timeline Progress Bar
    # -----------------------------------------------------------------------
    bar_x, bar_y, bar_w, bar_h = 24.0, 534.0, 932.0, 6.0
    svg_parts.append('  <g id="progress-bar">')
    svg_parts.append(
        f'    <rect x="{fmt_num(bar_x)}" y="{fmt_num(bar_y)}" width="{fmt_num(bar_w)}" '
        f'height="{fmt_num(bar_h)}" rx="3" fill="{colors["progress_track"]}"/>'
    )
    svg_parts.append(
        f'    <rect x="{fmt_num(bar_x)}" y="{fmt_num(bar_y)}" width="0" '
        f'height="{fmt_num(bar_h)}" rx="3" fill="{colors["progress_fill"]}">'
    )
    svg_parts.append(
        f'      <animate attributeName="width" from="0" to="{fmt_num(bar_w)}" '
        f'dur="{fmt_num(total_dur)}s" repeatCount="indefinite" />'
    )
    svg_parts.append("    </rect>")
    for st, _ in step_windows[1:]:
        tx = bar_x + (st / total_dur) * bar_w
        svg_parts.append(
            f'    <line x1="{fmt_num(tx)}" y1="{fmt_num(bar_y - 1)}" '
            f'x2="{fmt_num(tx)}" y2="{fmt_num(bar_y + bar_h + 1)}" '
            f'stroke="{colors["canvas_bg"]}" stroke-width="1.2"/>'
        )
    svg_parts.append("  </g>")

    svg_parts.append("</svg>\n")
    return "\n".join(svg_parts), steps, total_dur


def main() -> None:
    parser = argparse.ArgumentParser(
        description="Generate a GitHub-README-compatible animated SVG of LR(1) shift-reduce parsing."
    )
    parser.add_argument(
        "--config",
        type=Path,
        default=Path(__file__).parent / "examples" / "expr_precedence.json",
        help="Path to JSON grammar & token configuration file.",
    )
    parser.add_argument(
        "--output",
        type=Path,
        default=Path("images/lr_shift_reduce.svg"),
        help="Output SVG file path.",
    )
    parser.add_argument(
        "--theme",
        choices=sorted(THEMES.keys()),
        default=None,
        help="Override theme defined in config JSON.",
    )
    parser.add_argument(
        "--print-trace",
        action="store_true",
        help="Print the computed LR(1) shift-reduce action trace to stdout.",
    )
    args = parser.parse_args()

    config = json.loads(args.config.read_text(encoding="utf-8"))
    if args.theme is not None:
        config["theme"] = args.theme

    svg_text, steps, total_dur = generate_svg(config)
    args.output.parent.mkdir(parents=True, exist_ok=True)
    args.output.write_text(svg_text, encoding="utf-8")

    if args.print_trace:
        print(f"Generated {args.output} ({len(svg_text):,} bytes, {total_dur:.2f}s loop, {len(steps) - 1} transitions):")
        for s in steps:
            if s.kind == "initial":
                print(f"  [00] Initial | lookahead={s.lookahead_lexeme}")
            elif s.kind == "shift":
                print(f"  [{s.step_index:02d}] Shift   | stack={[n.label for n in s.stack_after]} | next_la={s.lookahead_lexeme}")
            elif s.kind == "reduce":
                assert s.production is not None
                print(f"  [{s.step_index:02d}] Reduce  | {s.production.format_rule():12s} | stack={[n.label for n in s.stack_after]} | la={s.lookahead_lexeme}")
            elif s.kind == "accept":
                print(f"  [{s.step_index:02d}] Accept  | stack={[n.label for n in s.stack_after]}")


if __name__ == "__main__":
    main()
