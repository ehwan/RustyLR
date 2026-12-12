#!/usr/bin/env python3
"""
GLR (Generalized LR) Shared-Prefix Branching Animated SVG Generator.

Constructs a non-deterministic canonical LR(1) parsing table from a declarative JSON
grammar specification, simulates GLR parsing using a persistent shared-prefix
branching stack (without copying common ancestors), detects LR(1) conflicts to fork
parallel branches, dynamically prunes invalid branches on NoAction, and emits a
self-contained, GitHub-README-compatible animated SVG (pure SMIL, zero JavaScript).

Usage:
    python3 scripts/lr_animation/generate_glr.py \
        --config scripts/lr_animation/examples/glr_local_ambiguity.json \
        --output images/glr_branching.svg \
        --print-trace
"""

from __future__ import annotations

import argparse
import html
import json
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any, Literal

EOF_SYMBOL = "$"
AUGMENTED_START = "__AUGMENTED_START__"

Symbol = str
GLRStepKind = Literal[
    "initial",
    "shift",
    "parallel_shift",
    "reduce",
    "fork_reduce",
    "prune",
    "accept",
]

EASE_STD = "0.4 0 0.2 1"
EASE_OUT = "0.22 1 0.36 1"
EASE_IN = "0.4 0 1 1"
EASE_LINEAR = "0 0 1 1"


# ---------------------------------------------------------------------------
# Formal Grammar & Non-Deterministic Canonical LR(1) Automaton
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
class StackNode:
    """A persistent Graph-Structured Stack node (shared across forked branches)."""

    uid: int
    state: int
    symbol: Symbol
    label: str
    is_terminal: bool
    parent: "StackNode | None" = None
    derivation_children: list["StackNode"] = field(default_factory=list)
    production_index: int | None = None


@dataclass
class Branch:
    """An active GLR parsing branch pointing to its current stack top."""

    branch_id: int
    head: StackNode | None

    @property
    def state(self) -> int:
        return self.head.state if self.head is not None else 0


@dataclass
class GLRStep:
    """A synchronized transition step in the GLR branching trace."""

    step_index: int
    kind: GLRStepKind
    consumed_before: int
    consumed_after: int
    action_lookahead_index: int
    lookahead_symbol: Symbol
    lookahead_lexeme: str
    branches_before: list[Branch]
    branches_after: list[Branch]
    active_productions: list[Production] = field(default_factory=list)
    shifted_node_ids: list[int] = field(default_factory=list)
    reduced_node_ids: list[int] = field(default_factory=list)
    handle_node_ids: list[int] = field(default_factory=list)
    fork_anchor_id: int | None = None
    pruned_branch_ids: list[int] = field(default_factory=list)
    pruned_node_ids: list[int] = field(default_factory=list)
    pruned_expected: list[Symbol] = field(default_factory=list)
    conflict_kind: str | None = None


class GLRError(ValueError):
    """Raised when no GLR branch survives to parse the input token stream."""


def stack_chain(head: StackNode | None) -> list[StackNode]:
    """Return stack nodes ordered from bottom-of-stack to head."""
    nodes: list[StackNode] = []
    cur = head
    while cur is not None:
        nodes.append(cur)
        cur = cur.parent
    nodes.reverse()
    return nodes


def reachable_graph(
    branches: list[Branch],
) -> tuple[
    dict[int, StackNode],
    set[int],
    set[tuple[int, int]],
    set[tuple[int, int]],
]:
    """Compute all reachable nodes, live stack nodes, stack edges, and derivation edges."""
    all_nodes: dict[int, StackNode] = {}
    stack_node_ids: set[int] = set()
    stack_edges: set[tuple[int, int]] = set()
    tree_edges: set[tuple[int, int]] = set()

    def walk_deriv(node: StackNode) -> None:
        if node.uid in all_nodes:
            return
        all_nodes[node.uid] = node
        for c in node.derivation_children:
            tree_edges.add((node.uid, c.uid))
            walk_deriv(c)

    for b in branches:
        chain = stack_chain(b.head)
        for n in chain:
            stack_node_ids.add(n.uid)
            if n.parent is not None:
                stack_edges.add((n.parent.uid, n.uid))
            walk_deriv(n)

    # Ensure derivation edges from any already-visited node are all included.
    for n in all_nodes.values():
        for c in n.derivation_children:
            tree_edges.add((n.uid, c.uid))

    return all_nodes, stack_node_ids, stack_edges, tree_edges


class GLRAutomaton:
    """Canonical LR(1) automaton retaining all shift/reduce and reduce/reduce conflicts."""

    def __init__(self, start_symbol: Symbol, productions: list[Production]) -> None:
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

        self.first_sets = self._compute_first_sets()
        self.states: list[frozenset[tuple[int, int, Symbol]]] = []
        self.action_table: dict[tuple[int, Symbol], list[tuple[str, int]]] = {}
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

    def _add_action(self, state: int, terminal: Symbol, act: tuple[str, int]) -> None:
        lst = self.action_table.setdefault((state, terminal), [])
        if act not in lst:
            lst.append(act)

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
                    self._add_action(idx, sym, ("shift", target_idx))

            for prod_idx, dot, lookahead in state:
                prod = self.productions[prod_idx]
                if dot == len(prod.rhs):
                    if prod_idx == 0 and lookahead == EOF_SYMBOL:
                        self._add_action(idx, EOF_SYMBOL, ("accept", 0))
                    else:
                        self._add_action(idx, lookahead, ("reduce", prod_idx))

    def _expected_terminals(self, state: int) -> list[Symbol]:
        return sorted(
            sym for (st, sym), acts in self.action_table.items() if st == state and acts
        )

    def simulate(self, tokens: list[Token]) -> list[GLRStep]:
        """Simulate synchronized token-by-token GLR parsing with shared-prefix branching."""
        stream = tokens + [Token(EOF_SYMBOL, EOF_SYMBOL)]
        next_uid = 1
        next_branch_id = 2

        branches: list[Branch] = [Branch(branch_id=1, head=None)]
        steps: list[GLRStep] = [
            GLRStep(
                step_index=0,
                kind="initial",
                consumed_before=0,
                consumed_after=0,
                action_lookahead_index=0,
                lookahead_symbol=stream[0].symbol,
                lookahead_lexeme=stream[0].lexeme,
                branches_before=[Branch(1, None)],
                branches_after=[Branch(1, None)],
            )
        ]

        step_num = 0
        pos = 0

        def clone_branches(blist: list[Branch]) -> list[Branch]:
            return [Branch(b.branch_id, b.head) for b in blist]

        while pos < len(stream):
            la = stream[pos]

            # Phase A: Execute reductions & forks until every branch is ready to shift/accept/fail.
            # Track which branches have already finished their shift-branch survival during a fork.
            settled_for_token: set[int] = set()
            guard = 0
            while True:
                guard += 1
                if guard > 64:
                    raise GLRError("Reduction loop exceeded safety bound (possible cyclic grammar).")

                any_reduce = False
                branches_before = clone_branches(branches)
                next_branches: list[Branch] = []
                active_prods: list[Production] = []
                reduced_ids: list[int] = []
                handle_ids: list[int] = []
                fork_anchor_id: int | None = None
                conflict_kind: str | None = None
                did_fork = False

                for b in branches:
                    if b.branch_id in settled_for_token:
                        next_branches.append(b)
                        continue
                    acts = self.action_table.get((b.state, la.symbol), [])
                    reduces = [a for a in acts if a[0] == "reduce"]
                    non_reduces = [a for a in acts if a[0] in ("shift", "accept")]

                    if not reduces:
                        next_branches.append(b)
                        continue

                    any_reduce = True
                    is_conflict = (len(reduces) + len(non_reduces)) > 1
                    if is_conflict:
                        did_fork = True
                        if non_reduces:
                            conflict_kind = "Shift/Reduce"
                        else:
                            conflict_kind = "Reduce/Reduce"

                    # Spawn reduced branches first (upper lanes), then keep shift branch (lower lane).
                    for r_idx, (_, prod_idx) in enumerate(reduces):
                        prod = self.productions[prod_idx]
                        active_prods.append(prod)
                        arity = len(prod.rhs)
                        handle: list[StackNode] = []
                        cur = b.head
                        for _ in range(arity):
                            assert cur is not None
                            handle.append(cur)
                            cur = cur.parent
                        handle.reverse()
                        base = cur
                        if is_conflict and fork_anchor_id is None and base is not None:
                            fork_anchor_id = base.uid

                        base_state = base.state if base is not None else 0
                        goto_state = self.goto_table[(base_state, prod.lhs)]
                        new_node = StackNode(
                            uid=next_uid,
                            state=goto_state,
                            symbol=prod.lhs,
                            label=prod.lhs,
                            is_terminal=False,
                            parent=base,
                            derivation_children=handle,
                            production_index=prod.index,
                        )
                        next_uid += 1
                        reduced_ids.append(new_node.uid)
                        handle_ids.extend(n.uid for n in handle)

                        if r_idx == 0:
                            # Reuse branch_id for first reduction (clean continuity when not forking,
                            # or upper branch B1 when forking!).
                            next_branches.append(Branch(b.branch_id, new_node))
                        else:
                            next_branches.append(Branch(next_branch_id, new_node))
                            next_branch_id += 1

                    if non_reduces:
                        # Keep the original stack untouched as a forked sibling branch (lower lane)
                        # that will shift/accept on this lookahead token!
                        shift_bid = next_branch_id
                        next_branch_id += 1
                        settled_for_token.add(shift_bid)
                        next_branches.append(Branch(shift_bid, b.head))

                if not any_reduce:
                    break

                branches = next_branches
                step_num += 1
                steps.append(
                    GLRStep(
                        step_index=step_num,
                        kind="fork_reduce" if did_fork else "reduce",
                        consumed_before=pos,
                        consumed_after=pos,
                        action_lookahead_index=pos,
                        lookahead_symbol=la.symbol,
                        lookahead_lexeme=la.lexeme,
                        branches_before=branches_before,
                        branches_after=clone_branches(branches),
                        active_productions=active_prods,
                        reduced_node_ids=reduced_ids,
                        handle_node_ids=handle_ids,
                        fork_anchor_id=fork_anchor_id,
                        conflict_kind=conflict_kind,
                    )
                )

            # Phase B: Check which branches survive on lookahead `la` vs fail with NoAction.
            surviving: list[tuple[Branch, tuple[str, int]]] = []
            pruned: list[Branch] = []
            pruned_expected: set[Symbol] = set()

            for b in branches:
                acts = self.action_table.get((b.state, la.symbol), [])
                step_acts = [a for a in acts if a[0] in ("shift", "accept")]
                if step_acts:
                    surviving.append((b, step_acts[0]))
                else:
                    pruned.append(b)
                    pruned_expected.update(self._expected_terminals(b.state))

            if not surviving:
                raise GLRError(
                    f"All GLR branches failed at token #{pos} ('{la.lexeme}' / {la.symbol})."
                )

            if pruned:
                branches_before = clone_branches(branches)
                surviving_only = [Branch(b.branch_id, b.head) for b, _ in surviving]
                nodes_before, _, _, _ = reachable_graph(branches_before)
                nodes_after, _, _, _ = reachable_graph(surviving_only)
                pruned_nids = sorted(set(nodes_before.keys()) - set(nodes_after.keys()))

                branches = surviving_only
                step_num += 1
                steps.append(
                    GLRStep(
                        step_index=step_num,
                        kind="prune",
                        consumed_before=pos,
                        consumed_after=pos,
                        action_lookahead_index=pos,
                        lookahead_symbol=la.symbol,
                        lookahead_lexeme=la.lexeme,
                        branches_before=branches_before,
                        branches_after=clone_branches(branches),
                        pruned_branch_ids=[b.branch_id for b in pruned],
                        pruned_node_ids=pruned_nids,
                        pruned_expected=sorted(pruned_expected),
                    )
                )

            # Phase C: Accept or Shift (single / parallel) across all surviving branches.
            if la.symbol == EOF_SYMBOL:
                branches_before = clone_branches(branches)
                step_num += 1
                steps.append(
                    GLRStep(
                        step_index=step_num,
                        kind="accept",
                        consumed_before=pos,
                        consumed_after=pos,
                        action_lookahead_index=pos,
                        lookahead_symbol=EOF_SYMBOL,
                        lookahead_lexeme=EOF_SYMBOL,
                        branches_before=branches_before,
                        branches_after=clone_branches(branches),
                    )
                )
                break

            branches_before = clone_branches(branches)
            shifted_branches: list[Branch] = []
            shifted_ids: list[int] = []
            for b, (act_kind, target_state) in surviving:
                assert act_kind == "shift"
                new_node = StackNode(
                    uid=next_uid,
                    state=target_state,
                    symbol=la.symbol,
                    label=la.lexeme,
                    is_terminal=True,
                    parent=b.head,
                )
                next_uid += 1
                shifted_ids.append(new_node.uid)
                shifted_branches.append(Branch(b.branch_id, new_node))

            consumed_before = pos
            pos += 1
            branches = shifted_branches
            step_num += 1
            steps.append(
                GLRStep(
                    step_index=step_num,
                    kind="parallel_shift" if len(shifted_branches) >= 2 else "shift",
                    consumed_before=consumed_before,
                    consumed_after=pos,
                    action_lookahead_index=consumed_before,
                    lookahead_symbol=stream[pos].symbol,
                    lookahead_lexeme=stream[pos].lexeme,
                    branches_before=branches_before,
                    branches_after=clone_branches(branches),
                    shifted_node_ids=shifted_ids,
                )
            )

        return steps


# ---------------------------------------------------------------------------
# Shared-Prefix Branching GSS + Parse Forest Layout Engine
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


def _deriv_depth(node: StackNode, exclude_ids: set[int]) -> int:
    children = [c for c in node.derivation_children if c.uid not in exclude_ids]
    if not children:
        return 1
    return 1 + max(_deriv_depth(c, exclude_ids) for c in children)


def _layout_private_tree(
    node: StackNode,
    base_y: float,
    metrics: LayoutMetrics,
    exclude_ids: set[int],
    coords: dict[int, tuple[float, float]],
) -> float:
    """Layout a node and its private (non-stack) derivation children in local X coordinates."""
    children = [c for c in node.derivation_children if c.uid not in exclude_ids]
    if not children:
        coords[node.uid] = (metrics.leaf_dx / 2.0, base_y)
        return metrics.leaf_dx

    cursor_x = 0.0
    child_centers: list[float] = []
    for idx, child in enumerate(children):
        if idx > 0:
            cursor_x += metrics.sibling_gap
        sub_coords: dict[int, tuple[float, float]] = {}
        w = _layout_private_tree(
            child, base_y + metrics.level_dy, metrics, exclude_ids, sub_coords
        )
        for uid, (cx, cy) in sub_coords.items():
            coords[uid] = (cx + cursor_x, cy)
        child_centers.append(coords[child.uid][0])
        cursor_x += w

    root_x = (child_centers[0] + child_centers[-1]) / 2.0
    coords[node.uid] = (root_x, base_y)
    return max(cursor_x, metrics.leaf_dx)


def layout_glr_branches(
    branches: list[Branch], metrics: LayoutMetrics
) -> dict[int, tuple[float, float]]:
    """Compute centered 2D coordinates for a single or multi-branch shared-prefix stack graph."""
    if not branches:
        return {}

    chains = [stack_chain(b.head) for b in branches]
    if all(not c for c in chains):
        return {}

    # Single active branch: crisp tidy horizontal stack + downward parse forest.
    if len(branches) == 1:
        roots = chains[0]
        stack_ids = {r.uid for r in roots}
        per_coords: list[dict[int, tuple[float, float]]] = []
        per_widths: list[float] = []
        for root in roots:
            c: dict[int, tuple[float, float]] = {}
            w = _layout_private_tree(
                root, metrics.stack_y, metrics, stack_ids - {root.uid}, c
            )
            per_coords.append(c)
            per_widths.append(w)

        offsets: list[float] = []
        cursor = 0.0
        prev_rx: float | None = None
        for idx, (root, c, w) in enumerate(zip(roots, per_coords, per_widths)):
            lrx = c[root.uid][0]
            if idx == 0:
                off = 0.0
            else:
                off_box = cursor + metrics.forest_gap
                off_sp = (prev_rx + metrics.min_stack_dx) - lrx if prev_rx is not None else 0.0
                off = max(off_box, off_sp)
            offsets.append(off)
            prev_rx = off + lrx
            cursor = off + w

        coords: dict[int, tuple[float, float]] = {}
        for c, off in zip(per_coords, offsets):
            for uid, (x, y) in c.items():
                coords[uid] = (x + off, y)

        min_x = min(x for x, _ in coords.values())
        max_x = max(x for x, _ in coords.values())
        shift_x = metrics.stage_cx - (min_x + max_x) / 2.0
        return {uid: (x + shift_x, y) for uid, (x, y) in coords.items()}

    # Multi-branch Shared-Prefix Graph-Structured Stack layout.
    m = len(branches)
    min_len = min(len(c) for c in chains)
    lcp = 0
    while lcp < min_len and len({c[lcp].uid for c in chains}) == 1:
        lcp += 1
    shared_prefix = chains[0][:lcp]

    all_stack_ids: set[int] = {n.uid for c in chains for n in c}
    suffix_sets = [{n.uid for n in c[lcp:]} for c in chains]

    # Check if an upper branch reduces nodes that are still live stack nodes on a lower branch
    # (classic Shift/Reduce fork without copying nodes).
    upper_reduces_lower = False
    for b_hi in range(m):
        for n in chains[b_hi][lcp:]:
            for ch in n.derivation_children:
                for b_lo in range(b_hi + 1, m):
                    if ch.uid in suffix_sets[b_lo]:
                        upper_reduces_lower = True

    if m == 2 and upper_reduces_lower:
        lane_ys = [182.0, 252.0]
        shared_y = 252.0
    else:
        # Symmetrical vertical lanes centered cleanly inside the stage.
        lane_gap = min(84.0, 150.0 / max(1, m - 1))
        center_y = 218.0
        start_y = center_y - (lane_gap * (m - 1)) / 2.0
        lane_ys = [start_y + i * lane_gap for i in range(m)]
        shared_y = center_y

    coords: dict[int, tuple[float, float]] = {}

    # 1. Lay out shared prefix nodes left-to-right.
    cursor_x = 0.0
    prev_rx: float | None = None
    for idx, node in enumerate(shared_prefix):
        sub_c: dict[int, tuple[float, float]] = {}
        w = _layout_private_tree(
            node, shared_y, metrics, all_stack_ids - {node.uid}, sub_c
        )
        lrx = sub_c[node.uid][0]
        if idx == 0:
            off = 0.0
        else:
            off = max(cursor_x + metrics.forest_gap, (prev_rx + metrics.min_stack_dx) - lrx)
        for uid, (x, y) in sub_c.items():
            coords[uid] = (x + off, y)
        prev_rx = off + lrx
        cursor_x = off + w

    suffix_base_x = (
        max(cursor_x + metrics.forest_gap, (prev_rx + metrics.min_stack_dx) - metrics.leaf_dx / 2.0)
        if prev_rx is not None
        else 0.0
    )

    # 2. Lay out branch suffixes from bottom lane upward so upper reduced nodes can align
    #    directly above any shared stack children on lower lanes!
    branch_order = list(range(m - 1, -1, -1))
    for b_idx in branch_order:
        suffix = chains[b_idx][lcp:]
        ly = lane_ys[b_idx]
        b_cursor = suffix_base_x
        b_prev_rx = prev_rx

        for node in suffix:
            if node.uid in coords:
                b_prev_rx = coords[node.uid][0]
                b_cursor = max(b_cursor, b_prev_rx + metrics.leaf_dx / 2.0)
                continue

            sub_c: dict[int, tuple[float, float]] = {}
            w = _layout_private_tree(
                node, ly, metrics, all_stack_ids - {node.uid}, sub_c
            )
            lrx = sub_c[node.uid][0]

            # If this node's derivation children are already placed on a lower lane,
            # align directly above their midpoint!
            placed_children = [
                coords[ch.uid][0] for ch in node.derivation_children if ch.uid in coords
            ]
            min_off = max(
                b_cursor + (metrics.forest_gap if b_cursor > suffix_base_x else 0.0),
                (b_prev_rx + metrics.min_stack_dx - lrx) if b_prev_rx is not None else 0.0,
            )
            if placed_children:
                desired_root_x = (min(placed_children) + max(placed_children)) / 2.0
                off = max(min_off, desired_root_x - lrx)
            else:
                off = min_off

            for uid, (x, y) in sub_c.items():
                if uid not in coords:
                    coords[uid] = (x + off, y)

            b_prev_rx = coords[node.uid][0]
            b_cursor = max(b_cursor, off + w)

    # Reserve a bit of extra right padding for Branch badges (B1 / B2).
    min_x = min(x for x, _ in coords.values())
    max_x = max(x for x, _ in coords.values())
    target_cx = metrics.stage_cx - 18.0
    shift_x = target_cx - (min_x + max_x) / 2.0
    return {uid: (x + shift_x, y) for uid, (x, y) in coords.items()}


def compute_metrics(steps: list[GLRStep]) -> LayoutMetrics:
    """Choose balanced node sizes and spacing so every single/forked frame fits cleanly."""
    stage_x, stage_y, stage_w, stage_h = 12.0, 88.0, 632.0, 332.0
    stack_y = 144.0

    max_depth = 1
    for step in steps:
        if len(step.branches_after) == 1:
            roots = stack_chain(step.branches_after[0].head)
            s_ids = {r.uid for r in roots}
            for r in roots:
                max_depth = max(max_depth, _deriv_depth(r, s_ids - {r.uid}))

    avail_h = (stage_y + stage_h - 32.0) - stack_y
    level_dy = 64.0 if max_depth <= 1 else min(64.0, avail_h / (max_depth - 1))
    node_radius = min(18.5, max(14.0, level_dy * 0.29))
    leaf_dx = max(44.0, node_radius * 2.9)
    sibling_gap = 10.0
    forest_gap = 18.0
    min_stack_dx = max(60.0, node_radius * 3.75)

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
        coords = layout_glr_branches(step.branches_after, probe)
        if coords:
            xs = [x for x, _ in coords.values()]
            extra = 66.0 if len(step.branches_after) >= 2 else 0.0
            max_span = max(max_span, (max(xs) - min(xs)) + 2.0 * node_radius + extra)

    usable_w = stage_w - 48.0
    if max_span > usable_w and max_span > 0:
        scale = usable_w / max_span
        node_radius = max(13.5, node_radius * max(0.78, scale))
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
# Themes & SMIL Helpers (Matched to generate.py Academic Clean Style)
# ---------------------------------------------------------------------------


THEMES: dict[str, dict[str, str]] = {
    "academic-light": {
        "canvas_bg": "#FFFFFF",
        "canvas_border": "#D0D7DE",
        "header_bg": "#FAFBFC",
        "header_border": "#E5E7EB",
        "panel_bg": "#FFFFFF",
        "panel_border": "#E5E7EB",
        "stage_bg": "#FFFFFF",
        "stage_border": "#E5E7EB",
        "text_primary": "#1F2328",
        "text_secondary": "#57606A",
        "text_muted": "#8C959F",
        "stack_rail": "#D0D7DE",
        "spine_edge": "#4B5563",
        "branch_edge": "#0F766E",
        "prune_edge": "#CF222E",
        "tree_edge": "#9CA3AF",
        "tree_edge_new": "#B45309",
        "term_fill": "#F3F7FC",
        "term_stroke": "#2B5EA7",
        "term_text": "#1A3E72",
        "nonterm_fill": "#FDF8F3",
        "nonterm_stroke": "#B45309",
        "nonterm_text": "#7C2D12",
        "handle_stroke": "#C2410C",
        "handle_box_fill": "#FDF6EE",
        "handle_box_stroke": "#DF9A57",
        "shift_bg": "#EFF5FC",
        "shift_border": "#6B9AD6",
        "shift_fg": "#1E4E8C",
        "reduce_bg": "#FDF6EE",
        "reduce_border": "#DF9A57",
        "reduce_fg": "#B45309",
        "fork_bg": "#EEF9F7",
        "fork_border": "#76C7BD",
        "fork_fg": "#0F766E",
        "prune_bg": "#FEF2F2",
        "prune_border": "#F5A3A9",
        "prune_fg": "#CF222E",
        "accept_bg": "#F0FDF4",
        "accept_border": "#7AD193",
        "accept_fg": "#1A7F37",
        "init_bg": "#F6F8FA",
        "init_border": "#D0D7DE",
        "init_fg": "#57606A",
        "tok_bg": "#FFFFFF",
        "tok_border": "#D0D7DE",
        "tok_fg": "#1F2328",
        "tok_consumed_bg": "#F6F8FA",
        "tok_consumed_border": "#E5E7EB",
        "tok_consumed_fg": "#9CA3AF",
        "tok_la_bg": "#EFF5FC",
        "tok_la_border": "#2B5EA7",
        "tok_la_fg": "#1A3E72",
        "prod_active_bg": "#FDF6EE",
        "prod_active_border": "#B45309",
        "progress_track": "#F3F4F6",
        "progress_fill": "#6B7280",
    },
    "modern-dark": {
        "canvas_bg": "#0D1117",
        "canvas_border": "#30363D",
        "header_bg": "#161B22",
        "header_border": "#21262D",
        "panel_bg": "#0D1117",
        "panel_border": "#21262D",
        "stage_bg": "#0D1117",
        "stage_border": "#21262D",
        "text_primary": "#E6EDF3",
        "text_secondary": "#8B949E",
        "text_muted": "#6E7681",
        "stack_rail": "#30363D",
        "spine_edge": "#8B949E",
        "branch_edge": "#2DD4BF",
        "prune_edge": "#F85149",
        "tree_edge": "#484F58",
        "tree_edge_new": "#F59E0B",
        "term_fill": "#132238",
        "term_stroke": "#58A6FF",
        "term_text": "#CAE3FF",
        "nonterm_fill": "#271B0E",
        "nonterm_stroke": "#E3A047",
        "nonterm_text": "#FBE3C0",
        "handle_stroke": "#F0883E",
        "handle_box_fill": "#2B180C",
        "handle_box_stroke": "#F0883E",
        "shift_bg": "#132238",
        "shift_border": "#388BFD",
        "shift_fg": "#79C0FF",
        "reduce_bg": "#2B180C",
        "reduce_border": "#D29922",
        "reduce_fg": "#F0B65E",
        "fork_bg": "#0F2928",
        "fork_border": "#2DD4BF",
        "fork_fg": "#5EEAD4",
        "prune_bg": "#311417",
        "prune_border": "#F85149",
        "prune_fg": "#FF7B72",
        "accept_bg": "#11281B",
        "accept_border": "#3FB950",
        "accept_fg": "#56D364",
        "init_bg": "#161B22",
        "init_border": "#30363D",
        "init_fg": "#8B949E",
        "tok_bg": "#161B22",
        "tok_border": "#30363D",
        "tok_fg": "#E6EDF3",
        "tok_consumed_bg": "#0D1117",
        "tok_consumed_border": "#21262D",
        "tok_consumed_fg": "#484F58",
        "tok_la_bg": "#132238",
        "tok_la_border": "#58A6FF",
        "tok_la_fg": "#79C0FF",
        "prod_active_bg": "#2B180C",
        "prod_active_border": "#D29922",
        "progress_track": "#161B22",
        "progress_fill": "#6E7681",
    },
}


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


def bezier_edge_d(x1: float, y1: float, x2: float, y2: float) -> str:
    """Smooth cubic Bezier that is a straight horizontal line when y1 == y2 and an S-curve when forked."""
    mx = (x1 + x2) / 2.0
    return (
        f"M {fmt_num(x1)} {fmt_num(y1)} "
        f"C {fmt_num(mx)} {fmt_num(y1)} {fmt_num(mx)} {fmt_num(y2)} "
        f"{fmt_num(x2)} {fmt_num(y2)}"
    )


def build_spline_animate(
    attr: str,
    times: list[float],
    values: list[str],
    splines: list[str],
    total_dur: float,
) -> str | None:
    if not values or all(v == values[0] for v in values):
        return None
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
    c_splines.append(EASE_LINEAR if c_values[-2] == c_values[-1] else splines[-1])

    kt_str = ";".join(fmt_time(t / total_dur) for t in c_times)
    val_str = ";".join(c_values)
    sp_str = ";".join(c_splines)
    return (
        f'<animate attributeName="{attr}" dur="{fmt_num(total_dur)}s" '
        f'repeatCount="indefinite" calcMode="spline" '
        f'keyTimes="{kt_str}" keySplines="{sp_str}" values="{val_str}" />'
    )


def build_discrete_visibility(start_t: float, end_t: float, total_dur: float) -> str:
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


def compute_token_cell_centers(
    num_tokens_with_eof: int, strip_x: float = 0.0, strip_w: float = 656.0
) -> tuple[list[float], float]:
    label_area = 64.0
    avail = strip_w - label_area - 18.0
    gap = 6.0 if num_tokens_with_eof > 9 else 7.0
    cell_w = min(
        46.0,
        (avail - gap * max(0, num_tokens_with_eof - 1)) / max(1, num_tokens_with_eof),
    )
    total_w = cell_w * num_tokens_with_eof + gap * max(0, num_tokens_with_eof - 1)
    start_x = strip_x + label_area + (avail - total_w) / 2.0
    centers = [
        start_x + i * (cell_w + gap) + cell_w / 2.0 for i in range(num_tokens_with_eof)
    ]
    return centers, cell_w


def has_shared_prefix(branches: list[Branch]) -> bool:
    if len(branches) < 2:
        return False
    chains = [stack_chain(b.head) for b in branches]
    if any(not c for c in chains):
        return False
    return len({c[0].uid for c in chains}) == 1


# ---------------------------------------------------------------------------
# Animated GLR SVG Renderer
# ---------------------------------------------------------------------------


def generate_glr_svg(config: dict[str, Any]) -> tuple[str, list[GLRStep], float]:
    title = config.get("title", "GLR Parsing with Shared-Prefix Branching")
    subtitle = config.get(
        "subtitle", "Non-Deterministic Fork, Parallel Shift, and Dynamic Pruning"
    )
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

    automaton = GLRAutomaton(start_symbol=start_symbol, productions=productions)
    steps = automaton.simulate(tokens)
    metrics = compute_metrics(steps)

    timing = config.get("timing", {})
    t_initial = float(timing.get("initial_pause", 1.1))
    t_shift = float(timing.get("shift_duration", 1.25))
    t_par_shift = float(timing.get("parallel_shift_duration", 1.75))
    t_reduce = float(timing.get("reduce_duration", 1.85))
    t_fork = float(timing.get("fork_duration", 2.45))
    t_prune = float(timing.get("prune_duration", 2.25))
    t_accept = float(timing.get("accept_pause", 3.4))

    stream = tokens + [Token(EOF_SYMBOL, EOF_SYMBOL)]
    tok_centers, tok_cell_w = compute_token_cell_centers(len(stream))

    # Collect global universe of all nodes, stack edges, and derivation tree edges.
    all_nodes: dict[int, StackNode] = {}
    all_stack_edges_set: set[tuple[int, int]] = set()
    all_tree_edges_set: set[tuple[int, int]] = set()
    all_branch_ids_set: set[int] = set()

    for step in steps:
        for blist in (step.branches_before, step.branches_after):
            nodes, _, s_edges, t_edges = reachable_graph(blist)
            all_nodes.update(nodes)
            all_stack_edges_set.update(s_edges)
            all_tree_edges_set.update(t_edges)
            for b in blist:
                all_branch_ids_set.add(b.branch_id)

    all_stack_edges = sorted(all_stack_edges_set)
    all_tree_edges = sorted(all_tree_edges_set)
    all_branch_ids = sorted(all_branch_ids_set)

    step_layouts = [layout_glr_branches(step.branches_after, metrics) for step in steps]

    # Keyframe tracks.
    kf_times: list[float] = []
    kf_splines: list[str] = []

    node_x: dict[int, list[float]] = {uid: [] for uid in all_nodes}
    node_y: dict[int, list[float]] = {uid: [] for uid in all_nodes}
    node_op: dict[int, list[float]] = {uid: [] for uid in all_nodes}
    node_r: dict[int, list[float]] = {uid: [] for uid in all_nodes}
    node_halo_op: dict[int, list[float]] = {uid: [] for uid in all_nodes}
    node_halo_col: dict[int, list[str]] = {uid: [] for uid in all_nodes}

    stack_edge_d: dict[tuple[int, int], list[str]] = {e: [] for e in all_stack_edges}
    stack_edge_op: dict[tuple[int, int], list[float]] = {e: [] for e in all_stack_edges}
    stack_edge_col: dict[tuple[int, int], list[str]] = {e: [] for e in all_stack_edges}

    tree_edge_xy: dict[tuple[int, int], list[tuple[float, float, float, float]]] = {
        e: [] for e in all_tree_edges
    }
    tree_edge_op: dict[tuple[int, int], list[float]] = {e: [] for e in all_tree_edges}
    tree_edge_col: dict[tuple[int, int], list[str]] = {e: [] for e in all_tree_edges}

    # Floating branch badges (B1, B2, ...) that track each active branch head during multi-branch states.
    badge_x: dict[int, list[float]] = {bid: [] for bid in all_branch_ids}
    badge_y: dict[int, list[float]] = {bid: [] for bid in all_branch_ids}
    badge_op: dict[int, list[float]] = {bid: [] for bid in all_branch_ids}
    badge_is_pruned: dict[int, list[bool]] = {bid: [] for bid in all_branch_ids}

    last_pos: dict[int, tuple[float, float]] = {
        uid: (metrics.stage_cx, metrics.stack_y) for uid in all_nodes
    }
    last_badge_pos: dict[int, tuple[float, float]] = {
        bid: (metrics.stage_cx, metrics.stack_y) for bid in all_branch_ids
    }

    def push_frame(
        t: float,
        easing: str | None,
        positions: dict[int, tuple[float, float]],
        visible_nodes: set[int],
        radius_overrides: dict[int, float] | None,
        halo_map: dict[int, tuple[float, str]] | None,
        visible_stack_edges: set[tuple[int, int]],
        edge_colors: dict[tuple[int, int], str] | None,
        visible_tree_edges: set[tuple[int, int]],
        active_tree_edges: set[tuple[int, int]],
        branch_badges: dict[int, tuple[float, float, float, bool]] | None,
    ) -> None:
        if kf_times:
            assert t > kf_times[-1], f"Non-monotonic keyframe time {t} <= {kf_times[-1]}"
            kf_splines.append(easing or EASE_LINEAR)
        kf_times.append(t)

        radius_overrides = radius_overrides or {}
        halo_map = halo_map or {}
        edge_colors = edge_colors or {}
        branch_badges = branch_badges or {}

        frame_pos: dict[int, tuple[float, float]] = {}
        for uid in all_nodes:
            if uid in positions:
                frame_pos[uid] = positions[uid]
                last_pos[uid] = positions[uid]
            else:
                frame_pos[uid] = last_pos[uid]

            x, y = frame_pos[uid]
            node_x[uid].append(x)
            node_y[uid].append(y)
            node_op[uid].append(1.0 if uid in visible_nodes else 0.0)
            node_r[uid].append(radius_overrides.get(uid, metrics.node_radius))
            if uid in halo_map:
                h_op, h_col = halo_map[uid]
                node_halo_op[uid].append(h_op)
                node_halo_col[uid].append(h_col)
            else:
                node_halo_op[uid].append(0.0)
                node_halo_col[uid].append(colors["fork_fg"])

        for pair in all_stack_edges:
            u, v = pair
            ux, uy = frame_pos[u]
            vx, vy = frame_pos[v]
            stack_edge_d[pair].append(bezier_edge_d(ux, uy, vx, vy))
            stack_edge_op[pair].append(1.0 if pair in visible_stack_edges else 0.0)
            stack_edge_col[pair].append(edge_colors.get(pair, colors["spine_edge"]))

        for pair in all_tree_edges:
            u, v = pair
            ux, uy = frame_pos[u]
            vx, vy = frame_pos[v]
            tree_edge_xy[pair].append((ux, uy, vx, vy))
            tree_edge_op[pair].append(1.0 if pair in visible_tree_edges else 0.0)
            tree_edge_col[pair].append(
                colors["tree_edge_new"]
                if pair in active_tree_edges
                else colors["tree_edge"]
            )

        for bid in all_branch_ids:
            if bid in branch_badges:
                bx, by, bop, is_pr = branch_badges[bid]
                last_badge_pos[bid] = (bx, by)
                badge_x[bid].append(bx)
                badge_y[bid].append(by)
                badge_op[bid].append(bop)
                badge_is_pruned[bid].append(is_pr)
            else:
                bx, by = last_badge_pos[bid]
                badge_x[bid].append(bx)
                badge_y[bid].append(by)
                badge_op[bid].append(0.0)
                badge_is_pruned[bid].append(False)

    def branch_edge_styles(branches: list[Branch]) -> dict[tuple[int, int], str]:
        """Tint forked suffix edges violet when multiple branches are active; keep shared prefix slate."""
        if len(branches) < 2:
            return {}
        chains = [stack_chain(b.head) for b in branches]
        min_len = min(len(c) for c in chains)
        lcp = 0
        while lcp < min_len and len({c[lcp].uid for c in chains}) == 1:
            lcp += 1
        shared_edges = {
            (chains[0][i].uid, chains[0][i + 1].uid) for i in range(max(0, lcp - 1))
        }
        _, _, all_s_edges, _ = reachable_graph(branches)
        return {
            e: colors["branch_edge"] for e in all_s_edges if e not in shared_edges
        }

    def badges_for_branches(
        branches: list[Branch],
        layout: dict[int, tuple[float, float]],
        pruned_ids: set[int] | None = None,
        show_when_single: bool = False,
    ) -> dict[int, tuple[float, float, float, bool]]:
        pruned_ids = pruned_ids or set()
        if len(branches) < 2 and not show_when_single:
            return {}
        out: dict[int, tuple[float, float, float, bool]] = {}
        for b in branches:
            if b.head is not None and b.head.uid in layout:
                hx, hy = layout[b.head.uid]
                out[b.branch_id] = (
                    hx + metrics.node_radius + 10.0,
                    hy,
                    1.0,
                    b.branch_id in pruned_ids,
                )
        return out

    # Build global timeline across all GLR steps.
    step_windows: list[tuple[float, float]] = []
    cur_t = 0.0

    # Step 0: Initial
    step_windows.append((0.0, t_initial))
    push_frame(
        t=0.0,
        easing=None,
        positions={},
        visible_nodes=set(),
        radius_overrides=None,
        halo_map=None,
        visible_stack_edges=set(),
        edge_colors=None,
        visible_tree_edges=set(),
        active_tree_edges=set(),
        branch_badges=None,
    )
    cur_t = t_initial
    push_frame(
        t=cur_t,
        easing=EASE_LINEAR,
        positions={},
        visible_nodes=set(),
        radius_overrides=None,
        halo_map=None,
        visible_stack_edges=set(),
        edge_colors=None,
        visible_tree_edges=set(),
        active_tree_edges=set(),
        branch_badges=None,
    )

    for idx in range(1, len(steps)):
        step = steps[idx]
        prev_layout = step_layouts[idx - 1]
        next_layout = step_layouts[idx]

        prev_nodes_d, _, prev_s_edges, prev_t_edges = reachable_graph(step.branches_before)
        next_nodes_d, _, next_s_edges, next_t_edges = reachable_graph(step.branches_after)
        prev_nodes = set(prev_nodes_d.keys())
        next_nodes = set(next_nodes_d.keys())

        prev_edge_cols = branch_edge_styles(step.branches_before)
        next_edge_cols = branch_edge_styles(step.branches_after)
        prev_badges = badges_for_branches(step.branches_before, prev_layout)
        next_badges = badges_for_branches(step.branches_after, next_layout)

        t0 = cur_t

        if step.kind in ("shift", "parallel_shift"):
            dur = t_par_shift if step.kind == "parallel_shift" else t_shift
            spawn_x = tok_centers[step.action_lookahead_index]
            spawn_y = 42.0

            pos_a = dict(prev_layout)
            for nid in step.shifted_node_ids:
                pos_a[nid] = (spawn_x, spawn_y)

            t_spawn = t0 + 0.04 * dur
            push_frame(
                t=t_spawn,
                easing=EASE_LINEAR,
                positions=pos_a,
                visible_nodes=prev_nodes,
                radius_overrides={
                    nid: metrics.node_radius * 0.72 for nid in step.shifted_node_ids
                },
                halo_map=None,
                visible_stack_edges=prev_s_edges,
                edge_colors=prev_edge_cols,
                visible_tree_edges=prev_t_edges,
                active_tree_edges=set(),
                branch_badges=prev_badges,
            )

            t_appear = t0 + 0.14 * dur
            push_frame(
                t=t_appear,
                easing=EASE_OUT,
                positions=pos_a,
                visible_nodes=next_nodes,
                radius_overrides={nid: metrics.node_radius for nid in step.shifted_node_ids},
                halo_map={nid: (0.85, colors["shift_fg"]) for nid in step.shifted_node_ids},
                visible_stack_edges=prev_s_edges,
                edge_colors=prev_edge_cols,
                visible_tree_edges=prev_t_edges,
                active_tree_edges=set(),
                branch_badges=prev_badges,
            )

            t_land = t0 + 0.64 * dur
            push_frame(
                t=t_land,
                easing=EASE_STD,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map={nid: (0.5, colors["shift_fg"]) for nid in step.shifted_node_ids},
                visible_stack_edges=next_s_edges,
                edge_colors=next_edge_cols,
                visible_tree_edges=next_t_edges,
                active_tree_edges=set(),
                branch_badges=next_badges,
            )

            t_settle = t0 + 0.80 * dur
            push_frame(
                t=t_settle,
                easing=EASE_OUT,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=None,
                visible_stack_edges=next_s_edges,
                edge_colors=next_edge_cols,
                visible_tree_edges=next_t_edges,
                active_tree_edges=set(),
                branch_badges=next_badges,
            )

            t_end = t0 + dur
            push_frame(
                t=t_end,
                easing=EASE_LINEAR,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=None,
                visible_stack_edges=next_s_edges,
                edge_colors=next_edge_cols,
                visible_tree_edges=next_t_edges,
                active_tree_edges=set(),
                branch_badges=next_badges,
            )
            step_windows.append((t0, t_end))
            cur_t = t_end

        elif step.kind == "fork_reduce":
            dur = t_fork
            new_tree_edges = next_t_edges - prev_t_edges
            pos_prep = dict(prev_layout)
            for rid in step.reduced_node_ids:
                # Spawn newly forked non-terminal near its target above the shared ancestor/handle.
                tx, ty = next_layout[rid]
                pos_prep[rid] = (tx, ty)

            t_prep = t0 + 0.04 * dur
            push_frame(
                t=t_prep,
                easing=EASE_LINEAR,
                positions=pos_prep,
                visible_nodes=prev_nodes,
                radius_overrides={rid: metrics.node_radius * 0.45 for rid in step.reduced_node_ids},
                halo_map=None,
                visible_stack_edges=prev_s_edges,
                edge_colors=prev_edge_cols,
                visible_tree_edges=prev_t_edges,
                active_tree_edges=set(),
                branch_badges=prev_badges,
            )

            # Highlight conflict anchor & handle before spawning forked branch.
            t_conflict = t0 + 0.24 * dur
            conflict_halos: dict[int, tuple[float, str]] = {
                hid: (0.9, colors["handle_stroke"]) for hid in step.handle_node_ids
            }
            if step.fork_anchor_id is not None:
                conflict_halos[step.fork_anchor_id] = (0.95, colors["fork_fg"])
            push_frame(
                t=t_conflict,
                easing=EASE_OUT,
                positions=pos_prep,
                visible_nodes=prev_nodes,
                radius_overrides={rid: metrics.node_radius * 0.45 for rid in step.reduced_node_ids},
                halo_map=conflict_halos,
                visible_stack_edges=prev_s_edges,
                edge_colors=prev_edge_cols,
                visible_tree_edges=prev_t_edges,
                active_tree_edges=set(),
                branch_badges=prev_badges,
            )

            # Pop new forked non-terminal to full opacity quickly while gliding into forked graph!
            t_pop = t0 + 0.36 * dur
            pos_pop: dict[int, tuple[float, float]] = {}
            frac = 0.28
            for uid in next_nodes:
                sx, sy = pos_prep.get(uid, next_layout[uid])
                ex, ey = next_layout[uid]
                pos_pop[uid] = (sx + (ex - sx) * frac, sy + (ey - sy) * frac)
            pop_halos = {
                **{rid: (0.95, colors["fork_fg"]) for rid in step.reduced_node_ids},
                **{hid: (0.55, colors["handle_stroke"]) for hid in step.handle_node_ids},
            }
            if step.fork_anchor_id is not None:
                pop_halos[step.fork_anchor_id] = (0.85, colors["fork_fg"])
            push_frame(
                t=t_pop,
                easing=EASE_OUT,
                positions=pos_pop,
                visible_nodes=next_nodes,
                radius_overrides={rid: metrics.node_radius * 0.94 for rid in step.reduced_node_ids},
                halo_map=pop_halos,
                visible_stack_edges=next_s_edges,
                edge_colors=next_edge_cols,
                visible_tree_edges=next_t_edges,
                active_tree_edges=new_tree_edges,
                branch_badges=prev_badges,
            )

            t_land = t0 + 0.72 * dur
            land_halos = {rid: (0.8, colors["fork_fg"]) for rid in step.reduced_node_ids}
            if step.fork_anchor_id is not None:
                land_halos[step.fork_anchor_id] = (0.55, colors["fork_fg"])
            push_frame(
                t=t_land,
                easing=EASE_STD,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=land_halos,
                visible_stack_edges=next_s_edges,
                edge_colors=next_edge_cols,
                visible_tree_edges=next_t_edges,
                active_tree_edges=new_tree_edges,
                branch_badges=next_badges,
            )

            t_settle = t0 + 0.86 * dur
            push_frame(
                t=t_settle,
                easing=EASE_OUT,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=None,
                visible_stack_edges=next_s_edges,
                edge_colors=next_edge_cols,
                visible_tree_edges=next_t_edges,
                active_tree_edges=set(),
                branch_badges=next_badges,
            )

            t_end = t0 + dur
            push_frame(
                t=t_end,
                easing=EASE_LINEAR,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=None,
                visible_stack_edges=next_s_edges,
                edge_colors=next_edge_cols,
                visible_tree_edges=next_t_edges,
                active_tree_edges=set(),
                branch_badges=next_badges,
            )
            step_windows.append((t0, t_end))
            cur_t = t_end

        elif step.kind == "reduce":
            dur = t_reduce
            new_tree_edges = next_t_edges - prev_t_edges
            handle_set = set(step.handle_node_ids)
            detached_s_edges = {
                (u, v) for (u, v) in prev_s_edges if u not in handle_set and v not in handle_set
            }
            pos_prep = dict(prev_layout)
            for rid in step.reduced_node_ids:
                tx, ty = next_layout[rid]
                if step.handle_node_ids:
                    hxs = [prev_layout[hid][0] for hid in step.handle_node_ids if hid in prev_layout]
                    sx = (min(hxs) + max(hxs)) / 2.0 if hxs else tx
                else:
                    sx = tx
                pos_prep[rid] = (sx, ty)

            t_prep = t0 + 0.04 * dur
            push_frame(
                t=t_prep,
                easing=EASE_LINEAR,
                positions=pos_prep,
                visible_nodes=prev_nodes,
                radius_overrides={rid: metrics.node_radius * 0.45 for rid in step.reduced_node_ids},
                halo_map=None,
                visible_stack_edges=prev_s_edges,
                edge_colors=prev_edge_cols,
                visible_tree_edges=prev_t_edges,
                active_tree_edges=set(),
                branch_badges=prev_badges,
            )

            t_detach = t0 + 0.24 * dur
            push_frame(
                t=t_detach,
                easing=EASE_OUT,
                positions=pos_prep,
                visible_nodes=prev_nodes,
                radius_overrides={rid: metrics.node_radius * 0.45 for rid in step.reduced_node_ids},
                halo_map={hid: (0.9, colors["handle_stroke"]) for hid in step.handle_node_ids},
                visible_stack_edges=detached_s_edges,
                edge_colors=prev_edge_cols,
                visible_tree_edges=prev_t_edges,
                active_tree_edges=set(),
                branch_badges=prev_badges,
            )

            t_pop = t0 + 0.35 * dur
            pos_pop = {}
            frac = 0.22
            for uid in next_nodes:
                sx, sy = pos_prep.get(uid, next_layout[uid])
                ex, ey = next_layout[uid]
                pos_pop[uid] = (sx + (ex - sx) * frac, sy + (ey - sy) * frac)
            push_frame(
                t=t_pop,
                easing=EASE_OUT,
                positions=pos_pop,
                visible_nodes=next_nodes,
                radius_overrides={rid: metrics.node_radius * 0.92 for rid in step.reduced_node_ids},
                halo_map={
                    **{rid: (0.95, colors["handle_stroke"]) for rid in step.reduced_node_ids},
                    **{hid: (0.65, colors["handle_stroke"]) for hid in step.handle_node_ids},
                },
                visible_stack_edges=next_s_edges,
                edge_colors=next_edge_cols,
                visible_tree_edges=next_t_edges,
                active_tree_edges=new_tree_edges,
                branch_badges=next_badges,
            )

            t_drop = t0 + 0.72 * dur
            push_frame(
                t=t_drop,
                easing=EASE_STD,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map={rid: (0.85, colors["handle_stroke"]) for rid in step.reduced_node_ids},
                visible_stack_edges=next_s_edges,
                edge_colors=next_edge_cols,
                visible_tree_edges=next_t_edges,
                active_tree_edges=new_tree_edges,
                branch_badges=next_badges,
            )

            t_settle = t0 + 0.86 * dur
            push_frame(
                t=t_settle,
                easing=EASE_OUT,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=None,
                visible_stack_edges=next_s_edges,
                edge_colors=next_edge_cols,
                visible_tree_edges=next_t_edges,
                active_tree_edges=set(),
                branch_badges=next_badges,
            )

            t_end = t0 + dur
            push_frame(
                t=t_end,
                easing=EASE_LINEAR,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=None,
                visible_stack_edges=next_s_edges,
                edge_colors=next_edge_cols,
                visible_tree_edges=next_t_edges,
                active_tree_edges=set(),
                branch_badges=next_badges,
            )
            step_windows.append((t0, t_end))
            cur_t = t_end

        elif step.kind == "prune":
            dur = t_prune
            pruned_b_set = set(step.pruned_branch_ids)
            pruned_n_set = set(step.pruned_node_ids)
            pruned_s_edges = prev_s_edges - next_s_edges

            # Highlight dead branch nodes & edges in crimson with PRUNED badge.
            prune_edge_cols = dict(prev_edge_cols)
            for e in pruned_s_edges:
                prune_edge_cols[e] = colors["prune_edge"]
            prune_badges = badges_for_branches(
                step.branches_before, prev_layout, pruned_ids=pruned_b_set
            )
            prune_halos = {uid: (1.0, colors["prune_fg"]) for uid in pruned_n_set}

            t_mark = t0 + 0.16 * dur
            push_frame(
                t=t_mark,
                easing=EASE_OUT,
                positions=prev_layout,
                visible_nodes=prev_nodes,
                radius_overrides=None,
                halo_map=prune_halos,
                visible_stack_edges=prev_s_edges,
                edge_colors=prune_edge_cols,
                visible_tree_edges=prev_t_edges,
                active_tree_edges=set(),
                branch_badges=prune_badges,
            )

            t_hold_mark = t0 + 0.36 * dur
            push_frame(
                t=t_hold_mark,
                easing=EASE_LINEAR,
                positions=prev_layout,
                visible_nodes=prev_nodes,
                radius_overrides=None,
                halo_map=prune_halos,
                visible_stack_edges=prev_s_edges,
                edge_colors=prune_edge_cols,
                visible_tree_edges=prev_t_edges,
                active_tree_edges=set(),
                branch_badges=prune_badges,
            )

            # Fade out pruned nodes & dead edges while keeping shared ancestors completely untouched!
            t_fade = t0 + 0.58 * dur
            push_frame(
                t=t_fade,
                easing=EASE_IN,
                positions=prev_layout,
                visible_nodes=next_nodes,
                radius_overrides={uid: metrics.node_radius * 0.65 for uid in pruned_n_set},
                halo_map=None,
                visible_stack_edges=next_s_edges,
                edge_colors=prev_edge_cols,
                visible_tree_edges=next_t_edges,
                active_tree_edges=set(),
                branch_badges=None,
            )

            # Re-center surviving branch cleanly onto the main stack rail!
            t_recenter = t0 + 0.86 * dur
            push_frame(
                t=t_recenter,
                easing=EASE_STD,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=None,
                visible_stack_edges=next_s_edges,
                edge_colors=next_edge_cols,
                visible_tree_edges=next_t_edges,
                active_tree_edges=set(),
                branch_badges=next_badges,
            )

            t_end = t0 + dur
            push_frame(
                t=t_end,
                easing=EASE_LINEAR,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=None,
                visible_stack_edges=next_s_edges,
                edge_colors=next_edge_cols,
                visible_tree_edges=next_t_edges,
                active_tree_edges=set(),
                branch_badges=next_badges,
            )
            step_windows.append((t0, t_end))
            cur_t = t_end

        elif step.kind == "accept":
            dur = t_accept
            acc_halos = {
                b.head.uid: (1.0, colors["accept_fg"])
                for b in step.branches_after
                if b.head is not None
            }

            t_glow = t0 + 0.14 * dur
            push_frame(
                t=t_glow,
                easing=EASE_OUT,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=acc_halos,
                visible_stack_edges=next_s_edges,
                edge_colors=next_edge_cols,
                visible_tree_edges=next_t_edges,
                active_tree_edges=set(),
                branch_badges=next_badges,
            )

            t_hold = t0 + 0.88 * dur
            push_frame(
                t=t_hold,
                easing=EASE_LINEAR,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=acc_halos,
                visible_stack_edges=next_s_edges,
                edge_colors=next_edge_cols,
                visible_tree_edges=next_t_edges,
                active_tree_edges=set(),
                branch_badges=next_badges,
            )

            t_end = t0 + dur
            push_frame(
                t=t_end,
                easing=EASE_IN,
                positions=next_layout,
                visible_nodes=set(),
                radius_overrides=None,
                halo_map=None,
                visible_stack_edges=set(),
                edge_colors=next_edge_cols,
                visible_tree_edges=set(),
                active_tree_edges=set(),
                branch_badges=None,
            )
            step_windows.append((t0, t_end))
            cur_t = t_end

    total_dur = cur_t

    # -----------------------------------------------------------------------
    # Assemble SVG Document
    # -----------------------------------------------------------------------

    W, H = 920, 460
    divider_x = 656
    top_h = 56
    svg_parts: list[str] = []
    svg_parts.append(
        f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {W} {H}" '
        f'width="{W}" height="{H}" role="img" '
        f'aria-label="{html.escape(title)}">'
    )

    svg_parts.append(
        f"""  <defs>
    <clipPath id="frame-clip">
      <rect x="0.5" y="0.5" width="{W - 1}" height="{H - 1}" rx="8"/>
    </clipPath>
    <style>
      .font-ui {{ font-family: -apple-system, BlinkMacSystemFont, "Segoe UI", Helvetica, Arial, sans-serif; }}
      .font-serif {{ font-family: "STIX Two Text", "Cambria Math", "Times New Roman", Georgia, serif; }}
      .font-mono {{ font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace; }}
      .label-muted {{ font-size: 10.5px; font-weight: 500; fill: {colors["text_muted"]}; }}
    </style>
  </defs>"""
    )

    # Outer frame & flat structural hairlines (no nested cards or drop shadows).
    svg_parts.append('  <g clip-path="url(#frame-clip)">')
    svg_parts.append(
        f'    <rect x="0" y="0" width="{W}" height="{H}" fill="{colors["canvas_bg"]}"/>'
    )
    svg_parts.append(
        f'    <rect x="0" y="0" width="{W}" height="{top_h}" fill="{colors["header_bg"]}"/>'
    )
    svg_parts.append(
        f'    <line x1="0" y1="{top_h}" x2="{W}" y2="{top_h}" stroke="{colors["header_border"]}" stroke-width="1"/>'
    )
    svg_parts.append(
        f'    <line x1="{divider_x}" y1="0" x2="{divider_x}" y2="{H}" stroke="{colors["header_border"]}" stroke-width="1"/>'
    )
    svg_parts.append("  </g>")

    # Top-left input stream label.
    svg_parts.append(
        '  <text x="20" y="32" class="font-ui label-muted">Input</text>'
    )

    # Stage subtle caption.
    svg_parts.append(
        '  <text x="20" y="77" class="font-ui label-muted">Shared-prefix stack &amp; parse forest</text>'
    )

    # Right Sidebar: Flat Hairline Zones.
    panel_x = divider_x
    panel_pad = 18
    panel_w = W - divider_x
    content_x = panel_x + panel_pad
    content_right = W - panel_pad

    # Zone 1: Grammar Productions.
    prod_row_h = 24 if len(productions) <= 6 else max(18, int(146 / len(productions)))
    prod_list_top = 88
    svg_parts.append(
        f'  <text x="{content_x}" y="77" class="font-ui label-muted">Grammar</text>'
    )

    # Active production highlights behind rule text.
    svg_parts.append('  <g id="prod-highlight-layer">')
    for step, (st, et) in zip(steps, step_windows):
        if step.active_productions:
            vis_anim = build_discrete_visibility(st, et, total_dur)
            bg_c = colors["fork_bg"] if step.kind == "fork_reduce" else colors["prod_active_bg"]
            bar_c = colors["fork_fg"] if step.kind == "fork_reduce" else colors["reduce_fg"]
            svg_parts.append('    <g opacity="0">')
            if vis_anim:
                svg_parts.append(f"      {vis_anim}")
            for prod in step.active_productions:
                ry = prod_list_top + (prod.index - 1) * prod_row_h
                rh = prod_row_h - 3
                svg_parts.append(
                    f'      <rect x="{content_x - 6}" y="{ry}" width="{panel_w - panel_pad * 2 + 12}" '
                    f'height="{rh}" rx="4" fill="{bg_c}"/>'
                )
                svg_parts.append(
                    f'      <rect x="{content_x - 6}" y="{ry + 3}" width="2.5" height="{rh - 6}" '
                    f'rx="1.25" fill="{bar_c}"/>'
                )
            svg_parts.append("    </g>")
    svg_parts.append("  </g>")

    for idx_p, prod in enumerate(productions):
        ry = prod_list_top + idx_p * prod_row_h
        text_y = ry + (15 if prod_row_h >= 22 else 13)
        svg_parts.append(
            f'  <text x="{content_x + 2}" y="{text_y}" class="font-mono" font-size="10.5" '
            f'fill="{colors["text_muted"]}">{prod.index}.</text>'
        )
        rule_spans = [
            f'<tspan class="font-serif" font-style="italic" font-weight="700" font-size="13.5" fill="{colors["nonterm_text"]}">{html.escape(prod.lhs)}</tspan>',
            f'<tspan class="font-ui" font-size="12" fill="{colors["text_muted"]}">\u00a0\u00a0\u2192\u00a0\u00a0</tspan>',
        ]
        for s_i, sym in enumerate(prod.rhs):
            if s_i > 0:
                rule_spans.append("<tspan>\u00a0\u00a0</tspan>")
            if sym in automaton.nonterminals:
                rule_spans.append(
                    f'<tspan class="font-serif" font-style="italic" font-weight="700" font-size="13.5" fill="{colors["nonterm_text"]}">{html.escape(sym)}</tspan>'
                )
            else:
                rule_spans.append(
                    f'<tspan class="font-mono" font-weight="600" font-size="12" fill="{colors["term_text"]}">{html.escape(sym)}</tspan>'
                )
        svg_parts.append(
            f'  <text x="{content_x + 26}" y="{text_y}">{"".join(rule_spans)}</text>'
        )

    prod_bottom = prod_list_top + len(productions) * prod_row_h
    if terminal_note:
        note_clean = terminal_note.replace("  |  ", "  \u00b7  ")
        svg_parts.append(
            f'  <text x="{content_x}" y="{prod_bottom + 14}" class="font-mono" '
            f'font-size="9.5" fill="{colors["text_muted"]}">{html.escape(note_clean)}</text>'
        )
        div1_y = prod_bottom + 26
    else:
        div1_y = prod_bottom + 10

    # Hairline divider 1 (Grammar -> Step Detail).
    svg_parts.append(
        f'  <line x1="{content_x}" y1="{div1_y}" x2="{content_right}" y2="{div1_y}" '
        f'stroke="{colors["header_border"]}" stroke-width="1"/>'
    )

    # Zone 2: Step Detail (rendered per step inside step-hud-layer).
    act_y = div1_y
    div2_y = min(358, act_y + 84)
    svg_parts.append(
        f'  <text x="{content_x}" y="{act_y + 21}" class="font-ui label-muted">Step detail</text>'
    )

    # Hairline divider 2 (Step Detail -> Legend).
    svg_parts.append(
        f'  <line x1="{content_x}" y1="{div2_y}" x2="{content_right}" y2="{div2_y}" '
        f'stroke="{colors["header_border"]}" stroke-width="1"/>'
    )

    # Zone 3: Compact 2-Column Legend (evenly balanced in remaining height).
    leg_col1 = content_x
    leg_col2 = content_x + 114
    leg_avail = (H - 18) - div2_y
    leg_step = min(25.0, max(21.0, leg_avail / 3.4))
    leg_row1 = div2_y + (leg_avail - 2.0 * leg_step) / 2.0 + 3.0
    leg_row2 = leg_row1 + leg_step
    leg_row3 = leg_row2 + leg_step

    # Terminal icon (rounded square).
    svg_parts.append(
        f'  <rect x="{leg_col1}" y="{fmt_num(leg_row1 - 9.5)}" width="13" height="13" rx="3.2" '
        f'fill="{colors["term_fill"]}" stroke="{colors["term_stroke"]}" stroke-width="1.3"/>'
    )
    svg_parts.append(
        f'  <text x="{leg_col1 + 6.5}" y="{fmt_num(leg_row1 - 0.5)}" text-anchor="middle" class="font-mono" '
        f'font-size="8" font-weight="700" fill="{colors["term_text"]}">d</text>'
    )
    svg_parts.append(
        f'  <text x="{leg_col1 + 20}" y="{fmt_num(leg_row1 + 0.5)}" class="font-ui" font-size="10.5" '
        f'fill="{colors["text_secondary"]}">Terminal</text>'
    )

    # Non-terminal icon (circle).
    svg_parts.append(
        f'  <circle cx="{leg_col2 + 6.5}" cy="{fmt_num(leg_row1 - 3)}" r="6.5" '
        f'fill="{colors["nonterm_fill"]}" stroke="{colors["nonterm_stroke"]}" stroke-width="1.3"/>'
    )
    svg_parts.append(
        f'  <text x="{leg_col2 + 6.5}" y="{fmt_num(leg_row1 - 0.2)}" text-anchor="middle" class="font-serif" '
        f'font-style="italic" font-size="8.2" font-weight="700" fill="{colors["nonterm_text"]}">A</text>'
    )
    svg_parts.append(
        f'  <text x="{leg_col2 + 20}" y="{fmt_num(leg_row1 + 0.5)}" class="font-ui" font-size="10.5" '
        f'fill="{colors["text_secondary"]}">Non-terminal</text>'
    )

    # Shared stack edge.
    svg_parts.append(
        f'  <line x1="{leg_col1}" y1="{fmt_num(leg_row2 - 3)}" x2="{leg_col1 + 14}" y2="{fmt_num(leg_row2 - 3)}" '
        f'stroke="{colors["spine_edge"]}" stroke-width="2.2" stroke-linecap="round"/>'
    )
    svg_parts.append(
        f'  <text x="{leg_col1 + 20}" y="{fmt_num(leg_row2 + 0.5)}" class="font-ui" font-size="10.5" '
        f'fill="{colors["text_secondary"]}">Shared stack</text>'
    )

    # Forked branch edge.
    svg_parts.append(
        f'  <path d="M {leg_col2} {fmt_num(leg_row2 + 0.5)} C {leg_col2 + 7} {fmt_num(leg_row2 + 0.5)} '
        f'{leg_col2 + 7} {fmt_num(leg_row2 - 6.5)} {leg_col2 + 14} {fmt_num(leg_row2 - 6.5)}" '
        f'fill="none" stroke="{colors["branch_edge"]}" stroke-width="2.2" stroke-linecap="round"/>'
    )
    svg_parts.append(
        f'  <text x="{leg_col2 + 20}" y="{fmt_num(leg_row2 + 0.5)}" class="font-ui" font-size="10.5" '
        f'fill="{colors["text_secondary"]}">Forked branch</text>'
    )

    # Derivation tree edge.
    svg_parts.append(
        f'  <line x1="{leg_col1 + 6.5}" y1="{fmt_num(leg_row3 - 8.5)}" x2="{leg_col1 + 6.5}" y2="{fmt_num(leg_row3 + 2.5)}" '
        f'stroke="{colors["tree_edge"]}" stroke-width="1.6" stroke-linecap="round"/>'
    )
    svg_parts.append(
        f'  <text x="{leg_col1 + 20}" y="{fmt_num(leg_row3 + 0.5)}" class="font-ui" font-size="10.5" '
        f'fill="{colors["text_secondary"]}">Derivation edge</text>'
    )

    # -----------------------------------------------------------------------
    # Animated Edges Layer (Shared/Forked Stack Edges + Derivation Tree Edges)
    # -----------------------------------------------------------------------
    svg_parts.append('  <g id="edges-layer">')

    # Stack edges (cubic Bezier paths — straight when horizontal, smooth S-curve when forked).
    for pair in all_stack_edges:
        ds = stack_edge_d[pair]
        ops = stack_edge_op[pair]
        cols = stack_edge_col[pair]
        anims = [
            build_spline_animate("d", kf_times, ds, kf_splines, total_dur),
            build_spline_animate("opacity", kf_times, [fmt_num(v) for v in ops], kf_splines, total_dur),
            build_spline_animate("stroke", kf_times, cols, kf_splines, total_dur),
        ]
        svg_parts.append(
            f'    <path d="{ds[0]}" fill="none" stroke="{cols[0]}" '
            f'stroke-width="2.2" stroke-linecap="round" opacity="{fmt_num(ops[0])}">'
        )
        for a in anims:
            if a:
                svg_parts.append(f"      {a}")
        svg_parts.append("    </path>")

    # Derivation tree edges.
    for pair in all_tree_edges:
        coords_list = tree_edge_xy[pair]
        ops = tree_edge_op[pair]
        cols = tree_edge_col[pair]
        x1_0, y1_0, x2_0, y2_0 = coords_list[0]
        anims = [
            build_spline_animate("x1", kf_times, [fmt_num(c[0]) for c in coords_list], kf_splines, total_dur),
            build_spline_animate("y1", kf_times, [fmt_num(c[1]) for c in coords_list], kf_splines, total_dur),
            build_spline_animate("x2", kf_times, [fmt_num(c[2]) for c in coords_list], kf_splines, total_dur),
            build_spline_animate("y2", kf_times, [fmt_num(c[3]) for c in coords_list], kf_splines, total_dur),
            build_spline_animate("opacity", kf_times, [fmt_num(v) for v in ops], kf_splines, total_dur),
            build_spline_animate("stroke", kf_times, cols, kf_splines, total_dur),
        ]
        svg_parts.append(
            f'    <line x1="{fmt_num(x1_0)}" y1="{fmt_num(y1_0)}" '
            f'x2="{fmt_num(x2_0)}" y2="{fmt_num(y2_0)}" '
            f'stroke="{cols[0]}" stroke-width="1.5" stroke-linecap="round" '
            f'opacity="{fmt_num(ops[0])}">'
        )
        for a in anims:
            if a:
                svg_parts.append(f"      {a}")
        svg_parts.append("    </line>")

    svg_parts.append("  </g>")

    # -----------------------------------------------------------------------
    # Animated Nodes Layer (Rounded squares for terminals, circles for non-terminals)
    # -----------------------------------------------------------------------
    svg_parts.append('  <g id="nodes-layer">')
    for uid, node in all_nodes.items():
        xs = node_x[uid]
        ys = node_y[uid]
        ops = node_op[uid]
        rs = node_r[uid]
        h_ops = node_halo_op[uid]
        h_cols = node_halo_col[uid]

        fill_col = colors["term_fill"] if node.is_terminal else colors["nonterm_fill"]
        stroke_col = colors["term_stroke"] if node.is_terminal else colors["nonterm_stroke"]
        text_col = colors["term_text"] if node.is_terminal else colors["nonterm_text"]

        if node.is_terminal:
            # Crisp rounded-square terminal matching the input token cells.
            hs = [r * 0.92 for r in rs]
            ring_hs = [h + 4.0 for h in hs]

            # Subtle concentric emphasis outline.
            ring_xs = [fmt_num(x - h) for x, h in zip(xs, ring_hs)]
            ring_ys = [fmt_num(y - h) for y, h in zip(ys, ring_hs)]
            ring_whs = [fmt_num(h * 2.0) for h in ring_hs]
            ring_anims = [
                build_spline_animate("x", kf_times, ring_xs, kf_splines, total_dur),
                build_spline_animate("y", kf_times, ring_ys, kf_splines, total_dur),
                build_spline_animate("width", kf_times, ring_whs, kf_splines, total_dur),
                build_spline_animate("height", kf_times, ring_whs, kf_splines, total_dur),
                build_spline_animate("opacity", kf_times, [fmt_num(v * 0.72) for v in h_ops], kf_splines, total_dur),
                build_spline_animate("stroke", kf_times, h_cols, kf_splines, total_dur),
            ]
            svg_parts.append(
                f'    <rect x="{ring_xs[0]}" y="{ring_ys[0]}" width="{ring_whs[0]}" height="{ring_whs[0]}" '
                f'rx="8.5" fill="none" stroke="{h_cols[0]}" stroke-width="1.5" opacity="0">'
            )
            for a in ring_anims:
                if a:
                    svg_parts.append(f"      {a}")
            svg_parts.append("    </rect>")

            # Main terminal node.
            sq_xs = [fmt_num(x - h) for x, h in zip(xs, hs)]
            sq_ys = [fmt_num(y - h) for y, h in zip(ys, hs)]
            sq_whs = [fmt_num(h * 2.0) for h in hs]
            sq_anims = [
                build_spline_animate("x", kf_times, sq_xs, kf_splines, total_dur),
                build_spline_animate("y", kf_times, sq_ys, kf_splines, total_dur),
                build_spline_animate("width", kf_times, sq_whs, kf_splines, total_dur),
                build_spline_animate("height", kf_times, sq_whs, kf_splines, total_dur),
                build_spline_animate("opacity", kf_times, [fmt_num(v) for v in ops], kf_splines, total_dur),
            ]
            svg_parts.append(
                f'    <rect x="{sq_xs[0]}" y="{sq_ys[0]}" width="{sq_whs[0]}" height="{sq_whs[0]}" '
                f'rx="5.5" fill="{fill_col}" stroke="{stroke_col}" stroke-width="1.6" opacity="{fmt_num(ops[0])}">'
            )
            for a in sq_anims:
                if a:
                    svg_parts.append(f"      {a}")
            svg_parts.append("    </rect>")
        else:
            # Crisp concentric emphasis ring for non-terminal.
            halo_rs = [r + 4.2 for r in rs]
            halo_anims = [
                build_spline_animate("cx", kf_times, [fmt_num(v) for v in xs], kf_splines, total_dur),
                build_spline_animate("cy", kf_times, [fmt_num(v) for v in ys], kf_splines, total_dur),
                build_spline_animate("r", kf_times, [fmt_num(v) for v in halo_rs], kf_splines, total_dur),
                build_spline_animate("opacity", kf_times, [fmt_num(v * 0.72) for v in h_ops], kf_splines, total_dur),
                build_spline_animate("stroke", kf_times, h_cols, kf_splines, total_dur),
            ]
            svg_parts.append(
                f'    <circle cx="{fmt_num(xs[0])}" cy="{fmt_num(ys[0])}" r="{fmt_num(halo_rs[0])}" '
                f'fill="none" stroke="{h_cols[0]}" stroke-width="1.5" opacity="0">'
            )
            for a in halo_anims:
                if a:
                    svg_parts.append(f"      {a}")
            svg_parts.append("    </circle>")

            # Main circle.
            circ_anims = [
                build_spline_animate("cx", kf_times, [fmt_num(v) for v in xs], kf_splines, total_dur),
                build_spline_animate("cy", kf_times, [fmt_num(v) for v in ys], kf_splines, total_dur),
                build_spline_animate("r", kf_times, [fmt_num(v) for v in rs], kf_splines, total_dur),
                build_spline_animate("opacity", kf_times, [fmt_num(v) for v in ops], kf_splines, total_dur),
            ]
            svg_parts.append(
                f'    <circle cx="{fmt_num(xs[0])}" cy="{fmt_num(ys[0])}" r="{fmt_num(rs[0])}" '
                f'fill="{fill_col}" stroke="{stroke_col}" stroke-width="1.6" opacity="{fmt_num(ops[0])}">'
            )
            for a in circ_anims:
                if a:
                    svg_parts.append(f"      {a}")
            svg_parts.append("    </circle>")

        # Symbol text.
        font_cls = "font-mono" if node.is_terminal else "font-serif"
        font_style = "" if node.is_terminal else ' font-style="italic"'
        label_len = len(node.label)
        base_fs = metrics.node_radius * (0.78 if node.is_terminal else 0.90)
        if label_len >= 3:
            base_fs *= 0.68
        elif label_len == 2:
            base_fs *= 0.80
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
    # Branch Tags Layer (B1 / B2 / pruned beside active branch heads)
    # -----------------------------------------------------------------------
    svg_parts.append('  <g id="branch-badges-layer">')
    for bid in all_branch_ids:
        bxs = badge_x[bid]
        bys = badge_y[bid]
        bops = badge_op[bid]
        bprs = badge_is_pruned[bid]

        # Normal active tag ("B1", "B2").
        act_ops = [op if not pr else 0.0 for op, pr in zip(bops, bprs)]
        if any(v > 0 for v in act_ops):
            bw, bh = 26.0, 18.0
            rx_vals = [fmt_num(x) for x in bxs]
            ry_vals = [fmt_num(y - bh / 2.0) for y in bys]
            tx_vals = [fmt_num(x + bw / 2.0) for x in bxs]
            ty_vals = [fmt_num(y + 3.4) for y in bys]
            op_vals = [fmt_num(v) for v in act_ops]

            svg_parts.append(
                f'    <rect x="{rx_vals[0]}" y="{ry_vals[0]}" width="{fmt_num(bw)}" '
                f'height="{fmt_num(bh)}" rx="3.5" fill="{colors["fork_bg"]}" '
                f'stroke="{colors["fork_border"]}" stroke-width="1" opacity="{op_vals[0]}">'
            )
            for attr, vals in (("x", rx_vals), ("y", ry_vals), ("opacity", op_vals)):
                a = build_spline_animate(attr, kf_times, vals, kf_splines, total_dur)
                if a:
                    svg_parts.append(f"      {a}")
            svg_parts.append("    </rect>")

            svg_parts.append(
                f'    <text x="{tx_vals[0]}" y="{ty_vals[0]}" text-anchor="middle" '
                f'class="font-mono" font-size="9.8" font-weight="700" '
                f'fill="{colors["fork_fg"]}" opacity="{op_vals[0]}">B{bid}'
            )
            for attr, vals in (("x", tx_vals), ("y", ty_vals), ("opacity", op_vals)):
                a = build_spline_animate(attr, kf_times, vals, kf_splines, total_dur)
                if a:
                    svg_parts.append(f"      {a}")
            svg_parts.append("    </text>")

        # Pruned tag ("pruned") when this branch fails on NoAction.
        pr_ops = [op if pr else 0.0 for op, pr in zip(bops, bprs)]
        if any(v > 0 for v in pr_ops):
            bw, bh = 48.0, 18.0
            rx_vals = [fmt_num(x) for x in bxs]
            ry_vals = [fmt_num(y - bh / 2.0) for y in bys]
            tx_vals = [fmt_num(x + bw / 2.0) for x in bxs]
            ty_vals = [fmt_num(y + 3.4) for y in bys]
            op_vals = [fmt_num(v) for v in pr_ops]

            svg_parts.append(
                f'    <rect x="{rx_vals[0]}" y="{ry_vals[0]}" width="{fmt_num(bw)}" '
                f'height="{fmt_num(bh)}" rx="3.5" fill="{colors["prune_bg"]}" '
                f'stroke="{colors["prune_border"]}" stroke-width="1" opacity="{op_vals[0]}">'
            )
            for attr, vals in (("x", rx_vals), ("y", ry_vals), ("opacity", op_vals)):
                a = build_spline_animate(attr, kf_times, vals, kf_splines, total_dur)
                if a:
                    svg_parts.append(f"      {a}")
            svg_parts.append("    </rect>")

            svg_parts.append(
                f'    <text x="{tx_vals[0]}" y="{ty_vals[0]}" text-anchor="middle" '
                f'class="font-mono" font-size="9.5" font-weight="600" '
                f'fill="{colors["prune_fg"]}" opacity="{op_vals[0]}">pruned'
            )
            for attr, vals in (("x", tx_vals), ("y", ty_vals), ("opacity", op_vals)):
                a = build_spline_animate(attr, kf_times, vals, kf_splines, total_dur)
                if a:
                    svg_parts.append(f"      {a}")
            svg_parts.append("    </text>")

    svg_parts.append("  </g>")

    # -----------------------------------------------------------------------
    # Discrete Per-Step HUD Layer
    # -----------------------------------------------------------------------
    total_steps = len(steps) - 1
    svg_parts.append('  <g id="step-hud-layer">')

    for step, (st, et) in zip(steps, step_windows):
        vis_anim = build_discrete_visibility(st, et, total_dur)
        init_op = "1" if st == 0.0 else "0"
        svg_parts.append(f'    <g opacity="{init_op}">')
        if vis_anim:
            svg_parts.append(f"      {vis_anim}")

        # 1. Top-Right Status Indicator & Step Counter (crisp dot + label, no giant pill).
        if step.kind == "initial":
            status_fg = colors["init_fg"]
            status_text = "Initial"
        elif step.kind == "shift":
            status_fg = colors["shift_fg"]
            shifted_lex = stream[step.action_lookahead_index].lexeme
            status_text = f"Shift '{shifted_lex}'"
        elif step.kind == "parallel_shift":
            status_fg = colors["shift_fg"]
            shifted_lex = stream[step.action_lookahead_index].lexeme
            status_text = f"Parallel shift '{shifted_lex}'"
        elif step.kind == "fork_reduce":
            status_fg = colors["fork_fg"]
            short_ck = "S/R" if step.conflict_kind == "Shift/Reduce" else "R/R"
            status_text = f"Fork \u00b7 {short_ck} conflict"
        elif step.kind == "reduce":
            status_fg = colors["reduce_fg"]
            p0 = step.active_productions[0]
            status_text = f"Reduce {p0.format_rule()}"
        elif step.kind == "prune":
            status_fg = colors["prune_fg"]
            b_names = ", ".join(f"B{b}" for b in step.pruned_branch_ids)
            status_text = f"Prune {b_names}"
        else:
            status_fg = colors["accept_fg"]
            n_acc = len(step.branches_after)
            status_text = f"Accept ({n_acc})" if n_acc > 1 else "Accept"

        step_label = f"{step.step_index:02d}/{total_steps:02d}"
        svg_parts.append(
            f'      <circle cx="{content_x + 4}" cy="28" r="3.5" fill="{status_fg}"/>'
        )
        svg_parts.append(
            f'      <text x="{content_x + 14}" y="32" class="font-ui" font-size="12" '
            f'font-weight="600" fill="{colors["text_primary"]}">{html.escape(status_text)}</text>'
        )
        svg_parts.append(
            f'      <text x="{content_right}" y="32" text-anchor="end" class="font-mono" '
            f'font-size="11" fill="{colors["text_muted"]}">{step_label}</text>'
        )

        # Stage top-right active branch readout.
        n_active = len(step.branches_after)
        shared_now = has_shared_prefix(step.branches_after)
        if step.kind == "prune":
            unit = "branch" if n_active == 1 else "branches"
            b_stat = f"{len(step.branches_before)} \u2192 {n_active} {unit}"
            b_stat_col = colors["prune_fg"]
        elif n_active >= 2:
            b_stat = (
                f"{n_active} branches \u00b7 shared prefix"
                if shared_now
                else f"{n_active} branches"
            )
            b_stat_col = colors["fork_fg"]
        else:
            b_stat = "1 branch"
            b_stat_col = colors["text_muted"]
        svg_parts.append(
            f'      <text x="{divider_x - 20}" y="77" text-anchor="end" class="font-mono" '
            f'font-size="10" fill="{b_stat_col}">{html.escape(b_stat)}</text>'
        )

        # 2. Input Buffer Tokens + Lookahead Caret.
        active_tok_idx = step.action_lookahead_index
        consumed_cutoff = (
            step.consumed_before
            if step.kind in ("shift", "parallel_shift")
            else step.consumed_after
        )

        for t_i, tok in enumerate(stream):
            cx = tok_centers[t_i]
            bx = cx - tok_cell_w / 2.0
            by = 13.0
            bh = 26.0
            if t_i < consumed_cutoff:
                c_bg, c_bd, c_fg, sw = (
                    colors["tok_consumed_bg"],
                    colors["tok_consumed_border"],
                    colors["tok_consumed_fg"],
                    "1",
                )
            elif t_i == active_tok_idx:
                if step.kind == "accept":
                    c_bg, c_bd, c_fg = colors["accept_bg"], colors["accept_fg"], colors["accept_fg"]
                elif step.kind == "prune":
                    c_bg, c_bd, c_fg = colors["prune_bg"], colors["prune_fg"], colors["prune_fg"]
                elif step.kind == "fork_reduce":
                    c_bg, c_bd, c_fg = colors["fork_bg"], colors["fork_fg"], colors["fork_fg"]
                elif step.kind == "reduce":
                    c_bg, c_bd, c_fg = colors["reduce_bg"], colors["reduce_fg"], colors["reduce_fg"]
                else:
                    c_bg, c_bd, c_fg = colors["tok_la_bg"], colors["tok_la_border"], colors["tok_la_fg"]
                sw = "1.5"
            else:
                c_bg, c_bd, c_fg, sw = (
                    colors["tok_bg"],
                    colors["tok_border"],
                    colors["tok_fg"],
                    "1",
                )

            svg_parts.append(
                f'      <rect x="{fmt_num(bx)}" y="{fmt_num(by)}" width="{fmt_num(tok_cell_w)}" '
                f'height="{fmt_num(bh)}" rx="4.5" fill="{c_bg}" stroke="{c_bd}" stroke-width="{sw}"/>'
            )
            svg_parts.append(
                f'      <text x="{fmt_num(cx)}" y="{fmt_num(by + 17.3)}" text-anchor="middle" '
                f'class="font-mono" font-size="12.5" font-weight="600" fill="{c_fg}">'
                f'{html.escape(tok.lexeme)}</text>'
            )

        la_cx = tok_centers[active_tok_idx]
        if step.kind == "accept":
            la_color = colors["accept_fg"]
        elif step.kind == "prune":
            la_color = colors["prune_fg"]
        elif step.kind == "fork_reduce":
            la_color = colors["fork_fg"]
        elif step.kind == "reduce":
            la_color = colors["reduce_fg"]
        else:
            la_color = colors["shift_fg"]

        svg_parts.append(
            f'      <polygon points="{fmt_num(la_cx)},42.5 {fmt_num(la_cx - 3.8)},47.5 {fmt_num(la_cx + 3.8)},47.5" '
            f'fill="{la_color}"/>'
        )

        # 3. Concise Transition Note (non-redundant with top status bar).
        if step.kind == "initial":
            d_lines = [
                "Single branch B1, empty stack.",
                f"Lookahead: '{stream[0].lexeme}'",
            ]
        elif step.kind == "shift":
            st_tok = stream[step.action_lookahead_index]
            sym_note = f" ({st_tok.symbol})" if st_tok.symbol != st_tok.lexeme else ""
            d_lines = [
                f"Push terminal '{st_tok.lexeme}'{sym_note} onto stack.",
                f"Next lookahead: '{step.lookahead_lexeme}'",
            ]
        elif step.kind == "parallel_shift":
            st_tok = stream[step.action_lookahead_index]
            n_b = len(step.branches_after)
            b_word = "Both branches" if n_b == 2 else f"All {n_b} branches"
            d_lines = [
                f"{b_word} shift '{st_tok.lexeme}' in lockstep.",
                f"Next lookahead: '{step.lookahead_lexeme}'",
            ]
        elif step.kind == "fork_reduce":
            p_str = ", ".join(p.format_rule() for p in step.active_productions)
            b_red = f"B{step.branches_after[0].branch_id}"
            b_sh = f"B{step.branches_after[-1].branch_id}"
            if step.conflict_kind == "Shift/Reduce":
                suffix_note = " (shared prefix)." if shared_now else " in parallel."
                d_lines = [
                    f"Fork on '{step.lookahead_lexeme}': {b_red} reduces {p_str},",
                    f"{b_sh} shifts '{step.lookahead_lexeme}'{suffix_note}",
                ]
            else:
                d_lines = [
                    f"Fork on '{step.lookahead_lexeme}': {p_str}.",
                    "Branches share common prefix." if shared_now else "Branches explore in parallel.",
                ]
        elif step.kind == "reduce":
            p0 = step.active_productions[0]
            arity = len(p0.rhs)
            sym_word = "symbol" if arity == 1 else "symbols"
            d_lines = [
                f"Pop {arity} {sym_word}, push {p0.lhs}.",
                f"Lookahead stays '{step.lookahead_lexeme}'",
            ]
        elif step.kind == "prune":
            b_names = ", ".join(f"B{b}" for b in step.pruned_branch_ids)
            exp_str = ", ".join(f"'{s}'" for s in step.pruned_expected[:3])
            kept_note = (
                f"Drop {b_names} suffix; shared prefix stays."
                if has_shared_prefix(step.branches_before)
                else f"Discard {b_names}; survivor continues."
            )
            d_lines = [
                f"NoAction on '{step.lookahead_lexeme}' ({b_names} expects {exp_str}).",
                kept_note,
            ]
        else:
            n_acc = len(step.branches_after)
            d_lines = [
                f"Start symbol {start_symbol} reduced at '$'.",
                "Parse tree complete." if n_acc == 1 else f"{n_acc} valid parse trees completed.",
            ]

        for l_i, line_txt in enumerate(d_lines):
            weight = "500" if l_i == 0 else "400"
            col = colors["text_primary"] if l_i == 0 else colors["text_secondary"]
            svg_parts.append(
                f'      <text x="{content_x}" y="{act_y + 43 + l_i * 19}" class="font-ui" font-size="11.2" '
                f'font-weight="{weight}" fill="{col}">{html.escape(line_txt)}</text>'
            )

        # Bottom-left symbolic stack summary.
        def fmt_branch_stack(b: Branch) -> str:
            syms = [n.label for n in stack_chain(b.head)]
            return "[ " + " ".join(syms) + " ]" if syms else "[ \u03b5 ]"

        if len(step.branches_after) == 1:
            b_after = step.branches_after[0]
            if step.kind == "reduce" and len(step.branches_before) == 1:
                summary = f"{fmt_branch_stack(step.branches_before[0])}  \u21d2  {fmt_branch_stack(b_after)}"
            elif step.kind == "shift" and len(step.branches_before) == 1:
                summary = f"{fmt_branch_stack(step.branches_before[0])}  \u2192  {fmt_branch_stack(b_after)}"
            else:
                summary = fmt_branch_stack(b_after)
            svg_parts.append(
                f'      <text x="20" y="{H - 18}" '
                f'class="font-mono" font-size="10.5" fill="{colors["text_muted"]}">{html.escape(summary)}</text>'
            )
        else:
            parts = [
                f"B{b.branch_id} {fmt_branch_stack(b)}"
                for b in step.branches_after[:3]
            ]
            summary = "   \u00b7   ".join(parts)
            fs = "9.6" if len(summary) > 54 else "10.2"
            svg_parts.append(
                f'      <text x="20" y="{H - 18}" '
                f'class="font-mono" font-size="{fs}" fill="{colors["fork_fg"]}">{html.escape(summary)}</text>'
            )

        svg_parts.append("    </g>")

    svg_parts.append("  </g>")

    # Ultra-thin flush bottom progress hairline.
    svg_parts.append('  <g id="progress-bar" clip-path="url(#frame-clip)">')
    svg_parts.append(
        f'    <rect x="0" y="{H - 3}" width="{W}" height="3" fill="{colors["progress_track"]}"/>'
    )
    svg_parts.append(
        f'    <rect x="0" y="{H - 3}" width="0" height="3" fill="{colors["progress_fill"]}">'
    )
    svg_parts.append(
        f'      <animate attributeName="width" from="0" to="{W}" '
        f'dur="{fmt_num(total_dur)}s" repeatCount="indefinite" />'
    )
    svg_parts.append("    </rect>")
    svg_parts.append("  </g>")

    # Crisp outer border drawn last so inner hairlines and progress bar stay neatly framed.
    svg_parts.append(
        f'  <rect x="0.5" y="0.5" width="{W - 1}" height="{H - 1}" rx="8" '
        f'fill="none" stroke="{colors["canvas_border"]}" stroke-width="1"/>'
    )

    svg_parts.append("</svg>\n")
    return "\n".join(svg_parts), steps, total_dur


def main() -> None:
    parser = argparse.ArgumentParser(
        description="Generate a GitHub-README-compatible animated SVG of GLR shared-prefix branching parsing."
    )
    parser.add_argument(
        "--config",
        type=Path,
        default=Path(__file__).parent / "examples" / "glr_arithmetic_pruning.json",
        help="Path to JSON grammar & token configuration file.",
    )
    parser.add_argument(
        "--output",
        type=Path,
        default=Path("images/glr_branching.svg"),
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
        help="Print the computed GLR branching trace to stdout.",
    )
    args = parser.parse_args()

    config = json.loads(args.config.read_text(encoding="utf-8"))
    if args.theme is not None:
        config["theme"] = args.theme

    svg_text, steps, total_dur = generate_glr_svg(config)
    args.output.parent.mkdir(parents=True, exist_ok=True)
    args.output.write_text(svg_text, encoding="utf-8")

    if args.print_trace:
        print(
            f"Generated {args.output} ({len(svg_text):,} bytes, {total_dur:.2f}s loop, {len(steps) - 1} transitions):"
        )
        for s in steps:
            b_desc = " | ".join(
                f"B{b.branch_id}:{[n.label for n in stack_chain(b.head)]}"
                for b in s.branches_after
            )
            extra = ""
            if s.active_productions:
                extra = " rules=" + ",".join(p.format_rule() for p in s.active_productions)
            if s.pruned_branch_ids:
                extra += f" pruned={s.pruned_branch_ids} expected={s.pruned_expected}"
            print(f"  [{s.step_index:02d}] {s.kind:14s} | la={s.lookahead_lexeme:2s} | {b_desc}{extra}")


if __name__ == "__main__":
    main()
