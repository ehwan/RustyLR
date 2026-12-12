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
        lane_ys = [194.0, 262.0]
        shared_y = 262.0
    else:
        # Symmetrical vertical lanes centered cleanly inside the stage.
        lane_gap = min(98.0, 175.0 / max(1, m - 1))
        center_y = 232.0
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
    stage_x, stage_y, stage_w, stage_h = 24.0, 142.0, 664.0, 376.0
    stack_y = 194.0

    max_depth = 1
    for step in steps:
        if len(step.branches_after) == 1:
            roots = stack_chain(step.branches_after[0].head)
            s_ids = {r.uid for r in roots}
            for r in roots:
                max_depth = max(max_depth, _deriv_depth(r, s_ids - {r.uid}))

    avail_h = (stage_y + stage_h - 60.0) - stack_y
    level_dy = 66.0 if max_depth <= 1 else min(66.0, avail_h / (max_depth - 1))
    node_radius = min(19.5, max(14.0, level_dy * 0.30))
    leaf_dx = max(46.0, node_radius * 2.95)
    sibling_gap = 10.0
    forest_gap = 18.0
    min_stack_dx = max(62.0, node_radius * 3.85)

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
            extra = 68.0 if len(step.branches_after) >= 2 else 0.0
            max_span = max(max_span, (max(xs) - min(xs)) + 2.0 * node_radius + extra)

    usable_w = stage_w - 58.0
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
        "canvas_bg": "#FAFBFD",
        "canvas_border": "#CBD5E1",
        "header_bg": "#FFFFFF",
        "header_border": "#E2E8F0",
        "panel_bg": "#FFFFFF",
        "panel_border": "#E2E8F0",
        "stage_bg": "#FFFFFF",
        "stage_border": "#E2E8F0",
        "text_primary": "#0F172A",
        "text_secondary": "#475569",
        "text_muted": "#94A3B8",
        "stack_rail": "#CBD5E1",
        "spine_edge": "#475569",
        "branch_edge": "#6D28D9",
        "prune_edge": "#DC2626",
        "tree_edge": "#64748B",
        "tree_edge_new": "#C2410C",
        "term_fill": "#EFF6FF",
        "term_stroke": "#1D4ED8",
        "term_text": "#1E3A8A",
        "nonterm_fill": "#FFFBEB",
        "nonterm_stroke": "#B45309",
        "nonterm_text": "#78350F",
        "handle_stroke": "#EA580C",
        "handle_box_fill": "#FFF7ED",
        "handle_box_stroke": "#FB923C",
        "shift_bg": "#EFF6FF",
        "shift_border": "#93C5FD",
        "shift_fg": "#1D4ED8",
        "reduce_bg": "#FFF7ED",
        "reduce_border": "#FDBA74",
        "reduce_fg": "#C2410C",
        "fork_bg": "#F5F3FF",
        "fork_border": "#C4B5FD",
        "fork_fg": "#6D28D9",
        "prune_bg": "#FEF2F2",
        "prune_border": "#FCA5A5",
        "prune_fg": "#DC2626",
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
        "progress_fill": "#6D28D9",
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
        "text_primary": "#F8FAFC",
        "text_secondary": "#CBD5E1",
        "text_muted": "#64748B",
        "stack_rail": "#334155",
        "spine_edge": "#94A3B8",
        "branch_edge": "#A78BFA",
        "prune_edge": "#F87171",
        "tree_edge": "#64748B",
        "tree_edge_new": "#FB923C",
        "term_fill": "#172554",
        "term_stroke": "#60A5FA",
        "term_text": "#DBEAFE",
        "nonterm_fill": "#451A03",
        "nonterm_stroke": "#FBBF24",
        "nonterm_text": "#FEF3C7",
        "handle_stroke": "#FB923C",
        "handle_box_fill": "#431407",
        "handle_box_stroke": "#F97316",
        "shift_bg": "#172554",
        "shift_border": "#3B82F6",
        "shift_fg": "#93C5FD",
        "reduce_bg": "#431407",
        "reduce_border": "#F97316",
        "reduce_fg": "#FDBA74",
        "fork_bg": "#2E1065",
        "fork_border": "#8B5CF6",
        "fork_fg": "#C4B5FD",
        "prune_bg": "#450A0A",
        "prune_border": "#EF4444",
        "prune_fg": "#FCA5A5",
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
        "progress_fill": "#A78BFA",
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
    num_tokens_with_eof: int, strip_x: float = 24.0, strip_w: float = 664.0
) -> tuple[list[float], float]:
    label_area = 132.0
    avail = strip_w - label_area - 20.0
    gap = 8.0
    cell_w = min(
        54.0,
        (avail - gap * max(0, num_tokens_with_eof - 1)) / max(1, num_tokens_with_eof),
    )
    total_w = cell_w * num_tokens_with_eof + gap * max(0, num_tokens_with_eof - 1)
    start_x = strip_x + label_area + (avail - total_w) / 2.0
    centers = [
        start_x + i * (cell_w + gap) + cell_w / 2.0 for i in range(num_tokens_with_eof)
    ]
    return centers, cell_w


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
            spawn_y = 128.0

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

    W, H = 980, 558
    svg_parts: list[str] = []
    svg_parts.append(
        f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {W} {H}" '
        f'width="{W}" height="{H}" role="img" '
        f'aria-label="{html.escape(title)} animation">'
    )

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

    # Outer canvas frame.
    svg_parts.append(
        f'  <rect x="1" y="1" width="{W - 2}" height="{H - 2}" rx="12" '
        f'fill="{colors["canvas_bg"]}" stroke="{colors["canvas_border"]}" stroke-width="1.2"/>'
    )

    # Header bar.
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

    # Input Buffer container.
    svg_parts.append(
        f'  <rect x="24" y="68" width="664" height="62" rx="8" '
        f'fill="{colors["panel_bg"]}" stroke="{colors["panel_border"]}" stroke-width="1" filter="url(#card-shadow)"/>'
    )
    svg_parts.append('  <text x="38" y="96" class="font-ui section-cap">INPUT BUFFER</text>')
    svg_parts.append(
        f'  <text x="38" y="112" class="font-ui" font-size="10.5" fill="{colors["text_secondary"]}">Lookahead stream</text>'
    )

    # Main Stage container.
    svg_parts.append(
        f'  <rect x="{fmt_num(metrics.stage_x)}" y="{fmt_num(metrics.stage_y)}" '
        f'width="{fmt_num(metrics.stage_w)}" height="{fmt_num(metrics.stage_h)}" rx="8" '
        f'fill="{colors["stage_bg"]}" stroke="{colors["stage_border"]}" stroke-width="1" filter="url(#card-shadow)"/>'
    )
    svg_parts.append(
        f'  <text x="{fmt_num(metrics.stage_x + 14)}" y="{fmt_num(metrics.stage_y + 20)}" '
        f'class="font-ui section-cap">SHARED-PREFIX PARSING STACK &amp; DERIVATION GRAPH</text>'
    )

    # Right Sidebar Panels.
    panel_x, panel_w = 704, 252
    prod_row_h = 22 if len(productions) >= 6 else 26
    prod_list_top = 96
    prod_card_h = max(154, 38 + len(productions) * prod_row_h + (22 if terminal_note else 6))
    prod_card_h = min(prod_card_h, 218)

    svg_parts.append(
        f'  <rect x="{panel_x}" y="68" width="{panel_w}" height="{prod_card_h}" rx="8" '
        f'fill="{colors["panel_bg"]}" stroke="{colors["panel_border"]}" stroke-width="1" filter="url(#card-shadow)"/>'
    )
    svg_parts.append(
        f'  <text x="{panel_x + 14}" y="87" class="font-ui section-cap">GRAMMAR PRODUCTIONS</text>'
    )

    # Active production highlights behind rule text.
    svg_parts.append('  <g id="prod-highlight-layer">')
    for step, (st, et) in zip(steps, step_windows):
        if step.active_productions:
            vis_anim = build_discrete_visibility(st, et, total_dur)
            bg_c = colors["fork_bg"] if step.kind == "fork_reduce" else colors["prod_active_bg"]
            bd_c = colors["fork_border"] if step.kind == "fork_reduce" else colors["prod_active_border"]
            bar_c = colors["fork_fg"] if step.kind == "fork_reduce" else colors["reduce_fg"]
            svg_parts.append('    <g opacity="0">')
            if vis_anim:
                svg_parts.append(f"      {vis_anim}")
            for prod in step.active_productions:
                ry = prod_list_top + (prod.index - 1) * prod_row_h
                rh = prod_row_h - 2
                svg_parts.append(
                    f'      <rect x="{panel_x + 10}" y="{ry - 1}" width="{panel_w - 20}" height="{rh}" rx="5" '
                    f'fill="{bg_c}" stroke="{bd_c}" stroke-width="1.2"/>'
                )
                svg_parts.append(
                    f'      <rect x="{panel_x + 10}" y="{ry + 2}" width="3.5" height="{rh - 6}" rx="1.5" '
                    f'fill="{bar_c}"/>'
                )
            svg_parts.append("    </g>")
    svg_parts.append("  </g>")

    for idx_p, prod in enumerate(productions):
        ry = prod_list_top + idx_p * prod_row_h
        text_y = ry + (14 if prod_row_h <= 22 else 16)
        svg_parts.append(
            f'  <text x="{panel_x + 18}" y="{text_y}" class="font-mono" font-size="11" '
            f'fill="{colors["text_muted"]}">({prod.index})</text>'
        )
        rule_spans = [
            f'<tspan class="font-serif" font-style="italic" font-weight="700" font-size="13.5" fill="{colors["nonterm_text"]}">{html.escape(prod.lhs)}</tspan>',
            f'<tspan class="font-ui" font-size="12.5" fill="{colors["text_secondary"]}">\u00a0\u00a0\u2192\u00a0\u00a0</tspan>',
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
                    f'<tspan class="font-mono" font-weight="700" font-size="12" fill="{colors["term_text"]}">{html.escape(sym)}</tspan>'
                )
        svg_parts.append(
            f'  <text x="{panel_x + 46}" y="{text_y}">{"".join(rule_spans)}</text>'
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

    # Card 2: Transition Detail.
    act_y = 68 + prod_card_h + 10
    act_h = 114
    svg_parts.append(
        f'  <rect x="{panel_x}" y="{act_y}" width="{panel_w}" height="{act_h}" rx="8" '
        f'fill="{colors["panel_bg"]}" stroke="{colors["panel_border"]}" stroke-width="1" filter="url(#card-shadow)"/>'
    )
    svg_parts.append(
        f'  <text x="{panel_x + 14}" y="{act_y + 19}" class="font-ui section-cap">TRANSITION DETAIL</text>'
    )

    # Card 3: Notation Legend.
    leg_y = act_y + act_h + 10
    leg_h = 518 - leg_y
    svg_parts.append(
        f'  <rect x="{panel_x}" y="{leg_y}" width="{panel_w}" height="{leg_h}" rx="8" '
        f'fill="{colors["panel_bg"]}" stroke="{colors["panel_border"]}" stroke-width="1" filter="url(#card-shadow)"/>'
    )
    svg_parts.append(
        f'  <text x="{panel_x + 14}" y="{leg_y + 19}" class="font-ui section-cap">NOTATION</text>'
    )

    row_step = min(22.0, (leg_h - 32.0) / 5.0)
    legend_rows = [
        ("term", "Terminal symbol (token)"),
        ("nonterm", "Non-terminal symbol (LHS)"),
        ("spine", "Shared stack spine"),
        ("branch", "Forked branch edge (GSS)"),
        ("tree", "Derivation tree edge"),
    ]
    for r_i, (kind_l, desc_l) in enumerate(legend_rows):
        ry = leg_y + 37 + r_i * row_step
        if kind_l == "term":
            svg_parts.append(
                f'  <circle cx="{panel_x + 24}" cy="{fmt_num(ry - 3)}" r="7.6" '
                f'fill="{colors["term_fill"]}" stroke="{colors["term_stroke"]}" stroke-width="1.6"/>'
            )
            svg_parts.append(
                f'  <text x="{panel_x + 24}" y="{fmt_num(ry - 0.2)}" text-anchor="middle" class="font-mono" '
                f'font-size="8" font-weight="700" fill="{colors["term_text"]}">d</text>'
            )
        elif kind_l == "nonterm":
            svg_parts.append(
                f'  <circle cx="{panel_x + 24}" cy="{fmt_num(ry - 3)}" r="7.6" '
                f'fill="{colors["nonterm_fill"]}" stroke="{colors["nonterm_stroke"]}" stroke-width="1.6"/>'
            )
            svg_parts.append(
                f'  <text x="{panel_x + 24}" y="{fmt_num(ry)}" text-anchor="middle" class="font-serif" '
                f'font-style="italic" font-size="8.4" font-weight="700" fill="{colors["nonterm_text"]}">A</text>'
            )
        elif kind_l == "spine":
            svg_parts.append(
                f'  <line x1="{panel_x + 15}" y1="{fmt_num(ry - 3)}" x2="{panel_x + 33}" y2="{fmt_num(ry - 3)}" '
                f'stroke="{colors["spine_edge"]}" stroke-width="2.6" stroke-linecap="round"/>'
            )
        elif kind_l == "branch":
            svg_parts.append(
                f'  <path d="M {panel_x + 15} {fmt_num(ry + 1)} C {panel_x + 24} {fmt_num(ry + 1)} {panel_x + 24} {fmt_num(ry - 7)} {panel_x + 33} {fmt_num(ry - 7)}" '
                f'fill="none" stroke="{colors["branch_edge"]}" stroke-width="2.4" stroke-linecap="round"/>'
            )
        elif kind_l == "tree":
            svg_parts.append(
                f'  <line x1="{panel_x + 24}" y1="{fmt_num(ry - 8.5)}" x2="{panel_x + 24}" y2="{fmt_num(ry + 2.5)}" '
                f'stroke="{colors["tree_edge"]}" stroke-width="1.8" stroke-linecap="round"/>'
            )
        svg_parts.append(
            f'  <text x="{panel_x + 42}" y="{fmt_num(ry + 0.5)}" class="font-ui" font-size="10.8" '
            f'fill="{colors["text_secondary"]}">{html.escape(desc_l)}</text>'
        )

    # -----------------------------------------------------------------------
    # Animated Edges Layer (Shared/Forked Stack Edges + Derivation Tree Edges)
    # -----------------------------------------------------------------------
    svg_parts.append('  <g id="edges-layer">')

    # Stack edges (cubic Bezier paths — straight when horizontal, silky S-curve when forked!).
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
            f'stroke-width="2.8" stroke-linecap="round" opacity="{fmt_num(ops[0])}">'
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
            f'stroke="{cols[0]}" stroke-width="1.9" stroke-linecap="round" '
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

        # Outer halo.
        halo_rs = [r + 5.0 for r in rs]
        halo_anims = [
            build_spline_animate("cx", kf_times, [fmt_num(v) for v in xs], kf_splines, total_dur),
            build_spline_animate("cy", kf_times, [fmt_num(v) for v in ys], kf_splines, total_dur),
            build_spline_animate("r", kf_times, [fmt_num(v) for v in halo_rs], kf_splines, total_dur),
            build_spline_animate("opacity", kf_times, [fmt_num(v * 0.38) for v in h_ops], kf_splines, total_dur),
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

        # Main circle.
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

        # Symbol text.
        font_cls = "font-mono" if node.is_terminal else "font-serif"
        font_style = "" if node.is_terminal else ' font-style="italic"'
        label_len = len(node.label)
        base_fs = metrics.node_radius * (0.80 if node.is_terminal else 0.90)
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
    # Floating Branch Badges Layer (B1 / B2 / PRUNED beside active branch heads)
    # -----------------------------------------------------------------------
    svg_parts.append('  <g id="branch-badges-layer">')
    for bid in all_branch_ids:
        bxs = badge_x[bid]
        bys = badge_y[bid]
        bops = badge_op[bid]
        bprs = badge_is_pruned[bid]

        # Normal active badge ("B1", "B2") visible when active and not marked pruned.
        act_ops = [op if not pr else 0.0 for op, pr in zip(bops, bprs)]
        if any(v > 0 for v in act_ops):
            bw, bh = 30.0, 20.0
            rx_vals = [fmt_num(x) for x in bxs]
            ry_vals = [fmt_num(y - bh / 2.0) for y in bys]
            tx_vals = [fmt_num(x + bw / 2.0) for x in bxs]
            ty_vals = [fmt_num(y + 3.5) for y in bys]
            op_vals = [fmt_num(v) for v in act_ops]

            svg_parts.append(
                f'    <rect x="{rx_vals[0]}" y="{ry_vals[0]}" width="{fmt_num(bw)}" '
                f'height="{fmt_num(bh)}" rx="10" fill="{colors["fork_bg"]}" '
                f'stroke="{colors["fork_border"]}" stroke-width="1.2" opacity="{op_vals[0]}">'
            )
            for attr, vals in (("x", rx_vals), ("y", ry_vals), ("opacity", op_vals)):
                a = build_spline_animate(attr, kf_times, vals, kf_splines, total_dur)
                if a:
                    svg_parts.append(f"      {a}")
            svg_parts.append("    </rect>")

            svg_parts.append(
                f'    <text x="{tx_vals[0]}" y="{ty_vals[0]}" text-anchor="middle" '
                f'class="font-mono" font-size="10" font-weight="700" '
                f'fill="{colors["fork_fg"]}" opacity="{op_vals[0]}">B{bid}'
            )
            for attr, vals in (("x", tx_vals), ("y", ty_vals), ("opacity", op_vals)):
                a = build_spline_animate(attr, kf_times, vals, kf_splines, total_dur)
                if a:
                    svg_parts.append(f"      {a}")
            svg_parts.append("    </text>")

        # Pruned crimson badge ("PRUNED") shown when this branch fails on NoAction.
        pr_ops = [op if pr else 0.0 for op, pr in zip(bops, bprs)]
        if any(v > 0 for v in pr_ops):
            bw, bh = 58.0, 20.0
            rx_vals = [fmt_num(x) for x in bxs]
            ry_vals = [fmt_num(y - bh / 2.0) for y in bys]
            tx_vals = [fmt_num(x + bw / 2.0) for x in bxs]
            ty_vals = [fmt_num(y + 3.5) for y in bys]
            op_vals = [fmt_num(v) for v in pr_ops]

            svg_parts.append(
                f'    <rect x="{rx_vals[0]}" y="{ry_vals[0]}" width="{fmt_num(bw)}" '
                f'height="{fmt_num(bh)}" rx="10" fill="{colors["prune_bg"]}" '
                f'stroke="{colors["prune_border"]}" stroke-width="1.3" opacity="{op_vals[0]}">'
            )
            for attr, vals in (("x", rx_vals), ("y", ry_vals), ("opacity", op_vals)):
                a = build_spline_animate(attr, kf_times, vals, kf_splines, total_dur)
                if a:
                    svg_parts.append(f"      {a}")
            svg_parts.append("    </rect>")

            svg_parts.append(
                f'    <text x="{tx_vals[0]}" y="{ty_vals[0]}" text-anchor="middle" '
                f'class="font-ui" font-size="9.5" font-weight="700" letter-spacing="0.04em" '
                f'fill="{colors["prune_fg"]}" opacity="{op_vals[0]}">PRUNED'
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

        # 1. Header Step Counter & Action Pill.
        if step.kind == "initial":
            pill_bg, pill_bd, pill_fg = colors["init_bg"], colors["init_border"], colors["init_fg"]
            pill_text = "Initial State"
        elif step.kind == "shift":
            pill_bg, pill_bd, pill_fg = colors["shift_bg"], colors["shift_border"], colors["shift_fg"]
            shifted_lex = stream[step.action_lookahead_index].lexeme
            pill_text = f"Shift  '{shifted_lex}'"
        elif step.kind == "parallel_shift":
            pill_bg, pill_bd, pill_fg = colors["shift_bg"], colors["shift_border"], colors["shift_fg"]
            shifted_lex = stream[step.action_lookahead_index].lexeme
            pill_text = f"Parallel Shift  '{shifted_lex}'  (\u00d7{len(step.branches_after)})"
        elif step.kind == "fork_reduce":
            pill_bg, pill_bd, pill_fg = colors["fork_bg"], colors["fork_border"], colors["fork_fg"]
            pill_text = f"Fork ({step.conflict_kind} Conflict)"
        elif step.kind == "reduce":
            pill_bg, pill_bd, pill_fg = colors["reduce_bg"], colors["reduce_border"], colors["reduce_fg"]
            p0 = step.active_productions[0]
            pill_text = f"Reduce  ({p0.index})  {p0.format_rule()}"
        elif step.kind == "prune":
            pill_bg, pill_bd, pill_fg = colors["prune_bg"], colors["prune_border"], colors["prune_fg"]
            b_names = ", ".join(f"B{b}" for b in step.pruned_branch_ids)
            pill_text = f"Prune  {b_names}  (NoAction)"
        else:
            pill_bg, pill_bd, pill_fg = colors["accept_bg"], colors["accept_border"], colors["accept_fg"]
            n_acc = len(step.branches_after)
            pill_text = f"Accept ({n_acc} parses)" if n_acc > 1 else "Accept"

        step_label = f"Step {step.step_index:02d} / {total_steps:02d}"
        pill_w = max(118, min(300, len(pill_text) * 7.8 + 28))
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

        # Stage top-right active branch count badge.
        n_active = len(step.branches_after)
        if step.kind == "prune":
            b_stat = f"Active branches: {len(step.branches_before)} \u2192 {n_active} (pruned)"
            b_stat_col = colors["prune_fg"]
        elif n_active >= 2:
            b_stat = f"Active branches: {n_active} (shared prefix)"
            b_stat_col = colors["fork_fg"]
        else:
            b_stat = "Active branches: 1"
            b_stat_col = colors["text_muted"]
        svg_parts.append(
            f'      <text x="{fmt_num(metrics.stage_x + metrics.stage_w - 14)}" '
            f'y="{fmt_num(metrics.stage_y + 20)}" text-anchor="end" class="font-ui" '
            f'font-size="10.5" font-weight="600" fill="{b_stat_col}">{html.escape(b_stat)}</text>'
        )

        # 2. Input Buffer Tokens + Lookahead Pointer.
        active_tok_idx = step.action_lookahead_index
        consumed_cutoff = (
            step.consumed_before
            if step.kind in ("shift", "parallel_shift")
            else step.consumed_after
        )

        for t_i, tok in enumerate(stream):
            cx = tok_centers[t_i]
            bx = cx - tok_cell_w / 2.0
            by = 79.0
            bh = 30.0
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
                sw = "1.8"
            else:
                c_bg, c_bd, c_fg, sw = (
                    colors["tok_bg"],
                    colors["tok_border"],
                    colors["tok_fg"],
                    "1",
                )

            svg_parts.append(
                f'      <rect x="{fmt_num(bx)}" y="{fmt_num(by)}" width="{fmt_num(tok_cell_w)}" '
                f'height="{fmt_num(bh)}" rx="6" fill="{c_bg}" stroke="{c_bd}" stroke-width="{sw}"/>'
            )
            svg_parts.append(
                f'      <text x="{fmt_num(cx)}" y="{fmt_num(by + 19.5)}" text-anchor="middle" '
                f'class="font-mono" font-size="13" font-weight="700" fill="{c_fg}">'
                f'{html.escape(tok.lexeme)}</text>'
            )

        la_cx = tok_centers[active_tok_idx]
        if step.kind == "accept":
            la_color, la_caption = colors["accept_fg"], "lookahead"
        elif step.kind == "prune":
            la_color, la_caption = colors["prune_fg"], "conflict check"
        elif step.kind == "fork_reduce":
            la_color, la_caption = colors["fork_fg"], "conflict"
        elif step.kind == "reduce":
            la_color, la_caption = colors["reduce_fg"], "lookahead"
        elif step.kind in ("shift", "parallel_shift"):
            la_color, la_caption = colors["shift_fg"], "shifting"
        else:
            la_color, la_caption = colors["shift_fg"], "lookahead"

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
                "Single active parsing branch (B1).",
                f"Initial lookahead: '{stream[0].lexeme}'.",
                "Prefix nodes are shared on fork.",
            ]
        elif step.kind == "shift":
            st_tok = stream[step.action_lookahead_index]
            d_title = f"Shift  '{st_tok.lexeme}'"
            d_color = colors["shift_fg"]
            d_lines = [
                f"Consume terminal '{st_tok.lexeme}' ({st_tok.symbol}).",
                "Push circular leaf node onto stack.",
                f"Next lookahead: '{step.lookahead_lexeme}'.",
            ]
        elif step.kind == "parallel_shift":
            st_tok = stream[step.action_lookahead_index]
            d_title = f"Parallel Shift  '{st_tok.lexeme}'"
            d_color = colors["shift_fg"]
            d_lines = [
                f"All {len(step.branches_after)} branches shift '{st_tok.lexeme}' in lockstep.",
                "Shared prefix remains uncopied.",
                f"Next lookahead: '{step.lookahead_lexeme}'.",
            ]
        elif step.kind == "fork_reduce":
            p_str = ", ".join(p.format_rule() for p in step.active_productions)
            d_title = f"{step.conflict_kind} Conflict \u2192 Fork"
            d_color = colors["fork_fg"]
            d_lines = [
                f"Lookahead '{step.lookahead_lexeme}' triggers ambiguity.",
                f"B1: Reduce {p_str}; B2: Shift '{step.lookahead_lexeme}'.",
                "Common ancestor prefix is shared.",
            ]
        elif step.kind == "reduce":
            p0 = step.active_productions[0]
            arity = len(p0.rhs)
            d_title = f"Reduce  {p0.format_rule()}"
            d_color = colors["reduce_fg"]
            d_lines = [
                f"Pop {arity}-symbol handle from stack.",
                f"Push '{p0.lhs}'; attach handle below.",
                f"Lookahead remains '{step.lookahead_lexeme}'.",
            ]
        elif step.kind == "prune":
            b_names = ", ".join(f"B{b}" for b in step.pruned_branch_ids)
            exp_str = ", ".join(f"'{s}'" for s in step.pruned_expected[:3])
            d_title = f"Prune {b_names} (NoAction)"
            d_color = colors["prune_fg"]
            d_lines = [
                f"{b_names} rejects '{step.lookahead_lexeme}' (expected {exp_str}).",
                "Discard dead branch nodes only.",
                "Shared ancestors remain intact.",
            ]
        else:
            n_acc = len(step.branches_after)
            d_title = "Accept" if n_acc == 1 else f"Accept ({n_acc} Valid Parses)"
            d_color = colors["accept_fg"]
            d_lines = [
                f"Start symbol '{start_symbol}' reached on '$'.",
                "Surviving branch completes tree.",
                "Input accepted: w \u2208 L(G).",
            ]

        svg_parts.append(
            f'      <text x="{dx}" y="{act_y + 39}" class="font-ui" font-size="13" '
            f'font-weight="700" fill="{d_color}">{html.escape(d_title)}</text>'
        )
        for l_i, line_txt in enumerate(d_lines):
            svg_parts.append(
                f'      <text x="{dx}" y="{act_y + 60 + l_i * 18}" class="font-ui" font-size="11" '
                f'fill="{colors["text_secondary"]}">{html.escape(line_txt)}</text>'
            )

        # Bottom-left symbolic stack summary.
        def fmt_branch_stack(b: Branch) -> str:
            syms = [n.label for n in stack_chain(b.head)]
            return "[ " + " ".join(syms) + " ]" if syms else "[ \u03b5 ]"

        if len(step.branches_after) == 1:
            b_after = step.branches_after[0]
            if step.kind == "reduce" and len(step.branches_before) == 1:
                summary = f"Stack: {fmt_branch_stack(step.branches_before[0])}  \u21d2  {fmt_branch_stack(b_after)}"
            elif step.kind == "shift" and len(step.branches_before) == 1:
                summary = f"Stack: {fmt_branch_stack(step.branches_before[0])}  \u2192  {fmt_branch_stack(b_after)}"
            else:
                summary = f"Stack (B{b_after.branch_id}): {fmt_branch_stack(b_after)}"
            svg_parts.append(
                f'      <text x="{fmt_num(metrics.stage_x + 14)}" y="{fmt_num(metrics.stage_y + metrics.stage_h - 12)}" '
                f'class="font-mono" font-size="10.8" fill="{colors["text_secondary"]}">{html.escape(summary)}</text>'
            )
        else:
            parts = [
                f"B{b.branch_id}: {fmt_branch_stack(b)}"
                for b in step.branches_after[:2]
            ]
            summary = "   |   ".join(parts)
            svg_parts.append(
                f'      <text x="{fmt_num(metrics.stage_x + 14)}" y="{fmt_num(metrics.stage_y + metrics.stage_h - 12)}" '
                f'class="font-mono" font-size="10.4" fill="{colors["fork_fg"]}">{html.escape(summary)}</text>'
            )

        svg_parts.append("    </g>")

    svg_parts.append("  </g>")

    # Bottom Progress Bar.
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
