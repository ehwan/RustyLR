#!/usr/bin/env python3
"""
GLR Depth-First Backtracking (DFS) Animated SVG Generator.

Constructs the same non-deterministic canonical LR(1) parsing table as `generate_glr.py`
from a declarative JSON grammar specification, simulates single-branch depth-first GLR
parsing with lazy checkpoints, input buffering, backtracking, and buffered replay, and
emits a self-contained, GitHub-README-compatible animated SVG (pure SMIL, zero JS)
matching `images/glr_branching.svg` in layout, typography, and color palette.

Usage:
    python3 scripts/lr_animation/generate_glr_dfs.py \
        --config scripts/lr_animation/examples/glr_arithmetic_pruning.json \
        --output images/glr_dfs.svg \
        --print-trace
"""

from __future__ import annotations

import argparse
import html
import json
import sys
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any, Literal

# Allow sibling imports whether invoked as a script or a module.
_SCRIPT_DIR = Path(__file__).resolve().parent
if str(_SCRIPT_DIR) not in sys.path:
    sys.path.insert(0, str(_SCRIPT_DIR))

from generate_glr import (  # noqa: E402
    EASE_IN,
    EASE_LINEAR,
    EASE_OUT,
    EASE_STD,
    EOF_SYMBOL,
    THEMES,
    Branch,
    GLRAutomaton,
    GLRError,
    LayoutMetrics,
    Production,
    StackNode,
    Symbol,
    Token,
    bezier_edge_d,
    build_discrete_visibility,
    build_spline_animate,
    compute_token_cell_centers,
    fmt_num,
    layout_glr_branches,
    reachable_graph,
    stack_chain,
)

DFSStepKind = Literal[
    "initial",
    "shift",
    "replay_shift",
    "reduce",
    "checkpoint_reduce",
    "backtrack",
    "accept",
]


@dataclass
class DFSCheckpoint:
    """A saved DFS backtracking checkpoint pinning a shared stack node."""

    cp_id: int
    head: StackNode | None
    input_index: int
    remaining_actions: list[tuple[str, int]]  # untried ("reduce", prod_idx) or ("shift", state)


@dataclass
class DFSStep:
    """One transition step in the single-branch DFS GLR trace."""

    step_index: int
    kind: DFSStepKind
    pos_before: int
    pos_after: int
    high_water_before: int
    high_water_after: int
    action_lookahead_index: int
    lookahead_symbol: Symbol
    lookahead_lexeme: str
    head_before: StackNode | None
    head_after: StackNode | None
    checkpoints_before: list[DFSCheckpoint]
    checkpoints_after: list[DFSCheckpoint]
    active_productions: list[Production] = field(default_factory=list)
    shifted_node_id: int | None = None
    reduced_node_id: int | None = None
    handle_node_ids: list[int] = field(default_factory=list)
    created_cp_id: int | None = None
    rewound_cp_id: int | None = None
    rewound_node_id: int | None = None
    discarded_node_ids: list[int] = field(default_factory=list)
    failed_expected: list[Symbol] = field(default_factory=list)
    conflict_kind: str | None = None


def clone_checkpoints(cps: list[DFSCheckpoint]) -> list[DFSCheckpoint]:
    return [
        DFSCheckpoint(
            cp_id=cp.cp_id,
            head=cp.head,
            input_index=cp.input_index,
            remaining_actions=list(cp.remaining_actions),
        )
        for cp in cps
    ]


def simulate_dfs(automaton: GLRAutomaton, tokens: list[Token]) -> list[DFSStep]:
    """Simulate single-branch DFS backtracking GLR parsing with checkpoints and replay."""
    stream = tokens + [Token(EOF_SYMBOL, EOF_SYMBOL)]
    next_uid = 1
    next_cp_id = 1

    head: StackNode | None = None
    checkpoints: list[DFSCheckpoint] = []
    pos = 0
    high_water = 0  # furthest input index ever consumed by any attempt so far

    steps: list[DFSStep] = [
        DFSStep(
            step_index=0,
            kind="initial",
            pos_before=0,
            pos_after=0,
            high_water_before=0,
            high_water_after=0,
            action_lookahead_index=0,
            lookahead_symbol=stream[0].symbol,
            lookahead_lexeme=stream[0].lexeme,
            head_before=None,
            head_after=None,
            checkpoints_before=[],
            checkpoints_after=[],
        )
    ]

    step_num = 0
    # Optional pending action already popped from a checkpoint on backtrack.
    forced_action: tuple[str, int] | None = None

    def cur_state(h: StackNode | None) -> int:
        return h.state if h is not None else 0

    guard = 0
    while True:
        guard += 1
        if guard > 256:
            raise GLRError("DFS simulation exceeded safety bound.")

        la = stream[pos]
        cps_before = clone_checkpoints(checkpoints)
        head_before = head

        if forced_action is not None:
            chosen = forced_action
            forced_action = None
            is_conflict = False
            conflict_kind = None
            created_cp_id = None
        else:
            acts = automaton.action_table.get((cur_state(head), la.symbol), [])
            reduces = [a for a in acts if a[0] == "reduce"]
            non_reduces = [a for a in acts if a[0] in ("shift", "accept")]
            ordered = reduces + non_reduces

            if not ordered:
                # NoAction on current lookahead -> backtrack to most recent checkpoint!
                if not checkpoints:
                    raise GLRError(
                        f"DFS parse failed with no remaining checkpoints at token #{pos} ('{la.lexeme}')."
                    )
                expected = automaton._expected_terminals(cur_state(head))
                cp = checkpoints[-1]
                next_act = cp.remaining_actions.pop(0)
                rewound_cp_id = cp.cp_id
                rewound_head = cp.head
                rewound_pos = cp.input_index
                if not cp.remaining_actions:
                    checkpoints.pop()

                nodes_before, _, _, _ = reachable_graph([Branch(1, head_before)])
                nodes_after, _, _, _ = reachable_graph([Branch(1, rewound_head)])
                discarded_ids = sorted(set(nodes_before.keys()) - set(nodes_after.keys()))

                pos_before = pos
                hw_before = high_water
                head = rewound_head
                pos = rewound_pos
                forced_action = next_act

                step_num += 1
                steps.append(
                    DFSStep(
                        step_index=step_num,
                        kind="backtrack",
                        pos_before=pos_before,
                        pos_after=pos,
                        high_water_before=hw_before,
                        high_water_after=high_water,
                        action_lookahead_index=pos_before,
                        lookahead_symbol=la.symbol,
                        lookahead_lexeme=la.lexeme,
                        head_before=head_before,
                        head_after=head,
                        checkpoints_before=cps_before,
                        checkpoints_after=clone_checkpoints(checkpoints),
                        rewound_cp_id=rewound_cp_id,
                        rewound_node_id=rewound_head.uid if rewound_head is not None else None,
                        discarded_node_ids=discarded_ids,
                        failed_expected=expected,
                    )
                )
                continue

            chosen = ordered[0]
            remaining = ordered[1:]
            is_conflict = len(remaining) > 0
            conflict_kind = None
            created_cp_id = None
            if is_conflict:
                conflict_kind = (
                    "Shift/Reduce"
                    if reduces and non_reduces
                    else "Reduce/Reduce"
                )
                created_cp_id = next_cp_id
                next_cp_id += 1
                checkpoints.append(
                    DFSCheckpoint(
                        cp_id=created_cp_id,
                        head=head,
                        input_index=pos,
                        remaining_actions=list(remaining),
                    )
                )

        act_kind, act_val = chosen

        if act_kind == "reduce":
            prod = automaton.productions[act_val]
            arity = len(prod.rhs)
            handle: list[StackNode] = []
            cur = head
            for _ in range(arity):
                assert cur is not None
                handle.append(cur)
                cur = cur.parent
            handle.reverse()
            base = cur
            base_state = base.state if base is not None else 0
            goto_state = automaton.goto_table[(base_state, prod.lhs)]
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
            head = new_node

            step_num += 1
            steps.append(
                DFSStep(
                    step_index=step_num,
                    kind="checkpoint_reduce" if is_conflict else "reduce",
                    pos_before=pos,
                    pos_after=pos,
                    high_water_before=high_water,
                    high_water_after=high_water,
                    action_lookahead_index=pos,
                    lookahead_symbol=la.symbol,
                    lookahead_lexeme=la.lexeme,
                    head_before=head_before,
                    head_after=head,
                    checkpoints_before=cps_before,
                    checkpoints_after=clone_checkpoints(checkpoints),
                    active_productions=[prod],
                    reduced_node_id=new_node.uid,
                    handle_node_ids=[n.uid for n in handle],
                    created_cp_id=created_cp_id,
                    conflict_kind=conflict_kind,
                )
            )

        elif act_kind == "shift":
            is_replay = pos < high_water
            new_node = StackNode(
                uid=next_uid,
                state=act_val,
                symbol=la.symbol,
                label=la.lexeme,
                is_terminal=True,
                parent=head,
            )
            next_uid += 1
            head = new_node

            pos_before = pos
            hw_before = high_water
            pos += 1
            if pos > high_water:
                high_water = pos

            step_num += 1
            steps.append(
                DFSStep(
                    step_index=step_num,
                    kind="replay_shift" if is_replay else "shift",
                    pos_before=pos_before,
                    pos_after=pos,
                    high_water_before=hw_before,
                    high_water_after=high_water,
                    action_lookahead_index=pos_before,
                    lookahead_symbol=stream[pos].symbol,
                    lookahead_lexeme=stream[pos].lexeme,
                    head_before=head_before,
                    head_after=head,
                    checkpoints_before=cps_before,
                    checkpoints_after=clone_checkpoints(checkpoints),
                    shifted_node_id=new_node.uid,
                    created_cp_id=created_cp_id,
                    conflict_kind=conflict_kind,
                )
            )

        elif act_kind == "accept":
            # Accept consumes the context and clears any dormant checkpoints.
            checkpoints.clear()
            step_num += 1
            steps.append(
                DFSStep(
                    step_index=step_num,
                    kind="accept",
                    pos_before=pos,
                    pos_after=pos,
                    high_water_before=high_water,
                    high_water_after=high_water,
                    action_lookahead_index=pos,
                    lookahead_symbol=EOF_SYMBOL,
                    lookahead_lexeme=EOF_SYMBOL,
                    head_before=head_before,
                    head_after=head,
                    checkpoints_before=cps_before,
                    checkpoints_after=[],
                )
            )
            break

    return steps


def compute_dfs_metrics(steps: list[DFSStep]) -> LayoutMetrics:
    """Compute balanced single-branch layout metrics matching generate_glr.py."""
    stage_x, stage_y, stage_w, stage_h = 12.0, 88.0, 632.0, 332.0
    stack_y = 144.0

    def deriv_depth(node: StackNode, exclude_ids: set[int]) -> int:
        children = [c for c in node.derivation_children if c.uid not in exclude_ids]
        if not children:
            return 1
        return 1 + max(deriv_depth(c, exclude_ids) for c in children)

    max_depth = 1
    for step in steps:
        roots = stack_chain(step.head_after)
        s_ids = {r.uid for r in roots}
        for r in roots:
            max_depth = max(max_depth, deriv_depth(r, s_ids - {r.uid}))

    avail_h = (stage_y + stage_h - 40.0) - stack_y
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
        coords = layout_glr_branches([Branch(1, step.head_after)], probe)
        if coords:
            xs = [x for x, _ in coords.values()]
            max_span = max(max_span, (max(xs) - min(xs)) + 2.0 * node_radius)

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


# Both README walkthroughs use the same frame, timing defaults and progress bar.
W, H = 920, 460
DIVIDER_X = 656
CONTENT_X, CONTENT_RIGHT = DIVIDER_X + 18, W - 18
DFS_TIMING = {
    "initial_pause": 0.45,
    "shift_duration": 0.52,
    "replay_shift_duration": 0.78,
    "reduce_duration": 0.80,
    "fork_duration": 1.10,
    "backtrack_duration": 2.35,
    "accept_pause": 1.90,
}


def dfs_frame(
    title: str,
    colors: dict[str, str],
    productions: list[Production],
    terminal_note: str,
    highlights: list[tuple[float, float, bool, list[int]]],
    total_dur: float,
    *,
    merge_target: str | None = None,
    description: str | None = None,
) -> tuple[list[str], int]:
    """Draw the common frame and sidebar, returning the step detail panel's top edge."""
    top_h = 56
    svg_parts: list[str] = []
    aria = 'aria-labelledby="title" aria-describedby="desc"' if description else f'aria-label="{html.escape(title)}"'
    svg_parts.append(
        f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {W} {H}" '
        f'width="{W}" height="{H}" role="img" '
        f'{aria}>'
    )
    if description:
        svg_parts.append(f'  <title id="title">{html.escape(title)}</title>')
        svg_parts.append(f'  <desc id="desc">{html.escape(description)}</desc>')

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
        f'    <line x1="{DIVIDER_X}" y1="0" x2="{DIVIDER_X}" y2="{H}" stroke="{colors["header_border"]}" stroke-width="1"/>'
    )
    svg_parts.append("  </g>")

    svg_parts.append('  <text x="20" y="32" class="font-ui label-muted">Input</text>')
    svg_parts.append(
        '  <text x="20" y="77" class="font-ui label-muted">DFS single-branch stack &amp; checkpoints</text>'
    )

    # Right Sidebar
    panel_pad = 18
    panel_w = W - DIVIDER_X

    # Zone 1: Grammar Productions
    prod_row_h = 24 if len(productions) <= 6 else max(18, int(146 / len(productions)))
    prod_list_top = 88
    svg_parts.append(
        f'  <text x="{CONTENT_X}" y="77" class="font-ui label-muted">Grammar</text>'
    )

    svg_parts.append('  <g id="prod-highlight-layer">')
    for st, et, is_fork, rows in highlights:
        vis_anim = build_discrete_visibility(st, et, total_dur)
        bg_c = colors["fork_bg" if is_fork else "prod_active_bg"]
        bar_c = colors["fork_fg" if is_fork else "reduce_fg"]
        svg_parts.append('    <g opacity="0">')
        if vis_anim:
            svg_parts.append(f"      {vis_anim}")
        for row in rows:
            ry = prod_list_top + (row - 1) * prod_row_h
            rh = prod_row_h - 3
            svg_parts.append(
                f'      <rect x="{CONTENT_X - 6}" y="{ry}" width="{panel_w - panel_pad * 2 + 12}" '
                f'height="{rh}" rx="4" fill="{bg_c}"/>'
            )
            svg_parts.append(
                f'      <rect x="{CONTENT_X - 6}" y="{ry + 3}" width="2.5" height="{rh - 6}" '
                f'rx="1.25" fill="{bar_c}"/>'
            )
        svg_parts.append("    </g>")
    svg_parts.append("  </g>")

    nonterminals = {prod.lhs for prod in productions}
    for idx_p, prod in enumerate(productions):
        ry = prod_list_top + idx_p * prod_row_h
        text_y = ry + (15 if prod_row_h >= 22 else 13)
        svg_parts.append(
            f'  <text x="{CONTENT_X + 2}" y="{text_y}" class="font-mono" font-size="10.5" '
            f'fill="{colors["text_muted"]}">{prod.index}.</text>'
        )
        rule_spans = [
            f'<tspan class="font-serif" font-style="italic" font-weight="700" font-size="13.5" fill="{colors["nonterm_text"]}">{html.escape(prod.lhs)}</tspan>',
            f'<tspan class="font-ui" font-size="12" fill="{colors["text_muted"]}">\u00a0\u00a0\u2192\u00a0\u00a0</tspan>',
        ]
        for s_i, sym in enumerate(prod.rhs):
            if s_i > 0:
                rule_spans.append("<tspan>\u00a0\u00a0</tspan>")
            if sym in nonterminals:
                rule_spans.append(
                    f'<tspan class="font-serif" font-style="italic" font-weight="700" font-size="13.5" fill="{colors["nonterm_text"]}">{html.escape(sym)}</tspan>'
                )
            else:
                rule_spans.append(
                    f'<tspan class="font-mono" font-weight="600" font-size="12" fill="{colors["term_text"]}">{html.escape(sym)}</tspan>'
                )
        svg_parts.append(
            f'  <text x="{CONTENT_X + 26}" y="{text_y}">{"".join(rule_spans)}</text>'
        )

    prod_bottom = prod_list_top + len(productions) * prod_row_h
    if merge_target:
        svg_parts.append(
            f'  <text x="{CONTENT_X + 26}" y="{prod_bottom + 15}" class="font-mono" '
            f'font-size="12" font-weight="600" fill="{colors["fork_fg"]}">%merge {html.escape(merge_target)}</text>'
        )
        prod_bottom += prod_row_h
    if terminal_note:
        note_clean = terminal_note.replace("  |  ", "  \u00b7  ")
        svg_parts.append(
            f'  <text x="{CONTENT_X}" y="{prod_bottom + 14}" class="font-mono" '
            f'font-size="9.5" fill="{colors["text_muted"]}">{html.escape(note_clean)}</text>'
        )
        div1_y = prod_bottom + 26
    else:
        div1_y = prod_bottom + 10

    svg_parts.append(
        f'  <line x1="{CONTENT_X}" y1="{div1_y}" x2="{CONTENT_RIGHT}" y2="{div1_y}" '
        f'stroke="{colors["header_border"]}" stroke-width="1"/>'
    )

    act_y = div1_y
    div2_y = min(358, act_y + 84)
    svg_parts.append(
        f'  <text x="{CONTENT_X}" y="{act_y + 21}" class="font-ui label-muted">Step detail</text>'
    )
    svg_parts.append(
        f'  <line x1="{CONTENT_X}" y1="{div2_y}" x2="{CONTENT_RIGHT}" y2="{div2_y}" '
        f'stroke="{colors["header_border"]}" stroke-width="1"/>'
    )

    # Zone 3: Compact 2-Column Legend (DFS-specific entries)
    leg_col1 = CONTENT_X
    leg_col2 = CONTENT_X + 114
    leg_avail = (H - 18) - div2_y
    leg_step = min(25.0, max(21.0, leg_avail / 3.4))
    leg_row1 = div2_y + (leg_avail - 2.0 * leg_step) / 2.0 + 3.0
    leg_row2 = leg_row1 + leg_step
    leg_row3 = leg_row2 + leg_step

    # Terminal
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

    # Non-terminal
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

    # Active stack edge
    svg_parts.append(
        f'  <line x1="{leg_col1}" y1="{fmt_num(leg_row2 - 3)}" x2="{leg_col1 + 14}" y2="{fmt_num(leg_row2 - 3)}" '
        f'stroke="{colors["spine_edge"]}" stroke-width="2.2" stroke-linecap="round"/>'
    )
    svg_parts.append(
        f'  <text x="{leg_col1 + 20}" y="{fmt_num(leg_row2 + 0.5)}" class="font-ui" font-size="10.5" '
        f'fill="{colors["text_secondary"]}">Active stack</text>'
    )

    # Checkpoint pin icon
    svg_parts.append(
        f'  <rect x="{leg_col2 - 1}" y="{fmt_num(leg_row2 - 9.5)}" width="16" height="12.5" rx="3" '
        f'fill="{colors["fork_bg"]}" stroke="{colors["fork_border"]}" stroke-width="1.1"/>'
    )
    svg_parts.append(
        f'  <text x="{leg_col2 + 7}" y="{fmt_num(leg_row2 - 0.8)}" text-anchor="middle" class="font-mono" '
        f'font-size="7.2" font-weight="700" fill="{colors["fork_fg"]}">CP</text>'
    )
    svg_parts.append(
        f'  <text x="{leg_col2 + 20}" y="{fmt_num(leg_row2 + 0.5)}" class="font-ui" font-size="10.5" '
        f'fill="{colors["text_secondary"]}">Checkpoint</text>'
    )

    # Derivation edge
    svg_parts.append(
        f'  <line x1="{leg_col1 + 6.5}" y1="{fmt_num(leg_row3 - 8.5)}" x2="{leg_col1 + 6.5}" y2="{fmt_num(leg_row3 + 2.5)}" '
        f'stroke="{colors["tree_edge"]}" stroke-width="1.6" stroke-linecap="round"/>'
    )
    svg_parts.append(
        f'  <text x="{leg_col1 + 20}" y="{fmt_num(leg_row3 + 0.5)}" class="font-ui" font-size="10.5" '
        f'fill="{colors["text_secondary"]}">Derivation edge</text>'
    )

    # The merge example keeps two readings at one node instead of replaying input.
    if merge_target:
        svg_parts.append(
            f'  <g fill="{colors["fork_bg"]}" stroke="{colors["fork_fg"]}" stroke-width="1.2" transform="translate({leg_col2 + 7} {leg_row3 - 3})">'
            '<ellipse rx="8" ry="6.5"/><ellipse rx="5" ry="3.5"/></g>'
            f'<text x="{leg_col2 + 20}" y="{fmt_num(leg_row3 + 0.5)}" class="font-ui" font-size="10.5" '
            f'fill="{colors["text_secondary"]}">Merged node</text>'
        )
        return svg_parts, act_y

    # Buffered / replay token indicator
    svg_parts.append(
        f'  <rect x="{leg_col2}" y="{fmt_num(leg_row3 - 9.5)}" width="13" height="13" rx="3" '
        f'fill="{colors["fork_bg"]}" stroke="{colors["fork_fg"]}" stroke-width="1.2" stroke-dasharray="2.5 1.8"/>'
    )
    svg_parts.append(
        f'  <text x="{leg_col2 + 20}" y="{fmt_num(leg_row3 + 0.5)}" class="font-ui" font-size="10.5" '
        f'fill="{colors["text_secondary"]}">Buffered input</text>'
    )

    return svg_parts, act_y


def finish_dfs_frame(svg_parts: list[str], colors: dict[str, str], total_dur: float) -> None:
    # Bottom progress hairline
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

    # Outer border
    svg_parts.append(
        f'  <rect x="0.5" y="0.5" width="{W - 1}" height="{H - 1}" rx="8" '
        f'fill="none" stroke="{colors["canvas_border"]}" stroke-width="1"/>'
    )

    svg_parts.append("</svg>\n")


def generate_glr_dfs_svg(config: dict[str, Any]) -> tuple[str, list[DFSStep], float]:
    title = config.get("dfs_title", "DFS Backtracking GLR Parsing")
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
    steps = simulate_dfs(automaton, tokens)
    metrics = compute_dfs_metrics(steps)

    timing = {**DFS_TIMING, **config.get("timing", {})}
    t_initial = float(timing["initial_pause"])
    t_shift = float(timing["shift_duration"])
    t_replay = float(timing["replay_shift_duration"])
    t_reduce = float(timing["reduce_duration"])
    t_checkpoint = float(timing["fork_duration"])
    t_backtrack = float(timing["backtrack_duration"])
    t_accept = float(timing["accept_pause"])

    stream = tokens + [Token(EOF_SYMBOL, EOF_SYMBOL)]
    tok_centers, tok_cell_w = compute_token_cell_centers(len(stream))

    # Collect universe of nodes, stack edges, derivation edges, and checkpoint IDs.
    all_nodes: dict[int, StackNode] = {}
    all_stack_edges_set: set[tuple[int, int]] = set()
    all_tree_edges_set: set[tuple[int, int]] = set()
    all_cp_ids_set: set[int] = set()

    for step in steps:
        for h in (step.head_before, step.head_after):
            nodes, _, s_edges, t_edges = reachable_graph([Branch(1, h)])
            all_nodes.update(nodes)
            all_stack_edges_set.update(s_edges)
            all_tree_edges_set.update(t_edges)
        for cplist in (step.checkpoints_before, step.checkpoints_after):
            for cp in cplist:
                all_cp_ids_set.add(cp.cp_id)

    all_stack_edges = sorted(all_stack_edges_set)
    all_tree_edges = sorted(all_tree_edges_set)
    all_cp_ids = sorted(all_cp_ids_set)

    step_layouts = [
        layout_glr_branches([Branch(1, step.head_after)], metrics) for step in steps
    ]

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

    # Checkpoint pin badges (`CP1`, `CP2`, ...) positioned directly below/above their pinned node.
    cp_x: dict[int, list[float]] = {cid: [] for cid in all_cp_ids}
    cp_y: dict[int, list[float]] = {cid: [] for cid in all_cp_ids}
    cp_op: dict[int, list[float]] = {cid: [] for cid in all_cp_ids}
    cp_rewinding: dict[int, list[bool]] = {cid: [] for cid in all_cp_ids}

    last_pos: dict[int, tuple[float, float]] = {
        uid: (metrics.stage_cx, metrics.stack_y) for uid in all_nodes
    }
    last_cp_pos: dict[int, tuple[float, float]] = {
        cid: (metrics.stage_cx, metrics.stack_y + metrics.node_radius + 14.0)
        for cid in all_cp_ids
    }

    def cp_badges_for(
        cps: list[DFSCheckpoint],
        layout: dict[int, tuple[float, float]],
        rewound_id: int | None = None,
        extra_rewound_cp: DFSCheckpoint | None = None,
    ) -> dict[int, tuple[float, float, float, bool]]:
        out: dict[int, tuple[float, float, float, bool]] = {}
        items = list(cps)
        if extra_rewound_cp is not None and all(c.cp_id != extra_rewound_cp.cp_id for c in items):
            items.append(extra_rewound_cp)
        for cp in items:
            if cp.head is not None and cp.head.uid in layout:
                nx, ny = layout[cp.head.uid]
                if cp.head.derivation_children:
                    by = ny - metrics.node_radius - 13.0
                else:
                    by = ny + metrics.node_radius + 13.0
                is_rw = cp.cp_id == rewound_id
                out[cp.cp_id] = (nx, by, 1.0, is_rw)
        return out

    def cp_pin_halos(
        cps: list[DFSCheckpoint],
        layout: dict[int, tuple[float, float]],
        opacity: float = 0.55,
    ) -> dict[int, tuple[float, str]]:
        halos: dict[int, tuple[float, str]] = {}
        for cp in cps:
            if cp.head is not None and cp.head.uid in layout:
                halos[cp.head.uid] = (opacity, colors["fork_fg"])
        return halos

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
        cp_badges: dict[int, tuple[float, float, float, bool]] | None,
    ) -> None:
        if kf_times:
            assert t > kf_times[-1], f"Non-monotonic keyframe time {t} <= {kf_times[-1]}"
            kf_splines.append(easing or EASE_LINEAR)
        kf_times.append(t)

        radius_overrides = radius_overrides or {}
        halo_map = halo_map or {}
        edge_colors = edge_colors or {}
        cp_badges = cp_badges or {}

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

        for cid in all_cp_ids:
            if cid in cp_badges:
                bx, by, bop, is_rw = cp_badges[cid]
                last_cp_pos[cid] = (bx, by)
                cp_x[cid].append(bx)
                cp_y[cid].append(by)
                cp_op[cid].append(bop)
                cp_rewinding[cid].append(is_rw)
            else:
                bx, by = last_cp_pos[cid]
                cp_x[cid].append(bx)
                cp_y[cid].append(by)
                cp_op[cid].append(0.0)
                cp_rewinding[cid].append(False)

    # Build timeline.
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
        cp_badges=None,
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
        cp_badges=None,
    )

    for idx in range(1, len(steps)):
        step = steps[idx]
        prev_layout = step_layouts[idx - 1]
        next_layout = step_layouts[idx]

        prev_nodes_d, _, prev_s_edges, prev_t_edges = reachable_graph([Branch(1, step.head_before)])
        next_nodes_d, _, next_s_edges, next_t_edges = reachable_graph([Branch(1, step.head_after)])
        prev_nodes = set(prev_nodes_d.keys())
        next_nodes = set(next_nodes_d.keys())

        prev_cps = cp_badges_for(step.checkpoints_before, prev_layout)
        next_cps = cp_badges_for(step.checkpoints_after, next_layout)
        prev_pin_halos = cp_pin_halos(step.checkpoints_before, prev_layout)
        next_pin_halos = cp_pin_halos(step.checkpoints_after, next_layout)

        t0 = cur_t

        if step.kind in ("shift", "replay_shift"):
            dur = t_replay if step.kind == "replay_shift" else t_shift
            assert step.shifted_node_id is not None
            nid = step.shifted_node_id
            spawn_x = tok_centers[step.action_lookahead_index]
            spawn_y = 42.0
            accent = colors["fork_fg"] if step.kind == "replay_shift" else colors["shift_fg"]

            pos_a = dict(prev_layout)
            pos_a[nid] = (spawn_x, spawn_y)

            t_spawn = t0 + 0.04 * dur
            push_frame(
                t=t_spawn,
                easing=EASE_LINEAR,
                positions=pos_a,
                visible_nodes=prev_nodes,
                radius_overrides={nid: metrics.node_radius * 0.72},
                halo_map=prev_pin_halos,
                visible_stack_edges=prev_s_edges,
                edge_colors=None,
                visible_tree_edges=prev_t_edges,
                active_tree_edges=set(),
                cp_badges=prev_cps,
            )

            t_appear = t0 + 0.14 * dur
            push_frame(
                t=t_appear,
                easing=EASE_OUT,
                positions=pos_a,
                visible_nodes=next_nodes,
                radius_overrides={nid: metrics.node_radius},
                halo_map={**prev_pin_halos, nid: (0.9, accent)},
                visible_stack_edges=prev_s_edges,
                edge_colors=None,
                visible_tree_edges=prev_t_edges,
                active_tree_edges=set(),
                cp_badges=prev_cps,
            )

            t_land = t0 + 0.64 * dur
            replay_edge_cols = (
                {e: colors["branch_edge"] for e in (next_s_edges - prev_s_edges)}
                if step.kind == "replay_shift"
                else None
            )
            push_frame(
                t=t_land,
                easing=EASE_STD,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map={**next_pin_halos, nid: (0.6, accent)},
                visible_stack_edges=next_s_edges,
                edge_colors=replay_edge_cols,
                visible_tree_edges=next_t_edges,
                active_tree_edges=set(),
                cp_badges=next_cps,
            )

            t_settle = t0 + 0.80 * dur
            push_frame(
                t=t_settle,
                easing=EASE_OUT,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=next_pin_halos,
                visible_stack_edges=next_s_edges,
                edge_colors=None,
                visible_tree_edges=next_t_edges,
                active_tree_edges=set(),
                cp_badges=next_cps,
            )

            t_end = t0 + dur
            push_frame(
                t=t_end,
                easing=EASE_LINEAR,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=next_pin_halos,
                visible_stack_edges=next_s_edges,
                edge_colors=None,
                visible_tree_edges=next_t_edges,
                active_tree_edges=set(),
                cp_badges=next_cps,
            )
            step_windows.append((t0, t_end))
            cur_t = t_end

        elif step.kind in ("reduce", "checkpoint_reduce"):
            is_cp = step.kind == "checkpoint_reduce"
            dur = t_checkpoint if is_cp else t_reduce
            assert step.reduced_node_id is not None
            rid = step.reduced_node_id
            new_tree_edges = next_t_edges - prev_t_edges
            handle_set = set(step.handle_node_ids)
            detached_s_edges = {
                (u, v) for (u, v) in prev_s_edges if u not in handle_set and v not in handle_set
            }
            pos_prep = dict(prev_layout)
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
                radius_overrides={rid: metrics.node_radius * 0.45},
                halo_map=prev_pin_halos,
                visible_stack_edges=prev_s_edges,
                edge_colors=None,
                visible_tree_edges=prev_t_edges,
                active_tree_edges=set(),
                cp_badges=prev_cps,
            )

            # Highlight handle (and checkpoint pin in teal when saving a checkpoint!).
            t_detach = t0 + 0.24 * dur
            detach_halos = dict(prev_pin_halos)
            for hid in step.handle_node_ids:
                detach_halos[hid] = (0.95, colors["fork_fg"] if is_cp else colors["handle_stroke"])
            cps_at_detach = (
                cp_badges_for(step.checkpoints_after, prev_layout) if is_cp else prev_cps
            )
            push_frame(
                t=t_detach,
                easing=EASE_OUT,
                positions=pos_prep,
                visible_nodes=prev_nodes,
                radius_overrides={rid: metrics.node_radius * 0.45},
                halo_map=detach_halos,
                visible_stack_edges=detached_s_edges,
                edge_colors=None,
                visible_tree_edges=prev_t_edges,
                active_tree_edges=set(),
                cp_badges=cps_at_detach,
            )

            t_pop = t0 + 0.36 * dur
            pos_pop: dict[int, tuple[float, float]] = {}
            frac = 0.24
            for uid in next_nodes:
                sx_u, sy_u = pos_prep.get(uid, next_layout[uid])
                ex_u, ey_u = next_layout[uid]
                pos_pop[uid] = (sx_u + (ex_u - sx_u) * frac, sy_u + (ey_u - sy_u) * frac)
            pop_halos = dict(next_pin_halos)
            pop_halos[rid] = (0.95, colors["fork_fg"] if is_cp else colors["handle_stroke"])
            for hid in step.handle_node_ids:
                pop_halos[hid] = (0.85, colors["fork_fg"] if is_cp else colors["handle_stroke"])
            push_frame(
                t=t_pop,
                easing=EASE_OUT,
                positions=pos_pop,
                visible_nodes=next_nodes,
                radius_overrides={rid: metrics.node_radius * 0.92},
                halo_map=pop_halos,
                visible_stack_edges=next_s_edges,
                edge_colors=None,
                visible_tree_edges=next_t_edges,
                active_tree_edges=new_tree_edges,
                cp_badges=cp_badges_for(step.checkpoints_after, pos_pop),
            )

            t_drop = t0 + 0.72 * dur
            drop_halos = dict(next_pin_halos)
            drop_halos[rid] = (0.8, colors["fork_fg"] if is_cp else colors["handle_stroke"])
            if is_cp:
                for cp in step.checkpoints_after:
                    if cp.cp_id == step.created_cp_id and cp.head is not None:
                        drop_halos[cp.head.uid] = (0.95, colors["fork_fg"])
            push_frame(
                t=t_drop,
                easing=EASE_STD,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=drop_halos,
                visible_stack_edges=next_s_edges,
                edge_colors=None,
                visible_tree_edges=next_t_edges,
                active_tree_edges=new_tree_edges,
                cp_badges=next_cps,
            )

            t_settle = t0 + 0.86 * dur
            push_frame(
                t=t_settle,
                easing=EASE_OUT,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=next_pin_halos,
                visible_stack_edges=next_s_edges,
                edge_colors=None,
                visible_tree_edges=next_t_edges,
                active_tree_edges=set(),
                cp_badges=next_cps,
            )

            t_end = t0 + dur
            push_frame(
                t=t_end,
                easing=EASE_LINEAR,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=next_pin_halos,
                visible_stack_edges=next_s_edges,
                edge_colors=None,
                visible_tree_edges=next_t_edges,
                active_tree_edges=set(),
                cp_badges=next_cps,
            )
            step_windows.append((t0, t_end))
            cur_t = t_end

        elif step.kind == "backtrack":
            dur = t_backtrack
            disc_set = set(step.discarded_node_ids)
            dead_s_edges = prev_s_edges - next_s_edges
            dead_t_edges = prev_t_edges - next_t_edges
            dead_edge_cols = {e: colors["prune_edge"] for e in dead_s_edges}

            rewound_cp_obj = next(
                (c for c in step.checkpoints_before if c.cp_id == step.rewound_cp_id),
                None,
            )
            mark_badges = cp_badges_for(
                step.checkpoints_before, prev_layout, rewound_id=step.rewound_cp_id
            )
            mark_halos = dict(prev_pin_halos)
            for uid in disc_set:
                mark_halos[uid] = (1.0, colors["prune_fg"])
            if step.rewound_node_id is not None:
                mark_halos[step.rewound_node_id] = (1.0, colors["fork_fg"])

            # 1. Dramatic dead-end flash: doomed suffix glows crimson, target CP glows teal.
            t_mark = t0 + 0.12 * dur
            push_frame(
                t=t_mark,
                easing=EASE_OUT,
                positions=prev_layout,
                visible_nodes=prev_nodes,
                radius_overrides=None,
                halo_map=mark_halos,
                visible_stack_edges=prev_s_edges,
                edge_colors=dead_edge_cols,
                visible_tree_edges=prev_t_edges,
                active_tree_edges=dead_t_edges,
                cp_badges=mark_badges,
            )

            # Hold while the rewind arrow sweeps backward from failing head -> checkpoint!
            t_hold_mark = t0 + 0.44 * dur
            push_frame(
                t=t_hold_mark,
                easing=EASE_LINEAR,
                positions=prev_layout,
                visible_nodes=prev_nodes,
                radius_overrides=None,
                halo_map=mark_halos,
                visible_stack_edges=prev_s_edges,
                edge_colors=dead_edge_cols,
                visible_tree_edges=prev_t_edges,
                active_tree_edges=dead_t_edges,
                cp_badges=mark_badges,
            )

            # 2. Collapse & drop discarded suffix downward while rewound checkpoint stays anchored!
            pos_drop = dict(prev_layout)
            for uid in disc_set:
                if uid in prev_layout:
                    dx, dy = prev_layout[uid]
                    pos_drop[uid] = (dx, dy + 22.0)

            t_fade = t0 + 0.64 * dur
            fade_halos = dict(next_pin_halos)
            if step.rewound_node_id is not None:
                fade_halos[step.rewound_node_id] = (1.0, colors["fork_fg"])
            push_frame(
                t=t_fade,
                easing=EASE_IN,
                positions=pos_drop,
                visible_nodes=next_nodes,
                radius_overrides={uid: metrics.node_radius * 0.48 for uid in disc_set},
                halo_map=fade_halos,
                visible_stack_edges=next_s_edges & prev_s_edges,
                edge_colors=None,
                visible_tree_edges=next_t_edges,
                active_tree_edges=set(),
                cp_badges=cp_badges_for(
                    step.checkpoints_after,
                    prev_layout,
                    rewound_id=step.rewound_cp_id,
                    extra_rewound_cp=rewound_cp_obj,
                ),
            )

            # 3. Smoothly lift rewound checkpoint node onto the active stack rail!
            t_restore = t0 + 0.88 * dur
            restore_halos = dict(next_pin_halos)
            if step.rewound_node_id is not None:
                restore_halos[step.rewound_node_id] = (0.85, colors["fork_fg"])
            push_frame(
                t=t_restore,
                easing=EASE_STD,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=restore_halos,
                visible_stack_edges=next_s_edges,
                edge_colors={e: colors["branch_edge"] for e in (next_s_edges - prev_s_edges)},
                visible_tree_edges=next_t_edges,
                active_tree_edges=set(),
                cp_badges=next_cps,
            )

            t_end = t0 + dur
            push_frame(
                t=t_end,
                easing=EASE_LINEAR,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=next_pin_halos,
                visible_stack_edges=next_s_edges,
                edge_colors=None,
                visible_tree_edges=next_t_edges,
                active_tree_edges=set(),
                cp_badges=next_cps,
            )
            step_windows.append((t0, t_end))
            cur_t = t_end

        elif step.kind == "accept":
            dur = t_accept
            acc_halos = (
                {step.head_after.uid: (1.0, colors["accept_fg"])}
                if step.head_after is not None
                else {}
            )

            t_glow = t0 + 0.14 * dur
            push_frame(
                t=t_glow,
                easing=EASE_OUT,
                positions=next_layout,
                visible_nodes=next_nodes,
                radius_overrides=None,
                halo_map=acc_halos,
                visible_stack_edges=next_s_edges,
                edge_colors=None,
                visible_tree_edges=next_t_edges,
                active_tree_edges=set(),
                cp_badges=None,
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
                edge_colors=None,
                visible_tree_edges=next_t_edges,
                active_tree_edges=set(),
                cp_badges=None,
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
                edge_colors=None,
                visible_tree_edges=set(),
                active_tree_edges=set(),
                cp_badges=None,
            )
            step_windows.append((t0, t_end))
            cur_t = t_end

    total_dur = cur_t

    # -----------------------------------------------------------------------
    # Assemble SVG Document (Exact same 920x460 clean academic frame as BFS)
    # -----------------------------------------------------------------------

    highlights = [
        (st, et, step.kind == "checkpoint_reduce", [p.index for p in step.active_productions])
        for step, (st, et) in zip(steps, step_windows) if step.active_productions
    ]
    svg_parts, act_y = dfs_frame(title, colors, productions, terminal_note, highlights, total_dur)

    # -----------------------------------------------------------------------
    # Backtrack Backdrop Layer (Crimson dead-suffix highlight box behind edges/nodes)
    # -----------------------------------------------------------------------
    svg_parts.append('  <g id="backtrack-backdrop-layer">')
    for idx_s in range(1, len(steps)):
        step = steps[idx_s]
        if step.kind != "backtrack" or not step.discarded_node_ids:
            continue
        prev_layout = step_layouts[idx_s - 1]
        st, et = step_windows[idx_s]
        dur_s = et - st
        pts = [prev_layout[u] for u in step.discarded_node_ids if u in prev_layout]
        if not pts:
            continue
        pad_x = metrics.node_radius + 11.0
        pad_y = metrics.node_radius + 9.0
        bx1 = min(p[0] for p in pts) - pad_x
        by1 = min(p[1] for p in pts) - pad_y
        bx2 = max(p[0] for p in pts) + pad_x
        by2 = max(p[1] for p in pts) + pad_y

        # Smoothly fade box in on dead-end flash, hold, then dissolve as nodes drop away.
        b_times = [0.0, st, st + 0.12 * dur_s, st + 0.44 * dur_s, st + 0.62 * dur_s, total_dur]
        b_vals = ["0", "0", "0.95", "0.95", "0", "0"]
        b_splines = [EASE_LINEAR, EASE_OUT, EASE_LINEAR, EASE_IN, EASE_LINEAR]
        op_anim = build_spline_animate("opacity", b_times, b_vals, b_splines, total_dur)
        svg_parts.append(
            f'    <rect x="{fmt_num(bx1)}" y="{fmt_num(by1)}" '
            f'width="{fmt_num(bx2 - bx1)}" height="{fmt_num(by2 - by1)}" rx="9" '
            f'fill="{colors["prune_bg"]}" stroke="{colors["prune_border"]}" '
            f'stroke-width="1.3" stroke-dasharray="4.5 3" opacity="0">'
        )
        if op_anim:
            svg_parts.append(f"      {op_anim}")
        svg_parts.append("    </rect>")
    svg_parts.append("  </g>")

    # -----------------------------------------------------------------------
    # Animated Edges Layer
    # -----------------------------------------------------------------------
    svg_parts.append('  <g id="edges-layer">')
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

        if node.is_terminal:
            hs = [r * 0.92 for r in rs]
            ring_hs = [h + 4.0 for h in hs]

            ring_xs = [fmt_num(x - h) for x, h in zip(xs, ring_hs)]
            ring_ys = [fmt_num(y - h) for y, h in zip(ys, ring_hs)]
            ring_whs = [fmt_num(h * 2.0) for h in ring_hs]
            ring_anims = [
                build_spline_animate("x", kf_times, ring_xs, kf_splines, total_dur),
                build_spline_animate("y", kf_times, ring_ys, kf_splines, total_dur),
                build_spline_animate("width", kf_times, ring_whs, kf_splines, total_dur),
                build_spline_animate("height", kf_times, ring_whs, kf_splines, total_dur),
                build_spline_animate("opacity", kf_times, [fmt_num(v * 0.78) for v in h_ops], kf_splines, total_dur),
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
            halo_rs = [r + 4.2 for r in rs]
            halo_anims = [
                build_spline_animate("cx", kf_times, [fmt_num(v) for v in xs], kf_splines, total_dur),
                build_spline_animate("cy", kf_times, [fmt_num(v) for v in ys], kf_splines, total_dur),
                build_spline_animate("r", kf_times, [fmt_num(v) for v in halo_rs], kf_splines, total_dur),
                build_spline_animate("opacity", kf_times, [fmt_num(v * 0.78) for v in h_ops], kf_splines, total_dur),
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
    # Checkpoint Pin Badges Layer (`CP1`, `CP2` / `rewind`)
    # -----------------------------------------------------------------------
    svg_parts.append('  <g id="checkpoint-badges-layer">')
    for cid in all_cp_ids:
        bxs = cp_x[cid]
        bys = cp_y[cid]
        bops = cp_op[cid]
        brws = cp_rewinding[cid]

        # Normal pinned badge (`CP1`, `CP2`).
        pin_ops = [op if not rw else 0.0 for op, rw in zip(bops, brws)]
        if any(v > 0 for v in pin_ops):
            bw, bh = 30.0, 16.5
            rx_vals = [fmt_num(x - bw / 2.0) for x in bxs]
            ry_vals = [fmt_num(y - bh / 2.0) for y in bys]
            tx_vals = [fmt_num(x) for x in bxs]
            ty_vals = [fmt_num(y + 3.1) for y in bys]
            op_vals = [fmt_num(v) for v in pin_ops]

            svg_parts.append(
                f'    <rect x="{rx_vals[0]}" y="{ry_vals[0]}" width="{fmt_num(bw)}" '
                f'height="{fmt_num(bh)}" rx="3.5" fill="{colors["fork_bg"]}" '
                f'stroke="{colors["fork_border"]}" stroke-width="1.1" opacity="{op_vals[0]}">'
            )
            for attr, vals in (("x", rx_vals), ("y", ry_vals), ("opacity", op_vals)):
                a = build_spline_animate(attr, kf_times, vals, kf_splines, total_dur)
                if a:
                    svg_parts.append(f"      {a}")
            svg_parts.append("    </rect>")

            svg_parts.append(
                f'    <text x="{tx_vals[0]}" y="{ty_vals[0]}" text-anchor="middle" '
                f'class="font-mono" font-size="9.2" font-weight="700" '
                f'fill="{colors["fork_fg"]}" opacity="{op_vals[0]}">CP{cid}'
            )
            for attr, vals in (("x", tx_vals), ("y", ty_vals), ("opacity", op_vals)):
                a = build_spline_animate(attr, kf_times, vals, kf_splines, total_dur)
                if a:
                    svg_parts.append(f"      {a}")
            svg_parts.append("    </text>")

        # Active rewind badge (`rewind CP2`) while backtracking to this checkpoint.
        rw_ops = [op if rw else 0.0 for op, rw in zip(bops, brws)]
        if any(v > 0 for v in rw_ops):
            bw, bh = 62.0, 17.5
            rx_vals = [fmt_num(x - bw / 2.0) for x in bxs]
            ry_vals = [fmt_num(y - bh / 2.0) for y in bys]
            tx_vals = [fmt_num(x) for x in bxs]
            ty_vals = [fmt_num(y + 3.2) for y in bys]
            op_vals = [fmt_num(v) for v in rw_ops]

            svg_parts.append(
                f'    <rect x="{rx_vals[0]}" y="{ry_vals[0]}" width="{fmt_num(bw)}" '
                f'height="{fmt_num(bh)}" rx="3.5" fill="{colors["fork_bg"]}" '
                f'stroke="{colors["fork_fg"]}" stroke-width="1.3" opacity="{op_vals[0]}">'
            )
            for attr, vals in (("x", rx_vals), ("y", ry_vals), ("opacity", op_vals)):
                a = build_spline_animate(attr, kf_times, vals, kf_splines, total_dur)
                if a:
                    svg_parts.append(f"      {a}")
            svg_parts.append("    </rect>")

            svg_parts.append(
                f'    <text x="{tx_vals[0]}" y="{ty_vals[0]}" text-anchor="middle" '
                f'class="font-mono" font-size="9.0" font-weight="700" '
                f'fill="{colors["fork_fg"]}" opacity="{op_vals[0]}">\u21ba CP{cid}'
            )
            for attr, vals in (("x", tx_vals), ("y", ty_vals), ("opacity", op_vals)):
                a = build_spline_animate(attr, kf_times, vals, kf_splines, total_dur)
                if a:
                    svg_parts.append(f"      {a}")
            svg_parts.append("    </text>")

    svg_parts.append("  </g>")

    # -----------------------------------------------------------------------
    # Backtrack Drama Overlay (NoAction badge + animated rewind arcs on stage & input strip)
    # -----------------------------------------------------------------------
    svg_parts.append('  <g id="backtrack-effects-layer">')
    for idx_s in range(1, len(steps)):
        step = steps[idx_s]
        if step.kind != "backtrack":
            continue
        prev_layout = step_layouts[idx_s - 1]
        st, et = step_windows[idx_s]
        dur_s = et - st

        # 1. Crimson `✗ NoAction` badge centered right above the doomed suffix box.
        if step.discarded_node_ids:
            disc_pts = [prev_layout[u] for u in step.discarded_node_ids if u in prev_layout]
            if disc_pts:
                bw, bh = 70.0, 18.0
                cx_box = (min(p[0] for p in disc_pts) + max(p[0] for p in disc_pts)) / 2.0
                top_box = min(p[1] for p in disc_pts) - metrics.node_radius - 9.0
                rx = cx_box - bw / 2.0
                ry = max(92.0, top_box - bh - 3.0)
                n_times = [0.0, st, st + 0.12 * dur_s, st + 0.44 * dur_s, st + 0.60 * dur_s, total_dur]
                n_vals = ["0", "0", "1", "1", "0", "0"]
                n_splines = [EASE_LINEAR, EASE_OUT, EASE_LINEAR, EASE_IN, EASE_LINEAR]
                op_anim = build_spline_animate("opacity", n_times, n_vals, n_splines, total_dur)

                svg_parts.append('    <g opacity="0">')
                if op_anim:
                    svg_parts.append(f"      {op_anim}")
                svg_parts.append(
                    f'      <rect x="{fmt_num(rx)}" y="{fmt_num(ry)}" width="{fmt_num(bw)}" '
                    f'height="{fmt_num(bh)}" rx="4" fill="{colors["prune_bg"]}" '
                    f'stroke="{colors["prune_fg"]}" stroke-width="1.2"/>'
                )
                svg_parts.append(
                    f'      <text x="{fmt_num(rx + bw / 2.0)}" y="{fmt_num(ry + 12.4)}" '
                    f'text-anchor="middle" class="font-mono" font-size="9.4" font-weight="700" '
                    f'fill="{colors["prune_fg"]}">\u2717 NoAction</text>'
                )
                svg_parts.append("    </g>")

        # 2. Animated curved rewind arrow on the stage sweeping from failing head -> checkpoint node!
        if (
            step.head_before is not None
            and step.rewound_node_id is not None
            and step.head_before.uid in prev_layout
            and step.rewound_node_id in prev_layout
        ):
            sx, sy = prev_layout[step.head_before.uid]
            tx, ty = prev_layout[step.rewound_node_id]
            r = metrics.node_radius

            if ty > sy + 12.0:
                # Target checkpoint sits below the failing top rail (e.g., node `4` beneath `T`):
                # swoop cleanly underneath `+` from bottom of failing head straight into right edge of CP!
                p0x, p0y = sx, sy + r + 10.0
                p2x, p2y = tx + r + 12.0, ty
                c1x, c1y = sx - 8.0, ty + 14.0
                c2x, c2y = (p0x + p2x) / 2.0, ty + 14.0
                arc_d = (
                    f"M {fmt_num(p0x)} {fmt_num(p0y)} "
                    f"C {fmt_num(c1x)} {fmt_num(c1y)} {fmt_num(c2x)} {fmt_num(c2y)} "
                    f"{fmt_num(p2x)} {fmt_num(p2y)}"
                )
                arrow_pts = (
                    f"{fmt_num(p2x - 7.5)},{fmt_num(p2y)} "
                    f"{fmt_num(p2x + 1.5)},{fmt_num(p2y - 4.5)} "
                    f"{fmt_num(p2x + 1.5)},{fmt_num(p2y + 4.5)}"
                )
                approx_len = abs(p0x - p2x) + abs(p0y - p2y) + 40.0
            else:
                # General fallback: arc cleanly over the top from failing head back to checkpoint!
                p0x, p0y = sx, sy - r - 8.0
                p2x, p2y = tx, ty - r - 12.0
                cy = max(94.0, min(p0y, p2y) - 34.0)
                c1x, c1y = p0x - 16.0, cy
                c2x, c2y = p2x + 16.0, cy
                arc_d = (
                    f"M {fmt_num(p0x)} {fmt_num(p0y)} "
                    f"C {fmt_num(c1x)} {fmt_num(c1y)} {fmt_num(c2x)} {fmt_num(c2y)} "
                    f"{fmt_num(p2x)} {fmt_num(p2y)}"
                )
                arrow_pts = (
                    f"{fmt_num(p2x)},{fmt_num(p2y + 6.5)} "
                    f"{fmt_num(p2x - 4.5)},{fmt_num(p2y - 2.0)} "
                    f"{fmt_num(p2x + 4.5)},{fmt_num(p2y - 2.0)}"
                )
                approx_len = abs(p0x - p2x) + 80.0

            dash_len = round(approx_len, 1)
            t_draw_start = st + 0.14 * dur_s
            t_draw_end = st + 0.40 * dur_s
            t_arc_fade = st + 0.66 * dur_s

            arc_op_anim = build_spline_animate(
                "opacity",
                [0.0, t_draw_start - 0.01, t_draw_start, t_draw_end, t_arc_fade, total_dur],
                ["0", "0", "0.95", "0.95", "0", "0"],
                [EASE_LINEAR, EASE_LINEAR, EASE_LINEAR, EASE_IN, EASE_LINEAR],
                total_dur,
            )
            arc_dash_anim = build_spline_animate(
                "stroke-dashoffset",
                [0.0, t_draw_start, t_draw_end, t_arc_fade, total_dur],
                [fmt_num(dash_len), fmt_num(dash_len), "0", "0", fmt_num(dash_len)],
                [EASE_LINEAR, EASE_OUT, EASE_LINEAR, EASE_LINEAR],
                total_dur,
            )
            head_op_anim = build_spline_animate(
                "opacity",
                [0.0, t_draw_end - 0.04, t_draw_end, t_arc_fade, total_dur],
                ["0", "0", "1", "0", "0"],
                [EASE_LINEAR, EASE_OUT, EASE_IN, EASE_LINEAR],
                total_dur,
            )

            svg_parts.append(
                f'    <path d="{arc_d}" fill="none" stroke="{colors["prune_fg"]}" '
                f'stroke-width="2.2" stroke-linecap="round" '
                f'stroke-dasharray="{fmt_num(dash_len)}" stroke-dashoffset="{fmt_num(dash_len)}" opacity="0">'
            )
            if arc_op_anim:
                svg_parts.append(f"      {arc_op_anim}")
            if arc_dash_anim:
                svg_parts.append(f"      {arc_dash_anim}")
            svg_parts.append("    </path>")

            svg_parts.append(
                f'    <polygon points="{arrow_pts}" fill="{colors["prune_fg"]}" opacity="0">'
            )
            if head_op_anim:
                svg_parts.append(f"      {head_op_anim}")
            svg_parts.append("    </polygon>")

            # Subtle label "rewind" tucked right beneath the midpoint of the stage rewind arc.
            mid_x = (p0x + p2x) / 2.0 + 4.0
            mid_y = (ty + 25.0) if ty > sy + 12.0 else (max(94.0, min(p0y, p2y) - 34.0) - 5.0)
            lbl_op_anim = build_spline_animate(
                "opacity",
                [0.0, t_draw_start + 0.08 * dur_s, t_draw_end, t_arc_fade, total_dur],
                ["0", "0", "0.95", "0", "0"],
                [EASE_LINEAR, EASE_OUT, EASE_IN, EASE_LINEAR],
                total_dur,
            )
            svg_parts.append(
                f'    <text x="{fmt_num(mid_x)}" y="{fmt_num(mid_y)}" text-anchor="middle" '
                f'class="font-mono" font-size="9.2" font-weight="600" '
                f'fill="{colors["prune_fg"]}" opacity="0">rewind \u2192 CP{step.rewound_cp_id}'
            )
            if lbl_op_anim:
                svg_parts.append(f"      {lbl_op_anim}")
            svg_parts.append("    </text>")

        # 3. Animated input-strip rewind arrow sweeping from failing lookahead back to CP token!
        if step.pos_before > step.pos_after:
            ix0 = tok_centers[step.pos_before]
            ix1 = tok_centers[step.pos_after]
            iy_base = 49.5
            iy_dip = 53.5
            in_arc_d = (
                f"M {fmt_num(ix0)} {fmt_num(iy_base)} "
                f"Q {fmt_num((ix0 + ix1) / 2.0)} {fmt_num(iy_dip)} "
                f"{fmt_num(ix1)} {fmt_num(iy_base)}"
            )
            in_len = round(abs(ix0 - ix1) + 14.0, 1)
            t_in_start = st + 0.16 * dur_s
            t_in_end = st + 0.44 * dur_s
            t_in_fade = st + 0.74 * dur_s

            in_op_anim = build_spline_animate(
                "opacity",
                [0.0, t_in_start - 0.01, t_in_start, t_in_end, t_in_fade, total_dur],
                ["0", "0", "0.95", "0.95", "0", "0"],
                [EASE_LINEAR, EASE_LINEAR, EASE_LINEAR, EASE_IN, EASE_LINEAR],
                total_dur,
            )
            in_dash_anim = build_spline_animate(
                "stroke-dashoffset",
                [0.0, t_in_start, t_in_end, t_in_fade, total_dur],
                [fmt_num(in_len), fmt_num(in_len), "0", "0", fmt_num(in_len)],
                [EASE_LINEAR, EASE_OUT, EASE_LINEAR, EASE_LINEAR],
                total_dur,
            )
            svg_parts.append(
                f'    <path d="{in_arc_d}" fill="none" stroke="{colors["fork_fg"]}" '
                f'stroke-width="1.8" stroke-linecap="round" '
                f'stroke-dasharray="{fmt_num(in_len)}" stroke-dashoffset="{fmt_num(in_len)}" opacity="0">'
            )
            if in_op_anim:
                svg_parts.append(f"      {in_op_anim}")
            if in_dash_anim:
                svg_parts.append(f"      {in_dash_anim}")
            svg_parts.append("    </path>")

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

        # 1. Top-Right Status Indicator & Step Counter.
        if step.kind == "initial":
            status_fg = colors["init_fg"]
            status_text = "Initial"
        elif step.kind == "shift":
            status_fg = colors["shift_fg"]
            shifted_lex = stream[step.action_lookahead_index].lexeme
            status_text = f"Shift '{shifted_lex}'"
        elif step.kind == "replay_shift":
            status_fg = colors["fork_fg"]
            shifted_lex = stream[step.action_lookahead_index].lexeme
            status_text = f"Replay '{shifted_lex}'"
        elif step.kind == "checkpoint_reduce":
            status_fg = colors["fork_fg"]
            status_text = f"Checkpoint CP{step.created_cp_id}"
        elif step.kind == "reduce":
            status_fg = colors["reduce_fg"]
            p0 = step.active_productions[0]
            status_text = f"Reduce {p0.format_rule()}"
        elif step.kind == "backtrack":
            status_fg = colors["prune_fg"]
            status_text = f"Backtrack \u2192 CP{step.rewound_cp_id}"
        else:
            status_fg = colors["accept_fg"]
            status_text = "Accept"

        step_label = f"{step.step_index:02d}/{total_steps:02d}"
        svg_parts.append(
            f'      <circle cx="{CONTENT_X + 4}" cy="28" r="3.5" fill="{status_fg}"/>'
        )
        svg_parts.append(
            f'      <text x="{CONTENT_X + 14}" y="32" class="font-ui" font-size="12" '
            f'font-weight="600" fill="{colors["text_primary"]}">{html.escape(status_text)}</text>'
        )
        svg_parts.append(
            f'      <text x="{CONTENT_RIGHT}" y="32" text-anchor="end" class="font-mono" '
            f'font-size="11" fill="{colors["text_muted"]}">{step_label}</text>'
        )

        # Stage top-right checkpoint & buffer readout.
        n_cp = len(step.checkpoints_after)
        oldest_cp_idx = step.checkpoints_after[0].input_index if step.checkpoints_after else None
        buf_count = (
            max(0, step.high_water_after - oldest_cp_idx)
            if oldest_cp_idx is not None
            else 0
        )
        if step.kind == "backtrack":
            replay_n = step.high_water_after - step.pos_after
            b_stat = f"rewind \u2192 CP{step.rewound_cp_id} \u00b7 replay {replay_n}"
            b_stat_col = colors["prune_fg"]
        elif step.kind == "replay_shift":
            rem_replay = max(0, step.high_water_after - step.pos_after)
            b_stat = (
                f"1 branch \u00b7 replaying ({rem_replay} left)"
                if rem_replay > 0
                else "1 branch \u00b7 replay synced"
            )
            b_stat_col = colors["fork_fg"]
        elif n_cp > 0:
            cp_word = "checkpoint" if n_cp == 1 else "checkpoints"
            b_stat = f"1 branch \u00b7 {n_cp} {cp_word} \u00b7 {buf_count} buf"
            b_stat_col = colors["fork_fg"]
        else:
            b_stat = "1 branch \u00b7 0 checkpoints"
            b_stat_col = colors["text_muted"]

        svg_parts.append(
            f'      <text x="{DIVIDER_X - 20}" y="77" text-anchor="end" class="font-mono" '
            f'font-size="10" fill="{b_stat_col}">{html.escape(b_stat)}</text>'
        )

        # 2. Input Buffer Tokens + Buffered Replay Highlights + Lookahead Caret.
        active_tok_idx = step.action_lookahead_index
        consumed_cutoff = (
            step.pos_before
            if step.kind in ("shift", "replay_shift")
            else step.pos_after
        )
        # During backtrack, highlight the rewound tokens [pos_after .. pos_before) as replay queue.
        replay_start = step.pos_after if step.kind == "backtrack" else (
            step.pos_before if step.kind == "replay_shift" else None
        )
        replay_end = step.high_water_after

        for t_i, tok in enumerate(stream):
            cx = tok_centers[t_i]
            bx = cx - tok_cell_w / 2.0
            by = 13.0
            bh = 26.0
            dash = ""
            if t_i == active_tok_idx:
                if step.kind == "accept":
                    c_bg, c_bd, c_fg = colors["accept_bg"], colors["accept_fg"], colors["accept_fg"]
                elif step.kind == "backtrack":
                    c_bg, c_bd, c_fg = colors["prune_bg"], colors["prune_fg"], colors["prune_fg"]
                elif step.kind in ("checkpoint_reduce", "replay_shift"):
                    c_bg, c_bd, c_fg = colors["fork_bg"], colors["fork_fg"], colors["fork_fg"]
                elif step.kind == "reduce":
                    c_bg, c_bd, c_fg = colors["reduce_bg"], colors["reduce_fg"], colors["reduce_fg"]
                else:
                    c_bg, c_bd, c_fg = colors["tok_la_bg"], colors["tok_la_border"], colors["tok_la_fg"]
                sw = "1.5"
                if step.kind == "replay_shift":
                    dash = ' stroke-dasharray="3 2"'
            elif (
                replay_start is not None
                and replay_start <= t_i < replay_end
                and t_i >= consumed_cutoff
            ):
                # Rewound token queued in input buffer waiting to be replayed!
                c_bg, c_bd, c_fg, sw = (
                    colors["fork_bg"],
                    colors["fork_fg"],
                    colors["fork_fg"],
                    "1.25",
                )
                dash = ' stroke-dasharray="3 2"'
            elif t_i < consumed_cutoff:
                if oldest_cp_idx is not None and t_i >= oldest_cp_idx:
                    # Consumed by active branch, still buffered because an older checkpoint lives.
                    c_bg, c_bd, c_fg, sw = (
                        colors["fork_bg"],
                        colors["fork_border"],
                        colors["fork_fg"],
                        "1",
                    )
                    dash = ' stroke-dasharray="3 2"'
                else:
                    c_bg, c_bd, c_fg, sw = (
                        colors["tok_consumed_bg"],
                        colors["tok_consumed_border"],
                        colors["tok_consumed_fg"],
                        "1",
                    )
            else:
                c_bg, c_bd, c_fg, sw = (
                    colors["tok_bg"],
                    colors["tok_border"],
                    colors["tok_fg"],
                    "1",
                )

            svg_parts.append(
                f'      <rect x="{fmt_num(bx)}" y="{fmt_num(by)}" width="{fmt_num(tok_cell_w)}" '
                f'height="{fmt_num(bh)}" rx="4.5" fill="{c_bg}" stroke="{c_bd}" '
                f'stroke-width="{sw}"{dash}/>'
            )
            svg_parts.append(
                f'      <text x="{fmt_num(cx)}" y="{fmt_num(by + 17.3)}" text-anchor="middle" '
                f'class="font-mono" font-size="12.5" font-weight="600" fill="{c_fg}">'
                f'{html.escape(tok.lexeme)}</text>'
            )

        la_cx = tok_centers[active_tok_idx]
        if step.kind == "accept":
            la_color = colors["accept_fg"]
        elif step.kind == "backtrack":
            la_color = colors["prune_fg"]
        elif step.kind in ("checkpoint_reduce", "replay_shift"):
            la_color = colors["fork_fg"]
        elif step.kind == "reduce":
            la_color = colors["reduce_fg"]
        else:
            la_color = colors["shift_fg"]

        svg_parts.append(
            f'      <polygon points="{fmt_num(la_cx)},42.5 {fmt_num(la_cx - 3.8)},47.5 {fmt_num(la_cx + 3.8)},47.5" '
            f'fill="{la_color}"/>'
        )

        # If backtracking, also show a secondary teal rewind caret at the destination token!
        if step.kind == "backtrack":
            rw_cx = tok_centers[step.pos_after]
            svg_parts.append(
                f'      <polygon points="{fmt_num(rw_cx)},42.5 {fmt_num(rw_cx - 3.8)},47.5 {fmt_num(rw_cx + 3.8)},47.5" '
                f'fill="{colors["fork_fg"]}"/>'
            )

        # 3. Concise Transition Note.
        if step.kind == "initial":
            d_lines = [
                "Single active branch, no checkpoints.",
                f"Lookahead: '{stream[0].lexeme}'",
            ]
        elif step.kind == "shift":
            st_tok = stream[step.action_lookahead_index]
            sym_note = f" ({st_tok.symbol})" if st_tok.symbol != st_tok.lexeme else ""
            buf_note = (
                f"Buffered for replay; next '{step.lookahead_lexeme}'."
                if step.checkpoints_after
                else f"No checkpoint; next '{step.lookahead_lexeme}'."
            )
            d_lines = [
                f"Shift '{st_tok.lexeme}'{sym_note} onto active stack.",
                buf_note,
            ]
        elif step.kind == "replay_shift":
            st_tok = stream[step.action_lookahead_index]
            d_lines = [
                f"Replay buffered '{st_tok.lexeme}' on alt branch.",
                f"Next lookahead: '{step.lookahead_lexeme}'",
            ]
        elif step.kind == "checkpoint_reduce":
            p0 = step.active_productions[0]
            short_ck = "S/R" if step.conflict_kind == "Shift/Reduce" else "R/R"
            d_lines = [
                f"{short_ck} on '{step.lookahead_lexeme}': save CP{step.created_cp_id} (shift),",
                f"try {p0.format_rule()} first on 1 branch.",
            ]
        elif step.kind == "reduce":
            p0 = step.active_productions[0]
            arity = len(p0.rhs)
            sym_word = "symbol" if arity == 1 else "symbols"
            d_lines = [
                f"Pop {arity} {sym_word}, push {p0.lhs}.",
                f"Lookahead stays '{step.lookahead_lexeme}'",
            ]
        elif step.kind == "backtrack":
            exp_str = ", ".join(f"'{s}'" for s in step.failed_expected[:3])
            rw_tok = stream[step.pos_after].lexeme
            d_lines = [
                f"NoAction on '{step.lookahead_lexeme}' (expects {exp_str}).",
                f"Pop CP{step.rewound_cp_id}, rewind & replay from '{rw_tok}'.",
            ]
        else:
            d_lines = [
                f"Start symbol {start_symbol} reduced at '$'.",
                "Accepted; dormant checkpoints cleared.",
            ]

        for l_i, line_txt in enumerate(d_lines):
            weight = "500" if l_i == 0 else "400"
            col = colors["text_primary"] if l_i == 0 else colors["text_secondary"]
            svg_parts.append(
                f'      <text x="{CONTENT_X}" y="{act_y + 43 + l_i * 19}" class="font-ui" font-size="11.2" '
                f'font-weight="{weight}" fill="{col}">{html.escape(line_txt)}</text>'
            )

        # Bottom-left symbolic stack summary.
        def fmt_head_stack(h: StackNode | None) -> str:
            syms = [n.label for n in stack_chain(h)]
            return "[ " + " ".join(syms) + " ]" if syms else "[ \u03b5 ]"

        if step.kind in ("reduce", "checkpoint_reduce"):
            summary = f"{fmt_head_stack(step.head_before)}  \u21d2  {fmt_head_stack(step.head_after)}"
            s_col = colors["fork_fg"] if step.kind == "checkpoint_reduce" else colors["text_muted"]
        elif step.kind in ("shift", "replay_shift"):
            summary = f"{fmt_head_stack(step.head_before)}  \u2192  {fmt_head_stack(step.head_after)}"
            s_col = colors["fork_fg"] if step.kind == "replay_shift" else colors["text_muted"]
        elif step.kind == "backtrack":
            summary = f"{fmt_head_stack(step.head_before)}  \u21ba  {fmt_head_stack(step.head_after)}"
            s_col = colors["prune_fg"]
        else:
            summary = fmt_head_stack(step.head_after)
            s_col = colors["text_muted"]

        svg_parts.append(
            f'      <text x="20" y="{H - 18}" '
            f'class="font-mono" font-size="10.5" fill="{s_col}">{html.escape(summary)}</text>'
        )

        svg_parts.append("    </g>")

    svg_parts.append("  </g>")

    finish_dfs_frame(svg_parts, colors, total_dur)
    return "\n".join(svg_parts), steps, total_dur


def main() -> None:
    parser = argparse.ArgumentParser(
        description="Generate a GitHub-README-compatible animated SVG of DFS backtracking GLR parsing."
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
        default=Path("images/glr_dfs.svg"),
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
        help="Print the computed DFS GLR trace to stdout.",
    )
    args = parser.parse_args()

    config = json.loads(args.config.read_text(encoding="utf-8"))
    if args.theme is not None:
        config["theme"] = args.theme

    svg_text, steps, total_dur = generate_glr_dfs_svg(config)
    args.output.parent.mkdir(parents=True, exist_ok=True)
    args.output.write_text(svg_text, encoding="utf-8")

    if args.print_trace:
        print(
            f"Generated {args.output} ({len(svg_text):,} bytes, {total_dur:.2f}s loop, {len(steps) - 1} transitions):"
        )
        for s in steps:
            stack_desc = [n.label for n in stack_chain(s.head_after)]
            cps_desc = [f"CP{c.cp_id}@{c.input_index}" for c in s.checkpoints_after]
            extra = ""
            if s.active_productions:
                extra += " rules=" + ",".join(p.format_rule() for p in s.active_productions)
            if s.rewound_cp_id is not None:
                extra += f" rewind=CP{s.rewound_cp_id} expected={s.failed_expected}"
            print(
                f"  [{s.step_index:02d}] {s.kind:17s} | la={s.lookahead_lexeme:2s} | "
                f"stack={stack_desc} | cps={cps_desc}{extra}"
            )


if __name__ == "__main__":
    main()
