#!/usr/bin/env python3
"""Animate a local %merge on f(x); using the DFS example's LR(1) tables.

The layout is specific to this example. Simulate the two choices separately
and splice their reductions together at Name, before either shifts ')'.
"""

from __future__ import annotations

import argparse
from dataclasses import dataclass
from html import escape
from itertools import accumulate
from pathlib import Path

from generate_glr import (
    EASE_OUT,
    EASE_STD,
    EOF_SYMBOL,
    THEMES,
    GLRAutomaton,
    Production,
    Token,
    build_discrete_visibility,
    build_spline_animate,
    compute_token_cell_centers,
)
from generate_glr_dfs import (
    DFS_TIMING,
    DFSStep,
    dfs_frame,
    finish_dfs_frame,
    simulate_dfs,
    stack_chain,
)

RULES = [
    Production(1, "Call", ("f", "(", "Name", ")", ";")),
    Production(2, "Name", ("Var",)),
    Production(3, "Name", ("Type",)),
    Production(4, "Var", ("x",)),
    Production(5, "Type", ("x",)),
]
INPUT = "f(x);"
MERGE_ROW = len(RULES) + 1


@dataclass(frozen=True)
class Scene:
    step: DFSStep
    seconds: float
    color: str
    title: str
    detail: tuple[str, str]
    rule: int | None = None


def storyboard() -> list[Scene]:
    lr = GLRAutomaton("Call", RULES)
    # LR items are sets. Give this illustration a reproducible reduction order.
    for actions in lr.action_table.values():
        if len(actions) > 1:
            actions.sort()
    tokens = [Token(c, c) for c in INPUT]
    first = simulate_dfs(lr, tokens)
    checkpoint = first[4].checkpoints_after[0]
    cell = (checkpoint.head.state, first[4].lookahead_symbol)
    # Run the saved reduction first in a separate trace. Both simulations
    # must see the same prefix, token range and continuation at the join.
    lr.action_table[cell] = checkpoint.remaining_actions
    other = simulate_dfs(lr, tokens)

    def signature(step: DFSStep):
        return step.pos_after, [(n.symbol, n.state) for n in stack_chain(step.head_after)]

    if (
        checkpoint.input_index != 3
        or checkpoint.remaining_actions != [("reduce", 5)]
        or signature(first[3]) != signature(other[3])
        or [signature(s) for s in first[5:]] != [signature(s) for s in other[5:]]
        or first[5].head_after.symbol != "Name"
        or first[5].pos_after != 3
        or first[-1].kind != "accept"
        or other[-1].kind != "accept"
    ):
        raise ValueError("The two traces no longer join at Name on [2, 3).")

    def shift(i: int, detail: str):
        step = first[i]
        token = INPUT[step.action_lookahead_index]
        return Scene(
            step,
            DFS_TIMING["shift_duration"],
            "shift",
            f"Shift '{token}'",
            (detail, f"Next lookahead: '{step.lookahead_lexeme}'"),
        )

    def reduction(step: DFSStep, line1: str, line2: str):
        rule = step.active_productions[0]
        return Scene(
            step,
            DFS_TIMING["reduce_duration"],
            "reduce",
            "Reduce " + rule.format_rule(),
            (line1, line2),
            rule.index,
        )

    # As in the backtracking walkthrough, saving CP1 and taking its first
    # reduction are one transition. Resuming CP1 does not consume input.
    scenes = [
        Scene(
            first[0],
            DFS_TIMING["initial_pause"],
            "init",
            "Initial",
            ("Single active branch, no checkpoints.", "Lookahead: 'f'"),
        ),
        shift(1, "Read the function name."),
        shift(2, "Start the argument."),
        shift(3, "Two rules can reduce x."),
        Scene(
            first[4],
            DFS_TIMING["fork_duration"],
            "fork",
            "Checkpoint CP1",
            ("Save Type at CP1.", "Reduce Var → x first."),
            4,
        ),
        reduction(first[5], "Hold Name at [2, 3).", "Check CP1 before shifting ')'."),
        Scene(
            other[3],
            DFS_TIMING["backtrack_duration"],
            "fork",
            "Resume CP1",
            ("Set the first Name aside.", "Resume from x at CP1."),
        ),
        reduction(other[4], "Read x as a type.", "Lookahead stays ')'"),
        reduction(other[5], "Same range [2, 3).", "Same stack prefix."),
        Scene(
            first[5],
            DFS_TIMING["fork_duration"],
            "fork",
            "Merge Name",
            ("Combine both values.", "Keep one Name on the stack."),
            MERGE_ROW,
        ),
        shift(6, "Continue from the merged Name."),
        shift(7, "Finish the statement."),
        reduction(first[8], "Build the call once.", "Keep both readings of x."),
        Scene(
            first[9],
            DFS_TIMING["accept_pause"],
            "accept",
            "Accept",
            ("One call, two readings of x.", "Name lookup can decide later."),
        ),
    ]
    if len(scenes) != 14:
        raise ValueError("The pose tracks expect 14 scenes.")
    return scenes


def text(x, y, value, color, size=12, font="ui", anchor="start", weight=400):
    style = ' font-style="italic"' if font == "serif" else ""
    return (
        f'<text x="{x}" y="{y}" class="font-{font}"{style} fill="{color}" font-size="{size}" '
        f'font-weight="{weight}" text-anchor="{anchor}">{escape(str(value))}</text>'
    )


def box(x, y, w, h, fill, stroke="none", radius=5, width=1):
    return (
        f'<rect x="{x}" y="{y}" width="{w}" height="{h}" rx="{radius}" '
        f'fill="{fill}" stroke="{stroke}" stroke-width="{width}"/>'
    )


def render(scenes: list[Scene], theme: str) -> str:
    c = THEMES[theme]
    ink, gray, muted = c["text_primary"], c["text_secondary"], c["text_muted"]
    teal = c["fork_fg"]
    times = list(accumulate((s.seconds for s in scenes), initial=0.0))
    duration = times[-1]
    highlights = [
        (times[i], times[i + 1], scene.color == "fork", [scene.rule])
        for i, scene in enumerate(scenes)
        if scene.rule
    ]
    svg, detail_y = dfs_frame(
        "DFS parsing with %merge Name",
        c,
        RULES,
        "x: variable or type  |  EOF: $",
        highlights,
        duration,
        merge_target="Name",
        description=(
            "DFS reduces x as a variable and as a type, merges the two Name values "
            "and builds the call once."
        ),
    )
    add = svg.append

    def show(start, end, content, delay=0):
        anim = build_discrete_visibility(times[start] + delay, times[end], duration)
        # The fallback for static viewers is the completed call.
        add(f'<g opacity="{int(end == len(scenes))}">{anim}{content}</g>')

    def animate(attr, values, *, edge=False, restore=False):
        # Keep shift landings and reduction drops on the DFS timeline.
        # Opacity changes reveal the token before it leaves the input strip.
        keys, track = [0.0], [values[0]]
        for i, scene in enumerate(scenes[1:], 1):
            if edge and attr == "opacity" and i == 6:
                # Disconnect the first Name before it moves. Connect x as it lands.
                begin, finish = (0.61, 0.78) if values[i] == "1" else (0.04, 0.17)
            elif edge and attr == "opacity" and scene.color == "shift":
                begin, finish = 0.56, 0.72
            elif scene.color == "shift":
                begin, finish = (0.04, 0.14) if attr == "opacity" else (0.14, 0.64)
            elif i == 6:
                # Leave a copy of x at CP1 as the first subtree slides right,
                # then lift x into the free slot beside the shared prefix.
                if attr == "opacity":
                    begin, finish = 0.04, 0.14
                else:
                    begin, finish = (0.36, 0.76) if restore else (0.12, 0.52)
            elif i == 9:  # Move the two Name nodes together before revealing the ring.
                begin, finish = (0.29, 0.52) if attr == "opacity" else (0.04, 0.56)
            else:
                begin, finish = (0.34, 0.55) if attr == "opacity" else (0.24, 0.72)
            keys.extend(times[i] + fraction * scene.seconds for fraction in (begin, finish))
            track.extend((values[i - 1], values[i]))
        keys.append(duration)
        track.append(values[-1])
        ease = EASE_OUT if attr == "opacity" else EASE_STD
        return build_spline_animate(attr, keys, track, [ease] * (len(keys) - 1), duration) or ""

    def move(name, content, points, start, end):
        coords = [f"{x} {y}" for x, y in points]
        trans = animate("transform", coords, restore=name == "x2").replace(
            '<animate attributeName="transform"',
            '<animateTransform type="translate" attributeName="transform"',
        )
        alpha = [str(int(start <= i < end)) for i in range(len(scenes))]
        add(
            f'<g id="{name}" opacity="{alpha[-1]}" transform="translate({coords[-1]})">'
            f"{trans}{animate('opacity', alpha)}{content}</g>"
        )

    def pulse(shape, index, color):
        # As in the DFS trace, a brief ring follows a token onto the stack
        # or marks the new parent while the handle moves down one level.
        fractions = (
            (0.04, 0.14, 0.64, 0.80) if scenes[index].color == "shift" else (0.24, 0.36, 0.72, 0.86)
        )
        keys = [0.0, *(times[index] + scenes[index].seconds * f for f in fractions), duration]
        opacity = build_spline_animate(
            "opacity", keys, ["0", "0", "0.7", "0.6", "0", "0"], [EASE_OUT] * 5, duration
        )
        return (
            f'<g opacity="0" fill="none" stroke="{color}" stroke-width="1.5">{opacity}{shape}</g>'
        )

    centers, width = compute_token_cell_centers(len(INPUT) + 1)

    def stack(head):
        labels = " ".join(n.label for n in stack_chain(head))
        return f"[ {labels or 'ε'} ]"

    for i, scene in enumerate(scenes):
        step = scene.step
        color = c[scene.color + "_fg"]
        panel = f'<circle cx="678" cy="28" r="3.5" fill="{color}"/>'
        panel += text(688, 32, scene.title, ink, 12, weight=600)
        panel += text(902, 32, f"{i:02d}/{len(scenes) - 1:02d}", muted, 11, "mono", "end")
        for n, line in enumerate(scene.detail):
            panel += text(
                674,
                detail_y + 43 + n * 19,
                line,
                gray if n else ink,
                11.2,
                weight=400 if n else 500,
            )

        pos = step.pos_after if i == 6 else step.action_lookahead_index
        for j, symbol in enumerate(INPUT + EOF_SYMBOL):
            x = centers[j]
            if j == pos and scene.color not in ("shift", "init"):
                bg, border, fg = c[scene.color + "_bg"], color, color
            else:
                status = "tok" if j > pos else "tok_la" if j == pos else "tok_consumed"
                bg, border, fg = (c[status + suffix] for suffix in ("_bg", "_border", "_fg"))
            if j == 2 and 4 <= i <= 9:
                bg, border, fg = c["fork_bg"], c["fork_border"], teal
                panel += text(x, 51, "[2, 3)", teal, 9.5, "mono", "middle")
            panel += box(x - width / 2, 13, width, 26, bg, border, 4.5, 1.5 if j == pos else 1)
            panel += text(x, 30.3, symbol, fg, 12.5, "mono", "middle", 600)
        x = centers[pos]
        panel += f'<path d="M{x} 42.5l-3.8 5h7.6Z" fill="{color}"/>'

        summary = stack(step.head_after)
        if i == 6:
            summary = f"{stack(scenes[5].step.head_after)}  ↺  {summary}"
        elif i == 9:
            summary = f"{summary}  ·  two readings, one Name"
        elif scene.color in ("shift", "reduce") or i == 4:
            arrow = "→" if scene.color == "shift" else "⇒"
            summary = f"{stack(step.head_before)}  {arrow}  {summary}"
        panel += text(20, 442, summary, teal if scene.color == "fork" else muted, 10.5, "mono")
        status = (
            "1 branch · 1 checkpoint"
            if 4 <= i < 6
            else "1 branch · 1 candidate on hold"
            if 6 <= i < 8
            else "2 matching candidates"
            if i == 8
            else "1 branch · 1 merged value"
            if i >= 9
            else "1 branch · 0 checkpoints"
        )
        panel += text(636, 77, status, teal if 4 <= i <= 9 else muted, 10, "mono", "end")
        show(i, i + 1, panel)

    # Persistent nodes have one track each. In particular, shifting ')' and
    # ';' after the join never creates a second copy of the call prefix.
    end = len(scenes)

    def track(initial, changes):
        points = []
        for i in range(end):
            initial = changes.get(i, initial)
            points.append(initial)
        return points

    # A shifted terminal starts under the caret. It joins the horizontal
    # stack at y=144, then each reduction lowers the handle by one level.
    # The pending result is off the active stack. Keep its subtree on
    # the right after the join so neither derivation crosses the other.
    held_x = 534
    slot_x = 382
    poses = {
        "f": track(
            (centers[0], 42),
            {
                1: (328, 144),
                2: (298, 144),
                3: (268, 144),
                5: (230, 144),
                9: (238, 144),
                10: (202, 144),
                11: (174, 144),
                12: (174, 208),
            },
        ),
        "open": track(
            (centers[1], 42),
            {
                2: (358, 144),
                3: (328, 144),
                5: (290, 144),
                9: (298, 144),
                10: (262, 144),
                11: (234, 144),
                12: (234, 208),
            },
        ),
        "x1": track(
            (centers[2], 42),
            {
                3: (388, 144),
                4: (388, 208),
                5: (388, 272),
                6: (held_x, 272),
                9: (458, 272),
                10: (428, 272),
                11: (402, 272),
                12: (383, 336),
            },
        ),
        "var": track(
            (388, 144),
            {
                5: (388, 208),
                6: (held_x, 208),
                9: (458, 208),
                10: (428, 208),
                11: (402, 208),
                12: (383, 272),
            },
        ),
        "lhs": track(
            (388, 144),
            {6: (held_x, 144), 9: (382, 144), 10: (352, 144), 11: (326, 144), 12: (328, 208)},
        ),
        "x2": track(
            (388, 272),
            {
                6: (slot_x, 144),
                7: (slot_x, 208),
                8: (slot_x, 272),
                9: (306, 272),
                10: (276, 272),
                11: (250, 272),
                12: (273, 336),
            },
        ),
        "type": track(
            (slot_x, 144),
            {8: (slot_x, 208), 9: (306, 208), 10: (276, 208), 11: (250, 208), 12: (273, 272)},
        ),
        "rhs": track(
            (slot_x, 144), {9: (382, 144), 10: (352, 144), 11: (326, 144), 12: (328, 208)}
        ),
        "close": track((centers[3], 42), {10: (454, 144), 11: (422, 144), 12: (422, 208)}),
        "semi": track((centers[4], 42), {11: (482, 144), 12: (482, 208)}),
        "call": [(328, 144)] * end,
    }

    show(
        6,
        9,
        f'<rect x="{held_x - 56}" y="94" width="112" height="244" rx="8" '
        f'fill="{c["header_bg"]}" stroke="{c["canvas_border"]}" stroke-dasharray="4 4"/>'
        + text(held_x, 115, "lhs · on hold", gray, 10, "mono", "middle"),
        delay=scenes[6].seconds * 0.1,
    )

    def edge(a, b, start, stop, color):
        paths = []
        for (x, y), (u, v) in zip(poses[a], poses[b]):
            paths.append(f"M{x} {y} L{u} {v}")
        alpha = [str(int(start <= i < stop)) for i in range(end)]
        stroke_width = 1.6 if color == "tree_edge" else 2.2
        add(
            f'<path d="{paths[-1]}" fill="none" stroke="{c[color]}" stroke-width="{stroke_width}" '
            f'opacity="{alpha[-1]}">{animate("d", paths)}{animate("opacity", alpha, edge=True)}</path>'
        )

    for a, b, start, stop in [
        ("f", "open", 2, 12),
        ("open", "x1", 3, 4),
        ("open", "var", 4, 5),
        ("open", "lhs", 5, 6),
        ("open", "x2", 6, 7),
        ("open", "type", 7, 8),
        ("open", "rhs", 8, 12),
        ("rhs", "close", 10, 12),
        ("close", "semi", 11, 12),
    ]:
        edge(a, b, start, stop, "spine_edge")
    for a, b, start in [("var", "x1", 4), ("lhs", "var", 5), ("type", "x2", 7), ("rhs", "type", 8)]:
        edge(a, b, start, end, "tree_edge")
    for child in ("f", "open", "rhs", "close", "semi"):
        edge("call", child, 12, end, "tree_edge")

    for key, label, start in [
        ("f", "f", 1),
        ("open", "(", 2),
        ("x1", "x", 3),
        ("x2", "x", 6),
        ("close", ")", 10),
        ("semi", ";", 11),
    ]:
        shape = box(-14, -14, 28, 28, c["term_fill"], c["term_stroke"], 5.5, 1.6)
        shape += pulse(
            '<rect x="-18" y="-18" width="36" height="36" rx="8.5"/>',
            start,
            c[scenes[start].color + "_fg"],
        )
        shape += text(0, 4, label, c["term_text"], 11.94, "mono", "middle", 700)
        move(key, shape, poses[key], start, end)
    for key, label, start, stop in [
        ("var", "Var", 4, end),
        ("type", "Type", 7, end),
        ("lhs", "Name", 5, 9),
        ("rhs", "Name", 8, 9),
        ("call", "Call", 12, end),
    ]:
        shape = (
            f'<ellipse rx="29" ry="15.3" fill="{c["nonterm_fill"]}" '
            f'stroke="{c["nonterm_stroke"]}" stroke-width="1.6"/>'
        )
        shape += pulse('<ellipse rx="33.2" ry="19.5"/>', start, c[scenes[start].color + "_fg"])
        shape += text(0, 4.7, label, c["nonterm_text"], 13.78, "serif", "middle", 700)
        if key == "call":
            shape += pulse('<ellipse rx="33.2" ry="19.5"/>', 13, c["accept_fg"])
        move(key, shape, poses[key], start, stop)

    merged = (
        f'<ellipse rx="34" ry="19.5" fill="{c["fork_bg"]}" stroke="{teal}" stroke-width="1.7"/>'
        f'<ellipse rx="29" ry="15.3" fill="none" stroke="{c["fork_border"]}"/>'
    )
    merged += text(0, 4.7, "Name", teal, 13.78, "serif", "middle", 700)
    move("packed", merged, poses["rhs"], 9, end)
    cp = box(-15, 20, 30, 16, c["fork_bg"], c["fork_border"], 3.5, 1.1)
    cp += text(0, 31, "CP1", teal, 9.2, "mono", "middle", 700)
    cp += box(-18, -18, 36, 36, "none", c["fork_border"], 8.5, 1.5)
    move("cp1", cp, poses["x1"], 4, 6)
    show(
        9,
        10,
        text(382, 109, "Name [2, 3)", teal, 10, "mono", "middle", 600),
        delay=scenes[9].seconds * 0.56,
    )

    # Move the value with the pending subtree. The two readings rejoin
    # in fold order, regardless of which one is nearer the active stack.
    value_label = '<text x="20" y="396" class="font-ui label-muted">Name value</text>'
    show(5, 6, value_label + text(244, 396, "lhs", gray, 10.5, "mono"))
    show(8, 9, text(244, 396, "rhs", gray, 10.5, "mono"))
    show(8, end, value_label)
    readings = [
        ("variable", 5, 44, track((328, 396), {6: (held_x, 318), 9: (298, 396)})),
        ("type", 8, 30, track((328, 396), {9: (372, 396)})),
    ]
    show(
        9,
        end,
        box(239, 376, 178, 30, c["fork_bg"], c["fork_border"], 4.5),
        delay=scenes[9].seconds * 0.38,
    )
    show(
        9,
        end,
        "".join(
            text(x, 396, char, teal, 12, "mono", "middle", 600)
            for x, char in [(252, "["), (341, ","), (404, "]")]
        ),
        delay=scenes[9].seconds * 0.56,
    )
    before_merge = build_discrete_visibility(0, times[9], duration)
    for label, start, half, points in readings:
        brackets = text(-half, 0, "[", ink, 12, "mono", "middle") + text(
            half, 0, "]", ink, 12, "mono", "middle"
        )
        move(
            "value-" + label,
            f'<g opacity="0">{before_merge}{brackets}</g>'
            + text(0, 0, f'"{label}"', ink, 12, "mono", "middle", 600),
            points,
            start,
            end,
        )
    finish_dfs_frame(svg, c, duration)
    return "\n".join(svg)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=Path("images/glr_merge.svg"))
    parser.add_argument("--theme", choices=THEMES, default="academic-light")
    parser.add_argument("--print-trace", action="store_true")
    args = parser.parse_args()
    scenes = storyboard()
    args.output.write_text(render(scenes, args.theme), encoding="utf-8")
    if args.print_trace:
        for scene in scenes:
            stack = " ".join(n.label for n in stack_chain(scene.step.head_after))
            print(f"{scene.title:<16} [{stack}]  {INPUT[scene.step.pos_after :] + EOF_SYMBOL}")
