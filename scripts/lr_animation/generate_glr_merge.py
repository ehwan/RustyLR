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
    EASE_STD,
    EOF_SYMBOL,
    THEMES,
    GLRAutomaton,
    Production,
    Token,
    build_discrete_visibility,
    build_spline_animate,
    compute_token_cell_centers,
    fmt_num,
)
from generate_glr_dfs import DFSStep, simulate_dfs, stack_chain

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

    def reduction(step: DFSStep, seconds: float, line1: str, line2: str):
        rule = step.active_productions[0]
        return Scene(step, seconds, "reduce", "Reduce " + rule.lhs, (line1, line2), rule.index)

    scenes = [
        Scene(first[1], 0.9, "shift", "Shift f", ("Read the function name.", "The input is f(x);")),
        Scene(
            first[2],
            0.8,
            "shift",
            "Shift (",
            ("Start the argument.", "Both readings share this prefix."),
        ),
        Scene(
            first[3],
            1.2,
            "shift",
            "Shift x",
            ("Look ahead to the closing “)”.", "Two rules can reduce x."),
        ),
        Scene(
            first[3], 1.7, "fork", "Save CP1", ("Try Var first.", "Save Type at checkpoint CP1.")
        ),
        reduction(first[4], 1.1, "Read x as a variable.", "CP1 keeps the other choice."),
        reduction(
            first[5], 1.9, "Hold the first Name at [2, 3).", "Check CP1 before shifting “)”."
        ),
        Scene(
            other[3],
            1.5,
            "fork",
            "Resume CP1",
            ("Return to the saved x.", "Keep the first Name on hold."),
        ),
        reduction(other[4], 1.2, "Read the same x as a type.", "The lookahead is still “)”."),
        reduction(
            other[5], 2.0, "Both readings cover [2, 3).", "Both follow the same stack prefix."
        ),
        Scene(
            first[5],
            2.7,
            "fork",
            "Merge Name",
            ("Combine the two values.", "Keep both readings in one Name."),
            MERGE_ROW,
        ),
        Scene(
            first[6],
            1.0,
            "shift",
            "Shift )",
            ("Continue from the merged Name.", "Read the closing parenthesis."),
        ),
        Scene(
            first[7], 0.9, "shift", "Shift ;", ("Finish the statement.", "The next symbol is EOF.")
        ),
        reduction(first[8], 1.7, "Build the call once.", "Its argument holds both readings."),
        Scene(
            first[9],
            2.5,
            "accept",
            "Accept",
            ("One call, two readings of x.", "Name lookup can decide later."),
        ),
    ]
    if len(scenes) != 14:
        raise ValueError("The pose tracks expect 14 scenes.")
    return scenes


def text(x, y, value, color, size=12, font="ui", anchor="start", weight=400):
    return (
        f'<text x="{x}" y="{y}" class="{font}" fill="{color}" font-size="{size}" '
        f'font-weight="{weight}" text-anchor="{anchor}">{escape(str(value))}</text>'
    )


def box(x, y, w, h, fill, stroke="none", radius=5, width=1):
    return (
        f'<rect x="{x}" y="{y}" width="{w}" height="{h}" rx="{radius}" '
        f'fill="{fill}" stroke="{stroke}" stroke-width="{width}"/>'
    )


def render(scenes: list[Scene], theme: str) -> str:
    c = THEMES[theme]
    ink, gray, rule = c["text_primary"], c["text_secondary"], c["panel_border"]
    teal = c["fork_fg"]
    times = list(accumulate((s.seconds for s in scenes), initial=0.0))
    duration = times[-1]
    svg = [
        """<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 920 460"
    width="920" height="460" role="img" aria-labelledby="title desc">
<title id="title">DFS parsing with %merge Name</title>
<desc id="desc">The parser saves a checkpoint at x in f(x);, reduces x as a variable
and as a type, merges the two Name values and builds the call once.</desc>
<style>
.ui { font-family: -apple-system, BlinkMacSystemFont, "Segoe UI", Helvetica, Arial, sans-serif }
.serif { font-family: "STIX Two Text", "Cambria Math", "Times New Roman", Georgia, serif; font-style: italic }
.mono { font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace }
</style>"""
    ]
    add = svg.append

    def show(start, end, content, delay=0):
        anim = build_discrete_visibility(times[start] + delay, times[end], duration)
        # The fallback for static viewers is the completed call.
        add(f'<g opacity="{int(end == len(scenes))}">{anim}{content}</g>')

    def animate(attr, values):
        # Ease into each pose and hold it while the explanation is visible.
        keys, track = [0.0], [values[0]]
        for i in range(1, len(values)):
            t = times[i]
            keys.extend((t, t + min(0.57, scenes[i].seconds * 0.55)))
            track.extend((values[i - 1], values[i]))
        keys.append(duration)
        track.append(values[-1])
        return build_spline_animate(attr, keys, track, [EASE_STD] * (len(keys) - 1), duration) or ""

    def move(name, content, points, start, end):
        coords = [f"{x} {y}" for x, y in points]
        trans = animate("transform", coords).replace(
            '<animate attributeName="transform"',
            '<animateTransform type="translate" attributeName="transform"',
        )
        alpha = [str(int(start <= i < end)) for i in range(len(scenes))]
        add(
            f'<g id="{name}" opacity="{alpha[-1]}" transform="translate({coords[-1]})">'
            f"{trans}{animate('opacity', alpha)}{content}</g>"
        )

    add(box(0, 0, 920, 460, c["canvas_bg"], radius=8))
    add(box(1, 1, 918, 55, c["header_bg"], radius=7))
    add(f'<path d="M0 56H920 M656 0V460 M674 263H902 M674 350H902 M20 360H636" stroke="{rule}"/>')
    for x, y, label in [
        (20, 32, "Input"),
        (20, 78, "DFS stack and checkpoints"),
        (674, 78, "Grammar"),
        (674, 284, "Step detail"),
        (674, 371, "Legend"),
        (20, 394, "Name value"),
    ]:
        add(text(x, y, label, gray, 11.5, weight=500))

    centers, width = compute_token_cell_centers(len(INPUT) + 1)
    for j, symbol in enumerate(INPUT + EOF_SYMBOL):
        x = centers[j]
        for status in ("tok", "tok_la", "tok_consumed"):
            indices = []
            for i, scene in enumerate(scenes):
                pos = scene.step.pos_after if i in (3, 6) else scene.step.action_lookahead_index
                if ("tok" if j > pos else "tok_la" if j == pos else "tok_consumed") == status:
                    indices.append(i)
            if not indices:
                continue
            content = box(x - width / 2, 13, width, 26, c[status + "_bg"], c[status + "_border"])
            content += text(x, 31, symbol, c[status + "_fg"], 14, "mono", "middle", 600)
            if status == "tok_la":
                content += f'<path d="M{x - 4} 47l4 -5 4 5Z" fill="{c["tok_la_border"]}"/>'
            show(indices[0], indices[-1] + 1, content)

    # Show the span independently from the lookahead. The cursor remains
    # on ')' throughout the two reductions and the merge.
    x = centers[2]
    show(
        3,
        10,
        box(x - width / 2, 13, width, 26, c["fork_bg"], c["fork_border"])
        + text(x, 31, "x", teal, 14, "mono", "middle", 600)
        + text(x, 51, "[2, 3)", teal, 10, "mono", "middle"),
    )

    for i, scene in enumerate(scenes):
        color = c[scene.color + "_fg"]
        panel = f'<circle cx="678" cy="28" r="3.7" fill="{color}"/>'
        panel += text(690, 33, scene.title, color, 14, weight=600)
        panel += text(902, 32, f"{i + 1}/{len(scenes)}", gray, 11, "mono", "end")
        for n, line in enumerate(scene.detail):
            panel += text(674, 308 + n * 20, line, gray if n else ink, 12)
        if scene.rule:
            y = 101 + 25 * (scene.rule - 1) + (9 if scene.rule == MERGE_ROW else 0)
            panel += box(668, y - 15, 240, 22, c[scene.color + "_bg"])
            panel += box(668, y - 12, 3, 16, color, radius=1)
        stack = "  ".join(n.label for n in stack_chain(scene.step.head_after))
        panel += text(20, 440, f"Stack   [ {stack} ]", gray, 12, "mono")
        status = (
            "1 checkpoint"
            if 3 <= i < 6
            else "1 candidate on hold"
            if 6 <= i < 8
            else "2 matching candidates"
            if i == 8
            else "1 merged value"
            if i >= 9
            else "1 branch"
        )
        panel += text(636, 78, status, teal if 3 <= i <= 9 else gray, 11.5, "mono", "end")
        show(i, i + 1, panel)

    for prod in RULES:
        y = 101 + 25 * (prod.index - 1)
        add(text(674, y, f"{prod.index}.", gray, 11, "mono"))
        add(text(697, y, prod.lhs, c["nonterm_text"], 15, "serif", weight=700))
        add(text(744, y, "→", gray, 14))
        for sym, x in zip(prod.rhs, [768, 786, 805, 856, 876]):
            if sym.isalpha() and sym[0].isupper():
                add(text(x, y, sym, c["nonterm_text"], 15, "serif", weight=700))
            else:
                add(text(x, y, sym, c["term_text"], 13, "mono", weight=600))
    add(text(675, 235, "%merge Name", teal, 14, "mono", weight=700))
    add(text(675, 252, "Join the two lists of readings.", gray, 11.5))
    for j, (label, kind) in enumerate(
        [
            ("Terminal", "term"),
            ("Reduction", "nonterm"),
            ("Checkpoint", "cp"),
            ("Merged node", "fork"),
        ]
    ):
        x, y = 682 + (j % 2) * 113, 395 + (j // 2) * 28
        if kind == "cp":
            add(box(x - 10, y - 7, 20, 14, c["fork_bg"], c["fork_border"], 3))
            add(text(x, y + 3, "CP", teal, 9, "mono", "middle", 600))
        elif kind == "term":
            add(box(x - 7, y - 7, 14, 14, c["term_fill"], c["term_stroke"], 3))
        else:
            color = teal if kind == "fork" else c["nonterm_stroke"]
            add(f'<ellipse cx="{x}" cy="{y}" rx="9" ry="7" stroke="{color}" fill="none"/>')
            if kind == "fork":
                add(f'<ellipse cx="{x}" cy="{y}" rx="6" ry="4" stroke="{teal}" fill="none"/>')
        add(text(x + 17, y + 4, label, gray, 11.5))

    # Persistent nodes have one track each. In particular, shifting ')' and
    # ';' after the join never creates a second copy of the call prefix.
    end = len(scenes)

    def track(initial, changes):
        points = []
        for i in range(end):
            initial = changes.get(i, initial)
            points.append(initial)
        return points

    poses = {
        "f": track(
            (328, 209),
            {
                1: (276, 209),
                2: (218, 209),
                4: (177, 170),
                5: (141, 152),
                6: (85, 152),
                9: (151, 152),
                12: (103, 189),
            },
        ),
        "open": track(
            (380, 209),
            {
                2: (328, 209),
                4: (261, 170),
                5: (224, 152),
                6: (161, 152),
                9: (226, 152),
                12: (199, 189),
            },
        ),
        "x1": track(
            (438, 209), {4: (391, 265), 5: (367, 312), 6: (273, 312), 9: (265, 312), 12: (265, 327)}
        ),
        "var": track((391, 170), {5: (367, 231), 6: (273, 231), 9: (265, 231), 12: (265, 260)}),
        "lhs": track((367, 152), {6: (273, 152), 9: (328, 152), 12: (328, 189)}),
        "x2": track((462, 152), {7: (462, 247), 8: (462, 312), 9: (391, 312), 12: (391, 327)}),
        "type": track((462, 152), {8: (462, 231), 9: (391, 231), 12: (391, 260)}),
        "rhs": track((462, 152), {9: (328, 152), 12: (328, 189)}),
        "close": track((430, 152), {12: (457, 189)}),
        "semi": track((505, 152), {12: (553, 189)}),
        "call": [(328, 115)] * end,
    }

    def edge(a, b, start, stop, color, arch=False):
        paths = []
        for (x, y), (u, v) in zip(poses[a], poses[b]):
            lift = 66 if arch else 0
            paths.append(f"M{x} {y} Q{(x + u) / 2} {(y + v) / 2 - lift * 2} {u} {v}")
        alpha = [str(int(start <= i < stop)) for i in range(end)]
        add(
            f'<path d="{paths[-1]}" fill="none" stroke="{c[color]}" stroke-width="1.6" '
            f'opacity="{alpha[-1]}">{animate("d", paths)}{animate("opacity", alpha)}</path>'
        )

    for a, b, start, stop in [
        ("f", "open", 1, 12),
        ("open", "x1", 2, 4),
        ("open", "var", 4, 5),
        ("open", "lhs", 5, 6),
        ("open", "lhs", 9, 12),
        ("lhs", "close", 10, 12),
        ("close", "semi", 11, 12),
    ]:
        edge(a, b, start, stop, "spine_edge")
    for j, node in enumerate(("x2", "type", "rhs")):
        edge("open", node, 6 + j, 7 + j, "branch_edge", arch=True)
    for a, b, start in [("var", "x1", 4), ("lhs", "var", 5), ("type", "x2", 7), ("rhs", "type", 8)]:
        edge(a, b, start, end, "tree_edge")
    for child in ("f", "open", "lhs", "close", "semi"):
        edge("call", child, 12, end, "tree_edge")

    for key, label, start in [
        ("f", "f", 0),
        ("open", "(", 1),
        ("x1", "x", 2),
        ("x2", "x", 6),
        ("close", ")", 10),
        ("semi", ";", 11),
    ]:
        shape = box(-17, -17, 34, 34, c["term_fill"], c["term_stroke"], 6, 1.5)
        shape += text(0, 5, label, c["term_text"], 16, "mono", "middle", 600)
        move(key, shape, poses[key], start, end)
    for key, label, start, stop in [
        ("var", "Var", 4, end),
        ("type", "Type", 7, end),
        ("lhs", "Name", 5, 9),
        ("rhs", "Name", 8, 9),
        ("call", "Call", 12, end),
    ]:
        shape = (
            f'<ellipse rx="34" ry="20" fill="{c["nonterm_fill"]}" '
            f'stroke="{c["nonterm_stroke"]}" stroke-width="1.6"/>'
        )
        shape += text(0, 5, label, c["nonterm_text"], 16, "serif", "middle", 700)
        move(key, shape, poses[key], start, stop)

    merged = (
        f'<ellipse rx="41" ry="24" fill="{c["fork_bg"]}" stroke="{teal}" stroke-width="1.7"/>'
        f'<ellipse rx="36" ry="19" fill="none" stroke="{c["fork_border"]}"/>'
    )
    merged += text(0, 5, "Name", teal, 16, "serif", "middle", 700)
    move("packed", merged, poses["lhs"], 9, end)
    cp = box(-20, -10, 40, 20, c["fork_bg"], c["fork_border"], 4)
    cp += text(0, 4, "CP1", teal, 11, "mono", "middle", 700)
    move("cp1", cp, [(x, y + 31) for x, y in poses["x1"]], 3, 6)
    show(
        6,
        9,
        f'<path d="M178 152H238" stroke="{c["tree_edge"]}" stroke-dasharray="4 4"/>'
        + box(244, 182, 58, 18, c["canvas_bg"])
        + text(273, 195, "on hold", gray, 11, "mono", "middle"),
        delay=0.57,
    )
    show(9, 12, text(328, 110, "Name [2, 3)", teal, 12, "mono", "middle", 600), delay=0.57)

    # Keep the interpretations visible through the join and parent reduction.
    show(0, 5, text(328, 394, "Waiting for Name", c["text_muted"], 12, "mono", "middle"))
    readings = [
        ("variable", 5, 246, 292, 50, "lhs"),
        ("type", 8, 462, 384, 34, "rhs"),
    ]
    for _, start, x, _, half, binding in readings:
        show(
            start,
            9,
            text(x - half - 48, 394, binding, gray, 12, "mono")
            + text(x - half, 394, "[", ink, 15, "mono", "middle")
            + text(x + half, 394, "]", ink, 15, "mono", "middle"),
        )
    show(9, end, box(215, 370, 226, 39, c["fork_bg"], c["fork_border"], 7))
    show(
        9,
        end,
        "".join(
            text(x, 394, char, teal, 15, "mono", "middle", 600)
            for x, char in [(237, "["), (342, ","), (419, "]")]
        ),
        delay=0.57,
    )
    for label, start, x, dest, _, _ in readings:
        move(
            "value-" + label,
            text(0, 0, f'"{label}"', ink, 14, "mono", "middle", 600),
            track((x, 394), {9: (dest, 394)}),
            start,
            end,
        )
    add(
        f'<rect x="3" y="457" width="914" height="2" fill="{c["progress_fill"]}">'
        f'<animate attributeName="width" values="0;914" dur="{fmt_num(duration)}s" repeatCount="indefinite"/></rect>'
    )
    add(box(0.5, 0.5, 919, 459, "none", c["canvas_border"], 8))
    add("</svg>")
    return "\n".join(svg) + "\n"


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
