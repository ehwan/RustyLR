"""Generate the README plot from the CPU medians, with no plotting dependencies."""
from math import ceil, floor, log2
from pathlib import Path
import sys
from report import read

ROWS = [
    ("Arithmetic", "calc_u8", "flat_long_expr"),
    ("JSON array", "json", "large_array_50kb"),
    ("SQL queries", "large_dsl_sparse", "sql_queries"),
    ("Error recovery", "error_recovery", "burst_errors"),
    ("Program AST", "ast_lang", "ast_program"),
    ("429 expression values", "ambiguous_glr", "ambig_expr_medium"),
    ("256 declaration parses", "c_ambig_glr", "ambig_decls_8"),
]


def chart(data):
    ink, muted, blue, rust = "#102B45", "#435D76", "#1169A8", "#AC430B"
    svg = ['<svg xmlns="http://www.w3.org/2000/svg" width="1020" height="493" viewBox="0 0 1020 493" role="img" aria-labelledby="title desc">',
           '<title id="title">Generated parser times for seven inputs</title>',
           '<desc id="desc">Microseconds per input and log-scale ratios to Bison. Left of one means faster. RustyLR uses batch input at balanced and speed levels.</desc>',
           '<rect width="1020" height="493" rx="14" fill="#F7FAFD"/>',
           '<g font-family="DejaVu Sans,Arial,sans-serif">']

    def text(x, y, label, size=16, color=ink, weight=400, anchor="start"):
        svg.append(f'<text x="{x}" y="{y}" fill="{color}" font-size="{size}" font-weight="{weight}" text-anchor="{anchor}">{label}</text>')

    def line(y):
        svg.append(f'<path d="M24 {y}H996" stroke="#CBD8E5"/>')

    text(25, 38, "Generated parsers   /   Time per input", 24, ink, 700)
    text(25, 67, "Microseconds per parse   ·   RustyLR batch input   ·   Lower is faster", 17, muted)
    line(86)
    text(25, 113, "INPUT", 14, muted, 700)
    for x, label, color in [(349, "Bison", ink), (464, "● Balanced", blue), (562, "◆ Speed", rust)]:
        text(x, 113, label, 16, color, 700, "end")
    text(600, 113, "Time relative to Bison   ·   Log scale", 15, muted, 700)
    line(127)
    points = [data[g, k] for _, g, k in ROWS]
    ratios = [log2(t[m]/t["bison"]) for t in points for m in ("batch", "speed")]
    lo, hi = min(-2, floor(min(ratios))), max(1, ceil(max(ratios)))

    def pos(value):
        return 607 + (value-lo)*363/(hi-lo)

    for i in range(lo, hi+1):
        x = pos(i)
        color = "#516C82" if i == 0 else "#D7E2EB"
        text(x, 151, f"{2**i:g}×", 13, muted, 700 if i == 0 else 400, "middle")
        svg.append(f'<path d="M{x} 163V466" stroke="{color}" stroke-width="{2 if i==0 else 1}"/>')
    for i, ((name, _, _), t) in enumerate(zip(ROWS, points)):
        y = 187 + i*43
        text(25, y+6, name, 17)
        for x, mode, color in [(349, "bison", ink), (464, "batch", blue), (562, "speed", rust)]:
            text(x, y+6, f"{t[mode]/1000:,.3f}", 17, color, 400, "end")
        x, z = (pos(log2(t[m]/t["bison"])) for m in ("batch", "speed"))
        svg.append(f'<path d="M{x} {y-6}L{z} {y+6}" stroke="#9EB5C8" stroke-width="2"/>')
        svg.append(f'<circle cx="{x}" cy="{y-6}" r="5.3" fill="{blue}"/>')
        svg.append(f'<path d="M{z} {y-1}l7 7 -7 7 -7 -7Z" fill="{rust}"/>')
    return "\n".join(svg + ["</g>", "</svg>", ""])


if __name__ == "__main__":
    path = Path(sys.argv[1])
    path.with_name("comparison.svg").write_text(chart(read(path)[0]))
