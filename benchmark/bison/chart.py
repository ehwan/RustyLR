"""Render paired parsing times from the same CPU and layout medians as results.md."""
from math import ceil, floor, log10
from pathlib import Path
import sys
from report import read

# Keep the same inputs across runs even when their relative timings change.
CASES = [
    ("JSON escapes", "json", "edge_escapes"),
    ("Repetition", "repetition_stress", "valueless_t_star_10k"),
    ("Arithmetic", "calc_u8", "flat_long_expr"),
    ("SQL queries", "large_dsl_sparse", "sql_queries"),
    ("Program AST", "ast_lang", "ast_program"),
    ("429 results", "ambiguous_glr", "ambig_expr_medium"),
]
SERIES = [("bison", "GNU Bison", "#56789D"), ("speed", "RustyLR", "#D65A24")]


def chart(path):
    data, _, layouts = read(path)
    basis = "Native layout" if len(layouts) == 1 else f"{len(layouts)} code layouts"
    times = [[data[g, k][mode] / 1000 for mode, _, _ in SERIES] for _, g, k in CASES]
    # A common linear scale with six intervals and headroom for value labels.
    unit = max(map(max, times)) / 6
    magnitude = 10 ** floor(log10(unit))
    tick = ceil(unit / magnitude) * magnitude
    left, bottom, height, group = 70, 366, 264, 154
    right = left + group * len(CASES)
    svg = [
        '<svg xmlns="http://www.w3.org/2000/svg" width="1020" height="422" viewBox="0 0 1020 422" role="img" aria-labelledby="title desc">',
        '<title id="title">Parsing time in microseconds per input</title>',
        f'<desc id="desc">{basis}. Bison on the left and RustyLR speed-mode batch parsing on the right of each pair. Lower is faster.</desc>',
        '<rect width="1020" height="422" fill="white"/>',
        '<g font-family="DejaVu Sans,Arial,sans-serif" fill="#182C40">',
    ]

    def text(x, y, value, size=17, anchor="middle", weight=400):
        svg.append(f'<text x="{x}" y="{y}" font-size="{size}" font-weight="{weight}" text-anchor="{anchor}">{value}</text>')

    text(30, 43, "Time per parse (µs)", 23, "start", 700)
    text(309, 42, f"{basis} · Lower is faster", 17, "start")
    for x, (_, name, color) in zip([686, 860], SERIES):
        svg.append(f'<rect x="{x}" y="26" width="17" height="17" fill="{color}"/>')
        text(x + 26, 41, name, 18, "start", 600)

    for i in range(7):
        y = bottom - height * i // 6
        stroke = "#DCE4EB" if i else "#8496A8"
        svg.append(f'<path d="M{left} {y}H{right}" stroke="{stroke}"/>')
        text(left - 13, y + 5, f"{i*tick:g}", 15, "end")

    for i, ((label, _, _), values) in enumerate(zip(CASES, times)):
        center = left + (i + 0.5) * group
        for x, us, (_, _, color) in zip([center - 26, center + 26], values, SERIES):
            h = height * us / (6 * tick)
            svg.append(f'<rect x="{x-22}" y="{bottom-h:.2f}" width="44" height="{h:.2f}" fill="{color}"/>')
            text(x, round(bottom - h - 9), f"{us:.1f}", 16, weight=600)
        text(center, bottom + 32, label)
    return "\n".join(svg + ["</g>", "</svg>", ""])


if __name__ == "__main__":
    path = Path(sys.argv[1])
    path.with_name("comparison.svg").write_text(chart(path))
