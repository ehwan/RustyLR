#!/usr/bin/env python3
"""Reduce a seeded grammar-diff mismatch and replay the saved case."""

import argparse
import json
import os
from pathlib import Path
import re
import subprocess
import tempfile

MANIFEST = Path(__file__).with_name("Cargo.toml")


def probe(seed, config, word, grammar=None):
    env = dict(os.environ, GRAMMAR_SEED=str(seed))
    env.pop("GRAMMAR_DIFF_FILE", None)
    if grammar is not None:
        env["GRAMMAR_DIFF_FILE"] = str(grammar.resolve())
    result = subprocess.run(
        ["cargo", "run", "--quiet", "--manifest-path", MANIFEST, "--",
         "--probe", config, word],
        env=env, capture_output=True, encoding="utf-8",
    )
    if result.returncode:
        raise RuntimeError(result.stderr)
    signature, source = result.stdout.split("\n", 1)
    if grammar is not None and source != grammar.read_text(encoding="utf-8"):
        raise RuntimeError("probe used a different grammar")
    return signature, source, result.stderr


def productions(source):
    # Only the seed generator's template. Its actions contain neither a
    # vertical bar nor a semicolon at the end of a line.
    header, rules = source.split("\n\n", 1)
    items = []
    for rule in rules.removesuffix(";\n").split(";\n"):
        lhs, rhs = rule.split(":", 1)
        items.extend((lhs.strip(), alt.strip()) for alt in rhs.split("|"))
    return header, items


def prune(items):
    # Removing an alternative can disconnect entire levels. Keep the
    # original action IDs and relative order of all reachable productions.
    reachable = {"Root"}
    while True:
        before = len(reachable)
        for lhs, alt in items:
            if lhs.partition("(")[0] in reachable:
                reachable.update(re.findall(r"\b[A-Z]\w*", alt.partition("{")[0]))
        if len(reachable) == before:
            break
    if not reachable.issubset({lhs.partition("(")[0] for lhs, _ in items}):
        return None
    return [(lhs, alt) for lhs, alt in items if lhs.partition("(")[0] in reachable]


def render(header, items):
    rules = {}
    for lhs, alt in items:
        rules.setdefault(lhs, []).append(alt)
    return header + "\n\n" + "".join(
        lhs + ": " + "\n    | ".join(alts) + ";\n" for lhs, alts in rules.items()
    )


def shorter(word):
    for size in range(len(word), 0, -1):
        for i in range(len(word) - size + 1):
            yield word[:i] + word[i + size:]


def reduce_case(source, word, signature, check):
    header, items = productions(source)

    def preserves(candidate, text):
        try:
            return check(candidate, text) == signature
        except RuntimeError:
            # Grammar errors, build failures and panics are never witnesses.
            return False

    while True:
        text = next((s for s in shorter(word) if preserves(source, s)), None)
        if text is not None:
            word = text
            continue

        # An earlier deletion may become possible after a later one.
        before = items
        for item in before:
            if item not in items:
                continue
            remaining = items.copy()
            remaining.remove(item)
            remaining = prune(remaining)
            if remaining:
                candidate = render(header, remaining)
                if preserves(candidate, word):
                    items, source = remaining, candidate
        if items == before:
            return source, word


def minimize(seed, config, word, directory):
    signature, source, _ = probe(seed, config, word)
    if signature == "match":
        raise SystemExit("The original case has no mismatch.")
    comparison = "oracle vs all parsers" if config == "oracle" else f"none_sparse vs {config}"
    print(f"{comparison}: {signature} on {word!r}", flush=True)
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp) / "candidate.rustylr"

        def check(candidate, text):
            if not path.exists() or path.read_text(encoding="utf-8") != candidate:
                path.write_text(candidate, encoding="utf-8")
            return probe(seed, config, text, path)[0]

        reduced, text = reduce_case(source, word, signature, check)
        if check(reduced, text) != signature:
            raise SystemExit("Could not reproduce the reduced mismatch.")
    directory.mkdir()
    (directory / "grammar.rustylr").write_text(reduced, encoding="utf-8")
    case = dict(seed=seed, config=config, original_input=word, input=text, signature=signature)
    (directory / "case.json").write_text(
        json.dumps(case, indent=2, ensure_ascii=False) + "\n", encoding="utf-8"
    )
    print(f"{len(productions(source)[1])} -> {len(productions(reduced)[1])} productions")
    print(f"Saved {text!r} in {directory}")


def replay(directory):
    case = json.loads((directory / "case.json").read_text(encoding="utf-8"))
    signature, _, details = probe(
        case["seed"], case["config"], case["input"], directory / "grammar.rustylr"
    )
    print(details, end="")
    if signature != case["signature"]:
        raise SystemExit(f"Expected {case['signature']}, got {signature}")
    print(f"Reproduced {signature} on {case['input']!r}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="command", required=True)
    reduce = commands.add_parser("reduce")
    reduce.add_argument("seed", type=int)
    reduce.add_argument("config", help="parser configuration or oracle for a shared failure")
    reduce.add_argument("word")
    reduce.add_argument("directory", type=Path)
    commands.add_parser("replay").add_argument("directory", type=Path)
    args = parser.parse_args()
    try:
        if args.command == "reduce":
            if args.directory.exists():
                parser.error("output directory already exists")
            minimize(args.seed, args.config, args.word, args.directory)
        else:
            replay(args.directory)
    except (RuntimeError, OSError) as error:
        parser.exit(1, f"{error}\n")


if __name__ == "__main__":
    main()
