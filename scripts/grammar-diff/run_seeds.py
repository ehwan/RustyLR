#!/usr/bin/env python3
"""Run a batch of grammar comparisons, printing each seed before Cargo starts."""

import argparse
import os
from pathlib import Path
import secrets
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[2]
CARGO = ["cargo", "run", "--quiet", "--manifest-path", "scripts/grammar-diff/Cargo.toml"]
FIXED = (42, 17)
RANDOM_COUNTS = {"fixed": 0, "pr": 2, "nightly": 32}


def seeds(mode):
    if mode != "nightly":
        yield from FIXED
    used = set(FIXED)
    for _ in range(RANDOM_COUNTS[mode]):
        seed = secrets.randbits(64)
        while seed in used:
            seed = secrets.randbits(64)
        used.add(seed)
        yield seed


def run(mode):
    failed = []
    for seed in seeds(mode):
        print(f"Running GRAMMAR_SEED={seed}", flush=True)
        env = dict(os.environ, GRAMMAR_SEED=str(seed))
        env.pop("GRAMMAR_DIFF_FILE", None)
        result = subprocess.run(CARGO, cwd=ROOT, env=env)
        if result.returncode:
            failed.append(seed)
            print(f"Failed GRAMMAR_SEED={seed} (exit {result.returncode})", flush=True)

    if failed:
        revision = os.environ.get("GITHUB_SHA", "the same revision")
        print(f"Reproduce from the repository root at {revision}", file=sys.stderr)
        for seed in failed:
            print(f"GRAMMAR_SEED={seed} {' '.join(CARGO)}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("mode", choices=RANDOM_COUNTS)
    sys.exit(run(parser.parse_args().mode))
