"""Select CI work for a pull request or main push, using the complete Git diff."""
import json
import os
from pathlib import Path
import subprocess
import sys


NATIVE_VERIFIER = ("rusty_lr_parser/src/verify.rs", "rusty_lr_parser/src/grammar/verification",
                   "rusty_lr_core/src/parser/nondeterministic/dfs/verification")


def site_input(path):
    # build_samples.py bundles every tracked grammar. The WASM crate imports
    # the CLI's playground module and depends on the parser and core crates.
    if path.endswith(".rustylr"):
        return True
    if path.endswith((".md", ".png", ".test.js", ".cjs", "/tests.rs")) or "/tests/" in path:
        return False
    if path.startswith(NATIVE_VERIFIER):
        return False
    return (path.startswith(("playground/wasm/", "rusty_lr_executable/src/playground/",
                             "rusty_lr_parser/src/", "rusty_lr_core/src/"))
            or path in {"rusty_lr_core/Cargo.toml", "rusty_lr_parser/Cargo.toml",
                        "rusty_lr_core/build.rs", "rusty_lr_parser/build.rs",
                        "playground/build_samples.py", "playground/build_wasm.py",
                        "playground/guided.json", ".github/workflows/playground.yml"}
            or (path.startswith("playground/") and path.endswith((".css", ".html", ".js"))))


def scopes(paths, *, push, verified):
    ci = bool(paths & {".github/workflows/bootstrap-test.yml", "scripts/ci.py", "scripts/test_ci.py"})
    site = any(map(site_input, paths))
    workspace = any(
        path in {"Cargo.toml", "Cargo.lock", "rustfmt.toml", "rust-toolchain.toml"}
        or path.startswith(".cargo/")
        or (path.startswith(("rusty_lr/", "rusty_lr_", "example/", "benchmark/"))
            and not path.endswith((".md", ".png")))
        for path in paths
    )
    bootstrap = workspace or any(
        path.startswith(("verification/", "scripts/diff/", "scripts/grammar-diff/",
                         "scripts/compatibility/")) and not path.endswith(".md")
        or path in {"scripts/bootstrap_test.sh", "scripts/check_compatibility.py",
                    "README.md", "example/diagnostics/README.md"}
        for path in paths
    )
    msrv = workspace or bool(paths & {"scripts/release.py", "scripts/test_release.py",
                                      "playground/wasm/Cargo.toml", "playground/wasm/Cargo.lock"})
    playground = site or any(
        path.startswith(("playground/", "rusty_lr_executable/src/browser/",
                         "rusty_lr_executable/src/console/")) and not path.endswith((".md", ".png"))
        # The ignored certificate tests run only in the Playground job.
        or path.startswith(NATIVE_VERIFIER)
        or (path.startswith("verification/") and path.endswith((".lean", "lean-toolchain", "lakefile.toml",
                                                               "lake-manifest.json")))
        or path in {"rusty_lr_executable/tests/playground.rs", "rusty_lr_executable/tests/browser.rs",
                    "rusty_lr_executable/src/console.rs", "rusty_lr_executable/src/arg.rs",
                    "rusty_lr_executable/src/main.rs", "rusty_lr_executable/Cargo.toml"}
        for path in paths
    )
    packaging = any(path.startswith("scripts/dist/") or path in {
        ".github/workflows/release.yml", "verification/verify_bundle.py", "verification/lean-toolchain"
    } for path in paths)
    test = not (push and verified)
    return {
        "bootstrap": test and (ci or bootstrap),
        "msrv": test and (ci or msrv),
        "playground": test and (ci or playground),
        "packaging": test and (ci or packaging),
        "publish": push and site,
    }


def api(endpoint):
    return json.loads(subprocess.check_output(["gh", "api", endpoint], timeout=30))


def verified_merge(event):
    # A commit message or a PR that merely contains this commit is insufficient.
    # A merged PR's merge_commit_sha is also the final SHA for squash and rebase.
    repo = event["repository"]["full_name"]
    after = event["after"]
    if event.get("forced") or event.get("created"):
        return False
    try:
        for pr in api(f"repos/{repo}/commits/{after}/pulls"):
            base = pr["base"]
            if (pr["merged_at"] and pr["merge_commit_sha"] == after
                    and base["ref"] == "main" and base["repo"]["full_name"] == repo
                    and base["sha"] == event["before"]):
                head = pr["head"]["sha"]
                checks = api(f"repos/{repo}/commits/{head}/check-runs?check_name=CI%20required")
                latest = max((c for c in checks["check_runs"] if c["app"]["slug"] == "github-actions"),
                             key=lambda c: c["id"], default=None)
                if not latest or latest["conclusion"] != "success":
                    return False
                # A merge on a changed base may include code the PR never tested.
                tree = api(f"repos/{repo}/git/commits/{head}")["tree"]["sha"]
                return tree == subprocess.check_output(["git", "rev-parse", "HEAD^{tree}"], text=True).strip()
    except (OSError, subprocess.SubprocessError, ValueError, KeyError, TypeError) as error:
        print(f"Cannot confirm PR checks ({error}). Running push checks.")
    return False


def changed(base, head):
    # Include both names of renames, even for large diffs and paths with newlines.
    names = subprocess.check_output(["git", "diff", "--name-only", "--no-renames", "-z", base, head, "--"])
    return set(os.fsdecode(name) for name in names.split(b"\0") if name)


def select():
    event = json.loads(Path(os.environ["GITHUB_EVENT_PATH"]).read_text())
    push = os.environ["GITHUB_EVENT_NAME"] == "push"
    # Use the first parent of the actual test merge, even if main advanced
    # between the pull_request event and creation of the merge ref.
    base = event["before"] if push else "HEAD^1"
    verified = push and verified_merge(event)
    try:
        paths = changed(base, "HEAD")
    except subprocess.CalledProcessError:
        if not push:
            raise
        # A force push can make the old commit unreachable.
        print("Cannot compare the previous main revision. Run all checks and rebuild the site.")
        paths = {".github/workflows/bootstrap-test.yml", ".github/workflows/playground.yml"}
    flags = scopes(paths, push=push, verified=verified)
    print(f"{len(paths)} changed paths. Verified PR merge: {verified}. Selected work: {flags}")
    return dict(flags, test=not verified)


if __name__ == "__main__":
    if sys.argv[1:] == ["--site-current"]:
        flags = {"current": not any(map(site_input, changed(os.environ["GITHUB_SHA"], "HEAD")))}
    else:
        flags = select()
    with open(os.environ["GITHUB_OUTPUT"], "a") as outputs:
        for name, flag in flags.items():
            print(f"{name}={str(flag).lower()}", file=outputs)
