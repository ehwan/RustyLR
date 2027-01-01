#!/usr/bin/env python3
"""
RustyLR Release Manager Script
This script merges the functionality of bumping crate versions, running bootstrap tests,
and publishing crates to crates.io with strict verification steps.

WARNING:
  Since the version bumping step modifies Cargo.toml files in place, the git working tree
  will be dirty. It is highly recommended to pass '--allow-dirty' to 'publish' or 'all' commands.

Usage:
  python3 scripts/release.py msrv
  python3 scripts/release.py bump
  python3 scripts/release.py publish [cargo_publish_args...]
  python3 scripts/release.py publish --allow-dirty
  python3 scripts/release.py all [cargo_publish_args...]
  python3 scripts/release.py all --dry-run
  python3 scripts/release.py all --allow-dirty
  python3 scripts/release.py all --allow-dirty --vsix minor
  python3 scripts/release.py vsix [patch|minor] [--dry-run]

Install the minimum Rust toolchain before running these commands (see CONTRIBUTING.md).
Both publish and all run the same MSRV checks before publishing. With
--dry-run they work on temporary copies of tracked files and run Cargo's
publish checks without uploading, committing or tagging. See CONTRIBUTING.md.
"""

import argparse
import json
import os
import re
import sys
import subprocess
import shutil
import tempfile
import zipfile
from pathlib import Path

VSCODE_DIR = Path("editors/vscode-rustylr")
VSCE_PACKAGE = "@vscode/vsce@4.1.1"
MSRV = "1.101"
MSRV_CARGO = ["cargo", f"+{MSRV}.0"]
COMPARISON_MANIFESTS = ("benchmark/bison/Cargo.toml", "benchmark/lalrpop/Cargo.toml")
REAL_MANIFEST = "benchmark/real/Cargo.toml"
# The WASM adapter is not released. Only its local dependencies change versions.
WASM_MANIFEST = "playground/wasm/Cargo.toml"
LOCKED_MANIFESTS = (*COMPARISON_MANIFESTS, WASM_MANIFEST)

# The publishing order of packages based on internal dependencies
PUBLISH_ORDER = [
    "rusty_lr_core",
    "rusty_lr_parser",
    "rusty_lr_derive",
    "rusty_lr_buildscript",
    "rusty_lr_executable",
    "rusty_lr"
]

# ==============================================================================
# INTENT 1: Version Bumping
# Automatically increments the minor version by 1 and resets the patch version to 0
# for all workspace packages (excluding examples), updating all dependency versions
# and internal references dynamically.
# ==============================================================================

def workspace_packages(root_dir):
    # Cargo knows the workspace boundaries. In particular, don't bump third-party
    # manifests under benchmark/real/sources when the fixtures are installed.
    for manifest in ("Cargo.toml", *COMPARISON_MANIFESTS, REAL_MANIFEST):
        metadata = subprocess.check_output(
            MSRV_CARGO + ["metadata", "--format-version", "1", "--no-deps", "--manifest-path", manifest],
            cwd=root_dir,
        )
        yield from json.loads(metadata)["packages"]


def sync_real_lock(root_dir, versions, *, check):
    """Sync only local versions. Cargo resolution requires the optional Lua sources."""
    lock = Path(root_dir, REAL_MANIFEST).with_suffix(".lock")
    original = lock.read_text(encoding="utf-8")
    blocks = original.split("[[package]]")
    local = set()
    for i, block in enumerate(blocks[1:], 1):
        if "\nsource = " in block:
            continue
        entry = re.match(r'\nname = "([^"]+)"\nversion = "([^"]+)"', block)
        if not entry:
            sys.exit(f"Unexpected local package entry in {lock}")
        name = entry[1]
        if name in versions:
            local.add(name)
            blocks[i] = block[:entry.start(2)] + versions[name] + block[entry.end(2):]
    benchmark, _ = parse_package_info(Path(root_dir, REAL_MANIFEST))
    if benchmark not in local:
        sys.exit(f"Missing {benchmark} in {lock}")
    updated = "[[package]]".join(blocks)
    if updated != original:
        if check:
            sys.exit(f"Stale local package versions in {lock}")
        lock.write_text(updated, encoding="utf-8")


def parse_package_info(file_path):
    """Parse name and version from a Cargo.toml file under the [package] section."""
    with open(file_path, 'r', encoding='utf-8') as f:
        content = f.read()
        
    package_name = None
    package_version = None
    current_section = None
    
    for line in content.splitlines():
        line_stripped = line.strip()
        if line_stripped.startswith('[') and line_stripped.endswith(']'):
            current_section = line_stripped[1:-1].strip()
        elif current_section == 'package':
            if line_stripped.startswith('name'):
                parts = line_stripped.split('=', 1)
                package_name = parts[1].strip().strip('"').strip("'")
            elif line_stripped.startswith('version'):
                parts = line_stripped.split('=', 1)
                package_version = parts[1].strip().strip('"').strip("'")
                
    return package_name, package_version

def calculate_bumped_version(version_str):
    """Increment minor version by 1 and set patch version to 0 (e.g., 3.36.0 -> 3.37.0)."""
    parts = version_str.split('.')
    if len(parts) >= 2:
        major = parts[0]
        minor = int(parts[1])
        return f"{major}.{minor + 1}.0"
    return version_str

def update_vscode_extension_server_version(root_dir, old_version, new_version):
    """Update the VSCode extension required rustylr server version."""
    package_json_path = Path(root_dir, VSCODE_DIR, "package.json")
    
    if os.path.exists(package_json_path):
        with open(package_json_path, 'r', encoding='utf-8') as f:
            package_content = f.read()
            
        updated_package = False
        server_pattern = r'("requiredServerVersion"\s*:\s*")[^"]+(")'
        if re.search(server_pattern, package_content):
            package_content = re.sub(server_pattern, rf'\g<1>{new_version}\g<2>', package_content)
            updated_package = True
            print(
                f"Updated VSCode extension requiredServerVersion in "
                f"{os.path.relpath(package_json_path, root_dir)}: {old_version} -> {new_version}"
            )
        else:
            print(
                f"Warning: Could not find requiredServerVersion in "
                f"{os.path.relpath(package_json_path, root_dir)}"
            )
            
        if updated_package:
            with open(package_json_path, 'w', encoding='utf-8') as f:
                f.write(package_content)
    else:
        print(f"Warning: {package_json_path} does not exist.")

def version_to_tuple(version):
    parts = version.split('.')
    if len(parts) < 3:
        return None
    return f"({parts[0]}, {parts[1]}, {parts[2]})"

def update_named_tuple(content, name, new_tuple):
    """Update a version tuple assigned to a constant or returned from a zero-argument function."""
    tuple_pattern = r'\(\s*\d+\s*,\s*\d+\s*,\s*\d+\s*\)'
    const_pattern = (
        rf'((?:pub(?:\s*\([^)]*\))?\s+)?const\s+{re.escape(name)}\s*:\s*'
        rf'(?:Version|\(\s*usize\s*,\s*usize\s*,\s*usize\s*\))\s*=\s*){tuple_pattern}'
    )
    if re.search(const_pattern, content):
        return re.sub(const_pattern, rf'\g<1>{new_tuple}', content, count=1), True

    fn_pattern = (
        rf'((?:pub(?:\s*\([^)]*\))?\s+)?fn\s+{re.escape(name)}\s*\(\)\s*->\s*'
        rf'\(\s*usize\s*,\s*usize\s*,\s*usize\s*\)\s*\{{\s*){tuple_pattern}'
    )
    if re.search(fn_pattern, content):
        return re.sub(fn_pattern, rf'\g<1>{new_tuple}', content, count=1), True

    return content, False

def update_named_version_tuple(root_dir, relative_path, name, new_version, label):
    new_tuple = version_to_tuple(new_version)
    if new_tuple is None:
        print(f"Warning: Could not parse version {new_version} for {label}")
        return

    file_path = os.path.join(root_dir, relative_path)
    if not os.path.exists(file_path):
        print(f"Warning: {file_path} does not exist.")
        return

    with open(file_path, 'r', encoding='utf-8') as f:
        content = f.read()

    content, updated = update_named_tuple(content, name, new_tuple)
    if updated:
        with open(file_path, 'w', encoding='utf-8') as f:
            f.write(content)
        print(f"Updated {label} in {relative_path} to {new_tuple}")
    else:
        print(f"Warning: Could not find {label} tuple in {relative_path}")

def update_generated_parser_version_tuples(root_dir, relative_path, package_map):
    """Keep checked-in generated parser version accessors synchronized during bump."""
    version_bindings = [
        ('rusty_lr_parser', '__rusty_lr_parser_version'),
        ('rustylr', '__rustylr_version'),
        ('rusty_lr', '__rusty_lr_version'),
    ]

    for package_name, function_name in version_bindings:
        package_info = package_map.get(package_name)
        if not package_info:
            continue
        update_named_version_tuple(
            root_dir,
            relative_path,
            function_name,
            package_info['new_version'],
            function_name,
        )
        
def run_bump(root_dir):
    """Bumps all project versions and updates their inter-dependencies."""
    print("=== STARTING VERSION BUMP ===")
    # Collect all three workspaces before editing any manifests.
    package_map = {}
    examples = Path(root_dir, "example").resolve()
    for package in workspace_packages(root_dir):
        file_path = package["manifest_path"]
        if examples in Path(file_path).resolve().parents:
            continue
        version = package["version"]
        package_map[package["name"]] = {
            "file_path": file_path,
            "old_version": version,
            "new_version": calculate_bumped_version(version),
        }

    print("\nPlanned version bumps:")
    for name, info in package_map.items():
        print(f"  {name}: {info['old_version']} -> {info['new_version']}")
        
    # Update Cargo.toml files (package version and dependencies)
    for name, info in package_map.items():
        file_path = info['file_path']
        old_ver = info['old_version']
        new_ver = info['new_version']
        
        with open(file_path, 'r', encoding='utf-8') as f:
            lines = f.readlines()
            
        new_lines = []
        current_section = None
        
        for line in lines:
            line_stripped = line.strip()
            if line_stripped.startswith('[') and line_stripped.endswith(']'):
                current_section = line_stripped[1:-1].strip()
                new_lines.append(line)
                continue
                
            # Update package version
            if current_section == 'package' and line_stripped.startswith('version'):
                pattern = rf'(version\s*=\s*")[^"]+(")'
                updated_line = re.sub(pattern, rf'\g<1>{new_ver}\g<2>', line)
                new_lines.append(updated_line)
                continue
                
            # Update dependency version if any workspace members are referenced
            updated = False
            for dep_name, dep_info in package_map.items():
                if dep_name in line:
                    dep_old_ver = dep_info['old_version']
                    dep_new_ver = dep_info['new_version']
                    
                    # Pattern for table style: dep_name = { version = "X.Y.Z", ... }
                    table_pattern = rf'(\b{re.escape(dep_name)}\b.*?version\s*=\s*")[^"]+(")'
                    if re.search(table_pattern, line):
                        line = re.sub(table_pattern, rf'\g<1>{dep_new_ver}\g<2>', line)
                        updated = True
                        
                    # Pattern for string style: dep_name = "X.Y.Z"
                    simple_pattern = rf'(\b{re.escape(dep_name)}\b\s*=\s*")[^"]+(")'
                    if not updated and re.search(simple_pattern, line):
                        line = re.sub(simple_pattern, rf'\g<1>{dep_new_ver}\g<2>', line)
                        updated = True
                        
            new_lines.append(line)
            
        with open(file_path, 'w', encoding='utf-8') as f:
            f.writelines(new_lines)
            
        print(f"Updated package version in {os.path.relpath(file_path, root_dir)}")
        
    versions_rs_path = os.path.join('rusty_lr_core', 'src', 'versions.rs')

    # Also update hard-coded compatibility tuples used by generated parser output
    # and runtime version checks.
    rusty_lr_info = package_map.get('rusty_lr')
    if rusty_lr_info:
        update_named_version_tuple(
            root_dir,
            versions_rs_path,
            'COMPATIBLE_RUSTY_LR_VERSION',
            rusty_lr_info['new_version'],
            'COMPATIBLE_RUSTY_LR_VERSION',
        )

    rusty_lr_parser_info = package_map.get('rusty_lr_parser')
    if rusty_lr_parser_info:
        update_named_version_tuple(
            root_dir,
            versions_rs_path,
            'EXPECTED_RUSTY_LR_PARSER_VERSION',
            rusty_lr_parser_info['new_version'],
            'EXPECTED_RUSTY_LR_PARSER_VERSION',
        )
                
    rustylr_info = package_map.get('rustylr')
    if rustylr_info:
        update_named_version_tuple(
            root_dir,
            versions_rs_path,
            'COMPATIBLE_RUSTYLR_VERSION',
            rustylr_info['new_version'],
            'COMPATIBLE_RUSTYLR_VERSION',
        )
        update_vscode_extension_server_version(
            root_dir,
            rustylr_info['old_version'],
            rustylr_info['new_version']
        )

    generated_parser_paths = [
        os.path.join('rusty_lr_parser', 'src', 'parser', 'parser_expanded.rs'),
        os.path.join('scripts', 'diff', 'calculator.rs'),
        os.path.join('scripts', 'diff', 'calculator_u8.rs'),
        os.path.join('scripts', 'diff', 'json.rs'),
    ]
    for generated_parser_path in generated_parser_paths:
        update_generated_parser_version_tuples(
            root_dir,
            generated_parser_path,
            package_map,
        )
                
    # Refresh local versions in each independent lockfile without building parsers.
    for manifest in LOCKED_MANIFESTS:
        subprocess.run(
            MSRV_CARGO + ["tree", "--manifest-path", manifest, "--depth", "0"],
            cwd=root_dir, check=True,
        )

    sync_real_lock(root_dir, {name: info["new_version"] for name, info in package_map.items()}, check=False)

    print("\n=== SUMMARY OF VERSION CHANGES ===")
    for name, info in package_map.items():
        print(f"  {name: <25}: {info['old_version']} -> {info['new_version']}")
    print("===================================")
    print("=== VERSION BUMP COMPLETE ===\n")
    return package_map


# ==============================================================================
# INTENT 2: Bootstrap Testing
# Runs bootstrap test suite. If tests fail, exits immediately with non-zero code.
# ==============================================================================

def run_bootstrap(root_dir):
    """Runs the workspace bootstrap test script to ensure all tests pass."""
    print("=== STARTING BOOTSTRAP TEST ===")
    cmd = ["./scripts/bootstrap_test.sh"]
    print(f"Running '{' '.join(cmd)}' in {root_dir}...")
    result = subprocess.run(cmd, cwd=root_dir)
    if result.returncode != 0:
        print("\nError: Bootstrap tests failed. Aborting pipeline.")
        sys.exit(1)
    print("=== BOOTSTRAP TEST PASSED ===\n")


# ==============================================================================
# INTENT 3: Automatic Git Commit
# Automatically stages and commits all changes (Cargo.toml manifests, lib.rs)
# after a successful release run, with a detailed summary message.
# ==============================================================================

def run_git_commit(root_dir, package_map):
    """Stages and commits all version changes to git and tags the release with the new version of rusty_lr."""
    print("=== STARTING GIT COMMIT & TAG ===")
    
    # Construct a detailed commit message outlining the bumped versions
    commit_msg = "Release: Bump versions and execute cargo publish\n\nVersion updates:\n"
    for name, info in package_map.items():
        commit_msg += f"- {name}: {info['old_version']} -> {info['new_version']}\n"
    rustylr_info = package_map.get('rustylr')
    if rustylr_info:
        commit_msg += (
            "- VS Code required server: "
            f"{rustylr_info['old_version']} -> {rustylr_info['new_version']}\n"
        )
        
    try:
        # Release files are tracked. Leave unrelated untracked files out.
        print("Running 'git add -u'...")
        subprocess.run(["git", "add", "-u"], cwd=root_dir, check=True)
        
        # Run 'git commit -m ...'
        print("Running 'git commit -m ...'")
        subprocess.run(["git", "commit", "-m", commit_msg], cwd=root_dir, check=True)
        print("Git commit completed successfully!")
        
        # Tag the release with the new version of rusty_lr
        rusty_lr_info = package_map.get('rusty_lr')
        if rusty_lr_info:
            new_version = rusty_lr_info['new_version']
            tag_name = f"v{new_version}"
            print(f"Creating git tag: {tag_name}...")
            subprocess.run(["git", "tag", "-a", tag_name, "-m", f"Release {tag_name}"], cwd=root_dir, check=True)
            print(f"Git tag {tag_name} created successfully!")
            
    except subprocess.CalledProcessError as e:
        print(f"Error during git operations: {e}")
    print("=== GIT COMMIT & TAG COMPLETE ===\n")


# ==============================================================================
# INTENT 4: Workspace Crate Publishing
# Cargo publish requires that dependencies are either published or can be resolved.
# When publishing multiple interdependent workspace packages, we temporarily
# comment out all other members from the root Cargo.toml workspace definition,
# publish the current package, and move to the next.
# A backup of root Cargo.toml is automatically created and restored at the end
# (or in case of errors) to ensure clean repository state.
# ==============================================================================

def comment_out_workspace_members(content, keep_member):
    """Modify the workspace members array, commenting out all members except keep_member."""
    lines = content.splitlines()
    new_lines = []
    in_members = False
    for line in lines:
        line_stripped = line.strip()
        if 'members' in line_stripped and '=' in line_stripped:
            in_members = True
            new_lines.append(line)
            continue
        if in_members and line_stripped.startswith(']'):
            in_members = False
            new_lines.append(line)
            continue
            
        if in_members:
            match = re.search(r'["\']([^"\']+)["\']', line_stripped)
            if match:
                member = match.group(1)
                indent = line[:len(line) - len(line.lstrip())]
                content_part = line.lstrip()
                if member != keep_member:
                    if not content_part.startswith('#'):
                        new_lines.append(f"{indent}# {content_part}")
                    else:
                        new_lines.append(line)
                else:
                    if content_part.startswith('#'):
                        uncommented = content_part[1:].lstrip()
                        new_lines.append(f"{indent}{uncommented}")
                    else:
                        new_lines.append(line)
            else:
                new_lines.append(line)
        else:
            new_lines.append(line)
    return '\n'.join(new_lines) + '\n'

def run_msrv(root_dir):
    """Check workspace manifests and test the main workspace on the MSRV."""
    print(f"Checking Rust {MSRV}.0 support...", flush=True)
    versions = {}
    for package in workspace_packages(root_dir):
        if package["rust_version"] != MSRV or package["edition"] != "2024":
            sys.exit(f'{package["manifest_path"]} must declare edition = "2024" and rust-version = "{MSRV}"')
        versions[package["name"]] = package["version"]
    sync_real_lock(root_dir, versions, check=True)

    def cargo(*args):
        subprocess.run([*MSRV_CARGO, *args], cwd=root_dir, check=True)

    # Check lockfiles without requiring Bison or a WASM target on release machines.
    for manifest in LOCKED_MANIFESTS:
        cargo("tree", "--locked", "--manifest-path", manifest, "--depth", "0")
    # Isolate optional features before workspace feature unification can hide errors.
    cargo("test", "-p", "rusty_lr", "--features", "derive")
    cargo(
        "test", "-p", "rusty_lr_core", "-p", "rusty_lr", "-p", "no_std_parser",
        "--no-default-features", "--features", "rusty_lr/derive",
    )
    cargo("test", "--workspace")


def run_publish(root_dir, cargo_args):
    """Publishes all workspace packages in the correct dependency order."""
    print("=== STARTING WORKSPACE PUBLISH ===")
    root_cargo_path = os.path.join(root_dir, 'Cargo.toml')
    backup_cargo_path = os.path.join(root_dir, 'Cargo.toml.bak')
    
    # Clean up previous backup if any exists
    if os.path.exists(backup_cargo_path):
        print(f"Warning: backup file {backup_cargo_path} already exists. Restoring it first...")
        shutil.copyfile(backup_cargo_path, root_cargo_path)
        os.remove(backup_cargo_path)
        
    # Both publish paths must test the full workspace before isolating crates.
    run_msrv(root_dir)

    # Create backup of the original root Cargo.toml
    shutil.copyfile(root_cargo_path, backup_cargo_path)
    
    try:
        for project in PUBLISH_ORDER:
            # Retrieve version of this specific project
            project_cargo_path = os.path.join(root_dir, project, 'Cargo.toml')
            _, version = parse_package_info(project_cargo_path)
            
            cmd = ["cargo", "publish"] + cargo_args
            
            print(f"\n==========================================")
            print(f"Preparing to publish package: {project}")
            print(f"==========================================")
            print(f"  Package Name     : {project}")
            print(f"  Version          : {version}")
            print(f"  Command          : {' '.join(cmd)}")
            print(f"  Target Directory : {os.path.join(root_dir, project)}")
            print(f"==========================================")
            
            # Request user confirmation
            print("\nWARNING: This action will publish to crates.io.")
            try:
                response = input(f"Confirm: Do you want to publish '{project} v{version}'? [y/N]: ").strip().lower()
            except EOFError:
                # Fallback if standard input is not available/interactive
                print("EOFError: standard input is not available. Aborting for safety.")
                sys.exit(1)
                
            if response != 'y':
                print(f"Publishing of {project} cancelled by user. Aborting publish loop.")
                sys.exit(0)
            
            # Read backup content (original) and comment out other workspace members
            with open(backup_cargo_path, 'r', encoding='utf-8') as f:
                original_content = f.read()
            modified_content = comment_out_workspace_members(original_content, project)
            with open(root_cargo_path, 'w', encoding='utf-8') as f:
                f.write(modified_content)
                
            # Run cargo publish
            print(f"Running '{' '.join(cmd)}' in {os.path.join(root_dir, project)}...")
            result = subprocess.run(cmd, cwd=os.path.join(root_dir, project))
            if result.returncode != 0:
                print(f"\nError: Failed to publish {project}. Aborting publish loop.")
                sys.exit(1)
                
            print(f"Successfully processed {project}.")
            
        print("\nAll projects processed successfully!")
        
    finally:
        # Guarantee the restoration of the root Cargo.toml
        if os.path.exists(backup_cargo_path):
            print(f"\nRestoring original Cargo.toml from backup...")
            shutil.copyfile(backup_cargo_path, root_cargo_path)
            os.remove(backup_cargo_path)
            print("Restore complete.")
    print("=== WORKSPACE PUBLISH COMPLETE ===")

# ==============================================================================
# INTENT 5: Pre-flight Git Status Check
# Enforces that the repository working directory is clean of unstaged/staged
# changes before starting the version bump and publish pipeline, preventing
# accidental or incorrect commits.
# ==============================================================================

def check_git_clean(root_dir):
    """Exit immediately if there are any uncommitted or unstaged changes in the repository."""
    # Check for unstaged changes to tracked files
    unstaged_check = subprocess.run(["git", "diff", "--quiet"], cwd=root_dir)
    # Check for staged changes to tracked files
    staged_check = subprocess.run(["git", "diff", "--cached", "--quiet"], cwd=root_dir)
    
    if unstaged_check.returncode != 0 or staged_check.returncode != 0:
        print("\n" + "!" * 80)
        print("ERROR: Git working directory is not clean (uncommitted or unstaged changes exist).")
        print("Please commit, revert, or stash your changes before running this script.")
        print("!" * 80 + "\n")
        sys.exit(1)


# ==============================================================================
# Local VS Code packages and release rehearsals
# ==============================================================================

def copy_tracked(root_dir, temp):
    """Copy only tracked inputs so a local package cannot pick up unrelated files."""
    files = subprocess.check_output(["git", "ls-files", "-z"], cwd=root_dir)
    for name in os.fsdecode(files).split("\0")[:-1]:
        src = Path(root_dir, name)
        if src.is_symlink():
            sys.exit(f"Cannot safely rehearse a release with a tracked symlink: {name}")
        if not src.exists():
            continue  # An unstaged deletion is still listed in the index.
        dest = Path(temp, name)
        dest.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(src, dest)


def check_vsix_tools():
    # Fail before changing the Cargo versions if the selected packager cannot run.
    node = shutil.which("node")
    if node and shutil.which("npm"):
        major = subprocess.check_output([node, "-p", "process.versions.node.split('.')[0]"])
        if int(major) >= 22:
            return
    sys.exit("Building a VSIX requires Node.js 22 or newer and npm.")


def vsix_version(current, bump):
    if not re.fullmatch(r"[0-9]+\.[0-9]+\.[0-9]+", current):
        sys.exit(f"Expected a stable VS Code extension version, got {current!r}")
    if bump == "minor":
        return calculate_bumped_version(current)
    if bump == "patch":
        prefix, patch = current.rsplit(".", 1)
        return f"{prefix}.{int(patch) + 1}"
    return current


def vsix_choice(root_dir):
    """Only an interactive, real release asks. A blank answer keeps the Cargo-only flow."""
    manifest = Path(root_dir, VSCODE_DIR, "package.json")
    version = json.loads(manifest.read_text(encoding="utf-8"))["version"]
    choices = {"s": "skip", "p": "patch", "m": "minor"}
    while True:
        try:
            reply = input(
                f"Local RustyLR LSP {version} VSIX? [s]kip (default), "
                f"[p]atch {vsix_version(version, 'patch')}, [m]inor {vsix_version(version, 'minor')}: "
            ).strip().lower()
        except EOFError:
            sys.exit("No VSIX selection. Release cancelled.")
        choice = choices.get(reply, reply or "skip")
        if choice in choices.values():
            return choice
        print("Choose skip, patch or minor.")


def build_vsix(folder, bump):
    """Build inside a disposable copy. Never install packages in the editor workspace."""
    npm = shutil.which("npm")
    manifest = folder / "package.json"
    text = manifest.read_text(encoding="utf-8")
    original = json.loads(text)
    old = original["version"]
    version = vsix_version(old, bump)
    subprocess.run([npm, "ci", "--include=dev"], cwd=folder, check=True)
    if bump:
        subprocess.run([npm, "version", bump, "--no-git-tag-version", "--ignore-scripts"],
                       cwd=folder, check=True)

    actual = json.loads(manifest.read_text(encoding="utf-8"))["version"]
    lock = json.loads((folder / "package-lock.json").read_text(encoding="utf-8"))
    if actual != version or lock["version"] != version or lock["packages"][""]["version"] != version:
        sys.exit(f"Expected version {version} in the extension manifest and npm lockfile.")

    if bump:
        # npm version rewrites unrelated formatting in the extension settings.
        # Keep its lockfile update and change only the manifest's version field.
        updated = re.sub(r'("version"\s*:\s*")' + re.escape(old) + '"',
                         rf'\g<1>{version}"', text, count=1)
        if json.loads(updated) != dict(original, version=version):
            sys.exit("Cannot safely update the VS Code extension version.")
        manifest.write_text(updated, encoding="utf-8")

    # vsce runs vscode:prepublish. A stale bundle must not mask a skipped compile.
    bundle = folder / "dist/extension.js"
    bundle.unlink(missing_ok=True)
    archive = folder / f"rustylr-lsp-{version}.vsix"
    subprocess.run([npm, "exec", "--yes", "--package", VSCE_PACKAGE, "--",
                    "vsce", "package", "--no-dependencies"], cwd=folder, check=True)
    try:
        with zipfile.ZipFile(archive) as package:
            meta = json.loads(package.read("extension/package.json"))
            if (meta["name"] != "rustylr-lsp" or meta["publisher"] != "ehwan"
                    or meta["version"] != version or meta["rustylr"] != original["rustylr"]
                    or package.read("extension/dist/extension.js") != bundle.read_bytes()
                    or not package.read("extension/LICENSE.txt")
                    or not package.read("extension/THIRD_PARTY_NOTICES.txt")):
                sys.exit("Unexpected RustyLR VSIX contents.")
    except (KeyError, OSError, ValueError, zipfile.BadZipFile) as error:
        sys.exit(f"Cannot verify the local VSIX: {error}")
    return archive, {"old_version": old, "new_version": version}


def local_vsix(root_dir, bump, dry_run=False):
    """Keep VSIX files separate from GitHub release assets and out of the Git index."""
    source = Path(root_dir, VSCODE_DIR)
    output = Path(root_dir, "target/vsix")
    if not dry_run:
        output.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix="rustylr-vsix-", dir=None if dry_run else output) as temp:
        copy_tracked(source, temp)
        archive, versions = build_vsix(Path(temp), bump)
        if dry_run:
            print(f"Checked {archive.name}. Dry run left no files in the checkout.")
            return
        if bump:
            for name in ("dist/extension.js", "package-lock.json", "package.json"):
                dest = source / name
                dest.parent.mkdir(parents=True, exist_ok=True)
                if not dest.exists() or dest.read_bytes() != Path(temp, name).read_bytes():
                    shutil.copyfile(Path(temp, name), dest)
        target = output / archive.name
        archive.replace(target)
        print(f"Packaged {target} locally. Marketplace publication is separate.")
        return versions


def run_dry_run(root_dir, command, cargo_args, vsix=None):
    """Exercise release checks on tracked files, including local edits for publish."""
    with tempfile.TemporaryDirectory(prefix="rustylr-release-") as temp:
        copy_tracked(root_dir, temp)
        print(f"Dry run in {temp}. No upload, commit or tag.", flush=True)
        # An absolute Cargo target directory could overwrite the checkout's CLI.
        paths = ("CARGO_TARGET_DIR", "CARGO_BUILD_BUILD_DIR")
        saved = {key: os.environ.get(key) for key in paths}
        try:
            for key in paths:
                os.environ[key] = os.path.join(temp, "target")
            if command == "all":
                run_bump(temp)
                if vsix:
                    build_vsix(Path(temp, VSCODE_DIR), vsix)
                run_bootstrap(temp)
            run_msrv(temp)

            # Verify the crates together so Cargo can resolve unpublished dependencies.
            cmd = ["cargo", "publish", "--dry-run"]
            for project in PUBLISH_ORDER:
                name, _ = parse_package_info(os.path.join(temp, project, "Cargo.toml"))
                cmd.extend(["-p", name])
            subprocess.run(cmd + cargo_args, cwd=temp, check=True)
        finally:
            for key, value in saved.items():
                if value is None:
                    os.environ.pop(key, None)
                else:
                    os.environ[key] = value
    print("Dry run complete. No upload, commit or tag.")


def main():
    script_dir = os.path.dirname(os.path.abspath(__file__))
    root_dir = os.path.abspath(os.path.join(script_dir, '..'))
    
    # SAFETY WARNING: Bumping versions modifies Cargo.toml files, which makes the git directory dirty.
    # Therefore, 'cargo publish' will fail unless the '--allow-dirty' flag is specified.
    parser = argparse.ArgumentParser(
        allow_abbrev=False,
        description="RustyLR Workspace Release Manager - Combines version bumping, testing, and package publishing.\n\n"
                    "WARNING: Publishing modifies Cargo.toml files in place, making the git working directory dirty.\n"
                    "Use '--allow-dirty' for actual publishing or '--dry-run' for isolated checks.",
        formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument(
        "command",
        choices=["msrv", "bump", "publish", "all", "vsix"],
        help="'msrv' tests the minimum Rust version, 'bump' updates versions and independent lockfiles, "
             "'publish' checks MSRV and publishes, 'all' runs bump, bootstrap and publish, "
             "and 'vsix [patch|minor]' builds only the local VS Code extension."
    )
    
    parser.add_argument(
        "-n", "--dry-run", action="store_true",
        help="Check 'publish', 'all' or 'vsix' in a temporary copy without uploading, committing or tagging.",
    )
    parser.add_argument(
        "--vsix", choices=("skip", "patch", "minor"),
        help="Choose a local VSIX version bump for 'all'. Prompts in a terminal, otherwise skips.",
    )
    args, cargo_args = parser.parse_known_args()
    if args.vsix is not None and args.command != "all":
        parser.error("--vsix is only valid with 'all'")
    if args.command == "vsix":
        if cargo_args not in ([], ["patch"], ["minor"]):
            parser.error("Use 'vsix [patch|minor]' with optional --dry-run")
        check_vsix_tools()
        local_vsix(root_dir, cargo_args[0] if cargo_args else None, args.dry_run)
        return
    if any(arg.partition("=")[0] == "--vsix" for arg in cargo_args):
        parser.error("Pass --vsix before any -- separator")
    if args.command in ("msrv", "bump") and (args.dry_run or cargo_args):
        parser.error(f"{args.command} does not accept extra arguments")
    # Cargo also accepts short option clusters such as -vn. Never forward a
    # dry-run flag that argparse did not consume to the real release pipeline.
    if any(arg.startswith("--dry") or re.match(r"^-[qv]*n", arg) for arg in cargo_args):
        parser.error("Pass --dry-run or -n separately before any -- separator")
    if args.dry_run:
        for arg in cargo_args:
            if (arg.partition("=")[0] in ("--manifest-path", "--target-dir", "--config", "--lockfile-path")
                    or re.match(r"^-[qv]*C", arg)):
                parser.error("Cannot redirect a dry run outside its temporary copy")

    if args.command in ("bump", "all"):
        check_git_clean(root_dir)
    vsix = args.vsix
    if args.command == "all" and vsix is None and not args.dry_run and sys.stdin.isatty():
        vsix = vsix_choice(root_dir)
    if vsix == "skip":
        vsix = None
    if vsix:
        check_vsix_tools()
    if args.dry_run:
        run_dry_run(root_dir, args.command, cargo_args, vsix)
        return

    # Check for --allow-dirty warning if command involves publishing
    if args.command in ["publish", "all"]:
        if "--allow-dirty" not in cargo_args:
            print("\n" + "!" * 80)
            print("WARNING: '--allow-dirty' is not specified.")
            print("Since the release script modifies Cargo.toml files in place, the git working tree")
            print("is dirty, and 'cargo publish' will fail unless '--allow-dirty' is provided.")
            print("!" * 80 + "\n")
            
    if args.command == "msrv":
        run_msrv(root_dir)
    elif args.command == "bump":
        run_bump(root_dir)
    elif args.command == "publish":
        run_publish(root_dir, cargo_args)
    elif args.command == "all":
        package_map = run_bump(root_dir)
        if vsix:
            package_map["rustylr-lsp"] = local_vsix(root_dir, vsix)
        run_bootstrap(root_dir)
        run_publish(root_dir, cargo_args)
        run_git_commit(root_dir, package_map)

if __name__ == '__main__':
    try:
        main()
    except subprocess.CalledProcessError as error:
        sys.exit(f"Release check failed: {error}")
