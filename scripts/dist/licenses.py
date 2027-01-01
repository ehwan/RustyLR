"""Collect redistributable notices for the reviewed native inputs and both Rust graphs."""

import json
from pathlib import Path
import re
import shutil
import subprocess
import tomllib

from inputs import LLVM, TARGET, WINDOWS

CRATES_IO = "registry+https://github.com/rust-lang/crates.io-index"
# Select the MIT option where offered. Preserve upstream's other notices too.
MIT_CHOICES = {
    "MIT", "MIT OR Apache-2.0", "MIT/Apache-2.0", "Apache-2.0 OR MIT",
    "Apache-2.0 WITH LLVM-exception OR Apache-2.0 OR MIT", "Unlicense OR MIT", "Unlicense/MIT",
}
UNICODE = "(MIT OR Apache-2.0) AND Unicode-3.0"


def locked(path):
    with path.open("rb") as stream:
        packages = tomllib.load(stream)["package"]
    return {(p["name"], p["version"], p["source"], p["checksum"])
            for p in packages if "source" in p}


def metadata(project, platform, *, update_local=False):
    cmd = ["cargo", "metadata", "--format-version", "1", "--filter-platform", platform]
    if not update_local:
        cmd.append("--locked")
    return json.loads(subprocess.check_output(cmd, cwd=project))


def dependencies(graph, root):
    packages = {pkg["id"]: pkg for pkg in graph["packages"]}
    nodes = {node["id"]: node for node in graph["resolve"]["nodes"]}
    pending = [next(k for k, pkg in packages.items() if pkg["name"] == root)]
    seen = set()
    while pending:
        key = pending.pop()
        if key in seen:
            continue
        seen.add(key)
        pkg = packages[key]
        if pkg["source"] is not None:
            if pkg["source"] != CRATES_IO:
                raise ValueError(f"Review non-registry input {key}")
            yield pkg
        elif pkg["name"] not in {root, "rusty_lr_buildscript", "rusty_lr_parser", "rusty_lr_core"}:
            raise ValueError(f"Review new local dependency {key}")
        for dep in nodes[key]["deps"]:
            if any(kind["kind"] != "dev" for kind in dep["dep_kinds"]):
                pending.append(dep["pkg"])


def crate_notices(package, dest):
    declared = package["license"]
    if declared not in MIT_CHOICES | {UNICODE, "Apache-2.0"}:
        raise ValueError(f"Review {package['id']} license {declared}")
    source = Path(package["manifest_path"]).parent
    dest.mkdir(parents=True)
    for item in source.iterdir():
        if item.is_file() and item.name.lower().startswith(
                ("license", "licence", "copyright", "copying", "notice", "unlicense")):
            shutil.copyfile(item, dest / item.name)
    text = " ".join(f.read_text(encoding="utf-8") for f in dest.iterdir()).lower()
    if declared == "Apache-2.0":
        required = ("apache license", "limitations under the license")
    else:
        required = ("permission is hereby granted", "copyright", "software is provided")
    if declared == UNICODE:
        required += ("unicode", "data files")
    if not all(term in text for term in required):
        raise ValueError(f"Incomplete notices for {package['id']}")


def rust_notices(source, dest):
    # The root workspace normally ignores Cargo.lock. Seed only the private
    # release copy, allowing version bumps of local packages and nothing else.
    pin = source / "scripts/dist/Cargo.lock"
    shutil.copyfile(pin, source / "Cargo.lock")
    native = metadata(source, TARGET, update_local=True)
    if locked(pin) != locked(source / "Cargo.lock"):
        raise ValueError("Review changed registry inputs and update scripts/dist/Cargo.lock")
    wasm = source / "playground/wasm"
    viewer = metadata(wasm, "wasm32-unknown-unknown")
    inventory = {}
    for graph, root in ((native, "rustylr"), (viewer, "rustylr_playground_wasm")):
        for pkg in dependencies(graph, root):
            key = f"{pkg['name']}-{pkg['version']}"
            if key not in inventory:
                crate_notices(pkg, dest / "crates" / key)
                inventory[key] = {"license": pkg["license"], "usedBy": []}
            inventory[key]["usedBy"].append(root)
    (dest / "crates.json").write_text(json.dumps(inventory, sort_keys=True, indent=2) + "\n")
    shutil.copyfile(source / "Cargo.lock", dest / "cli-Cargo.lock")
    shutil.copyfile(wasm / "Cargo.lock", dest / "viewer-Cargo.lock")
    prefix = subprocess.check_output(["rustc", "--print", "sysroot"], text=True).strip()
    rust = Path(prefix) / "share/doc/rust"
    shutil.copytree(rust / "licenses", dest / "rust/licenses")
    shutil.copyfile(rust / "COPYRIGHT-library.html", dest / "rust/COPYRIGHT-library.html")
    return len(inventory)


# The MinGW runtime notice calls out uncertainty over parts of Cephes. Pin
# the CRT members seen in BOTH output maps. New inputs require source review.
CRT_MEMBERS = set("""
CRT_fp10 __initenv __mingw_setusermatherr __p___initenv _newmode btowc chk_fail cinitexe
dirent dllargv dmisc g__fmt gccmain gdtoa gethex gmisc guard_dispatch hd_init hexnan
loadcfg memcpy_chk merr mingw_cfguard_support mingw_fprintf mingw_pformat mingw_sformat
mingw_snprintf mingw_sscanf mingw_swprintf mingw_vfprintf mingw_vsnprintf mingw_vsscanf
mingw_vswprintf mingw_wcstold mingw_wpformat misc pseudo-reloc pseudo-reloc-list scalbn
scalbnf smisc stack_chk_fail stack_chk_guard strtodg strtodnrp strtof strtopx sum tlssup
ucrt___local_stdio_printf_options ucrt__getmainargs ucrt__snwprintf ucrt_amsg_exit
ucrt_fprintf ucrt_ms_fwprintf ucrt_snprintf ucrt_vfprintf wcstold wctob wildcard
xncommod xthdloc xtxtmode
""".split())


def crt_members(text):
    members = set(re.findall(r"\blib64_lib\w+_a-([\w.-]+)\.o\b", text))
    if "gccmain" not in members or members - CRT_MEMBERS:
        raise ValueError(f"Missing or unreviewed MinGW runtime inputs {members - CRT_MEMBERS}")
    return sorted(members)


def glibc_members(text):
    # These small wrappers carry explicit permission to link the compiled
    # files. Keep the actual C library dynamically replaceable.
    members = set(re.findall(r"libc_nonshared\.a\(([^)]+)\)", text))
    if members - {"pthread_atfork.oS", "atexit.oS"} or "libc.a(" in text:
        raise ValueError(f"Review glibc static linkage {members}")
    return sorted(members)


def native_notices(work, dest):
    for name in ("lean", "mimalloc", "uv"):
        (dest / name).mkdir()
        shutil.copyfile(work / name / "LICENSE", dest / name / "LICENSE")
    shutil.copyfile(work / "uv/LICENSE-extra", dest / "uv/LICENSE-extra")
    # LICENSE-extra identifies these two components but lacks their terms.
    for file in ("include/uv/tree.h", "src/inet.c"):
        content = (work / "uv" / file).read_bytes()
        header = content[:content.index(b"*/") + 2]
        if not header.startswith(b"/*") or b"Copyright" not in header:
            raise ValueError(f"Missing libuv attribution in {file}")
        (dest / "uv" / (Path(file).name + ".txt")).write_bytes(header + b"\n")
    if WINDOWS:
        (dest / "llvm").mkdir()
        shutil.copyfile(work / LLVM / "LICENSE.TXT", dest / "llvm/LICENSE.TXT")
        for component in ("libcxx", "libcxxabi", "libunwind", "compiler-rt"):
            shutil.copyfile(work / f"{component}.txt", dest / "llvm" / f"{component}.txt")
        (dest / "mingw").mkdir()
        for file in ("COPYING", "AUTHORS", "COPYING.MinGW-w64/COPYING.MinGW-w64.txt",
                     "COPYING.MinGW-w64-runtime/COPYING.MinGW-w64-runtime.txt"):
            shutil.copyfile(work / "mingw" / file, dest / "mingw" / Path(file).name)
        shutil.copyfile(work / "mingw/mingw-w64-libraries/winpthreads/COPYING",
                        dest / "mingw/winpthreads.txt")
    else:
        (dest / "linux").mkdir()
        for package in ("libc6", "libstdc++6", "libgcc-s1"):
            shutil.copyfile(Path("/usr/share/doc") / package / "copyright",
                            dest / "linux" / f"{package}.txt")
        shutil.copyfile("/usr/share/common-licenses/LGPL-2.1", dest / "linux/LGPL-2.1.txt")
