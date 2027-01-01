"""Release inputs. Never take a Lean or C++ runtime from the runner's PATH."""

from hashlib import file_digest
import os
import shutil
import subprocess
import tarfile

WINDOWS = os.name == "nt"
EXE = ".exe" if WINDOWS else ""
TARGET = "x86_64-pc-windows-gnullvm" if WINDOWS else "x86_64-unknown-linux-gnu"
PLATFORM = "windows-x86_64" if WINDOWS else "linux-x86_64"
LEAN = "4.37.1"
COMMIT = "6be762c4573d467cf3159beda61a8e74cc269a36"
RUST = "1.101.0"
MINGW = "6bbf64ca2c67b4571e8bd46024f6cdfe2f9c4875"
SDK = f"lean-{LEAN}-{'windows' if WINDOWS else 'linux'}"
LLVM = "llvm-mingw-20261215-ucrt-x86_64"
GITHUB = "https://github.com"
SOURCE = "https://codeload.github.com"
LLVM_SOURCE = "https://raw.githubusercontent.com/llvm/llvm-project/llvmorg-23.1.8"
# The C++ ABI depends on the Lean configuration. Review the source list, flags,
# licenses and archives together before updating either the SDK or its sources.
FILES = {
    "lean.tar.gz": (f"{SOURCE}/leanprover/lean4/tar.gz/{COMMIT}",
                    "3ccdca9610fe36d56417e0ffd13272894a75f669c3143da288905d11d2261f97"),
    "mimalloc.tar.gz": (f"{SOURCE}/microsoft/mimalloc/tar.gz/refs/tags/v3.4.5",
                        "19a43af0645c57d348e729d5b31e23e912582911bb1047f795790834d3416221"),
    "uv.tar.gz": (f"{SOURCE}/libuv/libuv/tar.gz/refs/tags/v1.53.0",
                  "279f3f67a24bb9921fe999ca6cd5e332fade8d515873ef9ba054b70e70a31d9e"),
}
LEAN_URL = f"{GITHUB}/leanprover/lean4/releases/download/v{LEAN}/{SDK}"
if WINDOWS:
    FILES.update({
        f"{SDK}.zip": (f"{LEAN_URL}.zip",
                       "9d68c16e1b2c98cc7ffd6540ffaa1c4bc58cb0690263a7d7c892fe9d329df463"),
        f"{LLVM}.zip": (f"{GITHUB}/mstorsjo/llvm-mingw/releases/download/20261215/{LLVM}.zip",
                        "3a8a99a53ba23f48e8f9c41214e3170a97aeb1b0b7d9dd2eb4e2c514669a2797"),
        "mingw.tar.gz": (f"{SOURCE}/mingw-w64/mingw-w64/tar.gz/{MINGW}",
                         "923b77197fc91a1e16eac5130d64fb205af626bc55e469b0038cfca4b7662e04"),
        "libcxx.txt": (f"{LLVM_SOURCE}/libcxx/LICENSE.TXT",
                       "539dd7aed86e8a4f12cbdd0e6c50c189c7d74847e4fecc64ce2c6ee3a01da38b"),
        "libcxxabi.txt": (f"{LLVM_SOURCE}/libcxxabi/LICENSE.TXT",
                          "e2b35be49f7284a45b7baca8fc7b3ab7440e7902392b2528a457816b5bb2a15c"),
        "libunwind.txt": (f"{LLVM_SOURCE}/libunwind/LICENSE.TXT",
                          "b5efebcaca80879234098e52d1725e6d9eb8fb96a19fce625d39184b705f7b6d"),
        "compiler-rt.txt": (f"{LLVM_SOURCE}/compiler-rt/LICENSE.TXT",
                            "1a8f1058753f1ba890de984e48f0242a3a5c29a6a8f2ed9fd813f36985387e8d"),
    })
else:
    FILES[f"{SDK}.tar.zst"] = (f"{LEAN_URL}.tar.zst",
                               "dd354d8f12414de3ca9c53290c70c38f4272bd6d6c9b659da24fd3438873bea1")


def digest(path):
    with path.open("rb") as stream:
        return file_digest(stream, "sha256").hexdigest()


def prepare(cache, work):
    cache.mkdir(parents=True, exist_ok=True)
    for name, (url, expected) in FILES.items():
        path = cache / name
        if not path.exists():
            temporary = path.with_suffix(".partial")
            subprocess.run(["curl", "--fail", "--location", "--silent", "--show-error",
                            "--proto", "=https", "--retry", "3", "--connect-timeout", "30",
                            "--max-time", "1800", "--output", temporary, url],
                           check=True)
            if digest(temporary) != expected:
                raise ValueError(f"Unexpected SHA-256 for {url}")
            temporary.replace(path)
        if digest(path) != expected:
            raise ValueError(f"Invalid cached input {path}")
        print(f"Verified {name}", flush=True)
        if name.endswith(".zip"):
            subprocess.run(["tar.exe", "-xf", path, "-C", work], check=True)
        elif name.endswith(".tar.zst"):
            with tarfile.open(path, "r|zst") as archive:
                archive.extractall(work, filter="data")
        elif name.endswith(".tar.gz"):
            # Only plain source/header files and notices. In particular skip
            # Lean's stage0 bootstrap tree and MinGW's unrelated tool sources.
            destination = work / name.removesuffix(".tar.gz")
            with tarfile.open(path, "r|gz") as archive:
                for member in archive:
                    relative = member.name.partition("/")[2]
                    if not member.isfile() or not relative.startswith((
                        "src/", "include/", "LICENSE", "COPYING", "AUTHORS",
                        "mingw-w64-libraries/winpthreads/COPYING",
                    )):
                        continue
                    if name == "lean.tar.gz" and relative.endswith(".lean"):
                        continue
                    member.name = relative
                    archive.extract(member, destination, filter="data")
        else:
            shutil.copyfile(path, work / name)
