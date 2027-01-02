"""Link Lake's generated code with Lean's built-in bignums on both release hosts."""

from concurrent.futures import ThreadPoolExecutor
import os
from pathlib import Path
import re
import subprocess

from inputs import COMMIT, LEAN, LLVM, SDK, WINDOWS

# Import libraries for Windows facilities used by Lean and libuv.
WIN_LIBS = "psapi user32 advapi32 iphlpapi userenv ws2_32 dbghelp ole32 shell32 synchronization crypt32 gdi32 ucrtbase icu bcrypt".split()


def generated_objects(project):
    # This is a fresh build directory. Limit native compilation to Main's
    # imports. Lake's default executable target would also link GMP.
    def build(*targets):
        subprocess.run(["lake", "build", *targets], cwd=project, check=True)

    build("+Main:c.o")
    ir = project / ".lake/build/ir"
    modules = sorted(ir.glob("RustyLR/**/*.c"))
    if not modules:
        raise ValueError("Missing verifier modules")
    build(*("+" + ".".join(p.relative_to(ir).with_suffix("").parts) + ":c.o" for p in modules))
    suffix = ".c.o.noexport" if WINDOWS else ".c.o.export"
    objects = [p.with_suffix(suffix) for p in [ir / "Main.c", *modules]]
    # Keep proof-only modules out of the link, but check them before shipping.
    build("RustyLR")
    for audit in ("Audit.lean", "ChoiceTests.lean"):
        subprocess.run(["lake", "env", "lean", audit], cwd=project, check=True)
    return objects


def runtime_objects(work, cxx):
    src, mi = work / "lean/src", work / "mimalloc"
    include = work / SDK / "include"
    if (include / "lean/mimalloc.h").read_bytes() != (mi / "include/mimalloc.h").read_bytes():
        raise ValueError("mimalloc version does not match the Lean headers")
    obj = work / "objects"
    obj.mkdir()
    (obj / "githash.h").write_text(f'#define LEAN_GITHASH "{COMMIT}"\n')
    # Rebuild *every* C++ user of mpz, including the kernel. Even a mixture
    # that links can disagree on object layout. LEAN_USE_GMP must be undefined.
    flags = ["-std=c++20", "-O2", "-DNDEBUG", "-DLEAN_MULTI_THREAD", "-DLEAN_MMAP",
             "-DLEAN_MINIMAL_CORE_INIT", '-DLEAN_BUILD_TYPE="Release"', "-ffp-contract=off",
             "-ffunction-sections", "-fdata-sections", f"-I{include}", f"-I{src}", f"-I{obj}",
             f"-I{work / 'uv/include'}"]
    if WINDOWS:
        # MinGW has libicu.a but needs the Windows SDK's icu.h. Search the
        # latter last to avoid mixing in SDK versions of other system headers.
        kits = Path(os.environ["ProgramFiles(x86)"]) / "Windows Kits/10/Include"
        icu = max(kits.glob("10.*/um/icu.h"), key=lambda p: p.parts[-3])
        flags += ["-DLEAN_WINDOWS", "-DLEAN_WIN_STACK_SIZE=104857600", "-Wa,-mbig-obj",
                  "-idirafter", str(icu.parent)]
    else:
        flags.append("-fPIC")

    def compile_one(path):
        target = obj / ("_".join(path.relative_to(src).parts) + ".o")
        extra = []
        if path.name == "mimalloc.cpp":
            # Match Lean's non-paranoid static runtime and allocator alignment.
            extra = [f"-I{mi}/include", f"-I{mi}/src", "-DMI_SHARED_LIB", "-DMI_SHARED_LIB_EXPORT",
                     "-DMI_WIN_NOREDIRECT", "-DMI_MAX_ALIGN_SIZE=8", "-DMI_SECURE=0", "-O3",
                     "-ftls-model=local-exec"]
        elif WINDOWS and path == src / "runtime/io.cpp":
            # Keep windows.h from loading Winsock 1 before libuv's Winsock 2.
            extra = ["-DWIN32_LEAN_AND_MEAN"]
        elif path.name == "openssl.cpp":
            # Only this translation unit uses upstream's no-OpenSSL branch.
            # The two version queries return zero. No TLS library is linked.
            extra = ["-DLEAN_EMSCRIPTEN"]
        subprocess.run([cxx, *flags, *extra, "-c", path, "-o", target], check=True)
        return target

    # Omit the compiler driver and the FFI compiler flag template.
    sources = sorted(path for folder in ("runtime", "initialize", "kernel", "util", "library")
                     for path in (src / folder).rglob("*.cpp")
                     if path.name not in ("shell.cpp", "ffi.cpp"))
    with ThreadPoolExecutor(max_workers=min(6, os.cpu_count() or 2)) as pool:
        return list(pool.map(compile_one, sources))


def check_link(trace):
    archives = set(re.findall(r'(?:^|[/\\\s"])([\w+.-]+\.a)(?=[\s(:"]|$)', trace, re.M))
    required = {"libLean.a", "libStd.a", "libInit.a", "libuv.a"}
    if WINDOWS:
        system = {"lib" + name + ".a" for name in WIN_LIBS}
        system.update({"libc++.a", "libclang_rt.builtins-x86_64.a", "libkernel32.a",
                       "libmingw32.a", "libmingwex.a", "libmoldname.a", "libunwind.a"})
    else:
        system = {"libc_nonshared.a", "libdl.a", "libgcc.a", "libpthread.a", "librt.a"}
    unknown = archives - required - system
    if unknown or required - archives or "libgmp" in trace.lower():
        raise ValueError(f"Unexpected verifier link inputs {unknown}, missing {required - archives}")
    return sorted(archives)


def build_verifier(work, project, output):
    if (project / "lean-toolchain").read_text().strip() != f"leanprover/lean4:v{LEAN}":
        raise ValueError("Review the distribution pins for the new Lean version")
    cxx = work / LLVM / "bin/clang++.exe" if WINDOWS else "g++"
    lib = work / SDK / "lib"
    if b"1.53.0\0" not in (lib / "libuv.a").read_bytes():
        raise ValueError("Review the version and notices of the SDK's libuv")
    objects = generated_objects(project) + runtime_objects(work, cxx)
    if WINDOWS:
        # Lean's generated main reads char **argv as UTF-8. Set the process
        # code page before the CRT converts the UTF-16 command line to argv.
        manifest = work / "manifest.obj"
        subprocess.run([work / LLVM / "bin/llvm-windres.exe", "-O", "coff", "-i", "-", "-o", manifest],
                       cwd=project.parent / "scripts/dist", input=b'1 24 "verify.manifest"\n', check=True)
        objects.append(manifest)
    archives = [lib / "lean" / f"lib{name}.a" for name in ("Lean", "Std", "Init")]
    archives.append(lib / "libuv.a")
    args = [*objects, "-Wl,--gc-sections", "-Wl,--start-group", *archives, "-Wl,--end-group",
            f"-Wl,-Map={(work / 'verify.map').as_posix()}"]
    if WINDOWS:
        args += ["-Wl,--verbose", "-static", "-Wl,--stack,104857600", *("-l" + n for n in WIN_LIBS)]
    else:
        args += ["-Wl,--trace", "-lpthread", "-ldl", "-lm", "-lrt"]
    # Use a response file even in deep checkouts with spaces on Windows.
    response = work / "link.rsp"
    response.write_text("".join(f'"{p.as_posix() if isinstance(p, Path) else p}"\n'
                                for p in args), encoding="utf-8")
    link = subprocess.run([cxx, f"@{response}", "-o", output], stdout=subprocess.PIPE,
                          stderr=subprocess.STDOUT, encoding="utf-8", errors="replace")
    if link.returncode:
        raise RuntimeError(link.stdout[-4000:])
    return check_link(link.stdout)


def inspect_binary(path, verifier=False):
    """Audit the unstripped image first, then the imports of the shipped file."""
    nm = "llvm-nm" if WINDOWS else "nm"
    symbols = subprocess.check_output([nm, "-C", path])
    if not symbols or re.search(rb"__gmp|CaDiCaL::|OPENSSL_init_crypto", symbols):
        raise ValueError(f"Missing symbols or forbidden library in {path.name}")
    if verifier and b"lean::mpn_compare(" not in symbols:
        raise ValueError("Lean's internal big-integer implementation was not found")
    subprocess.run(["llvm-strip" if WINDOWS else "strip", path], check=True)
    if WINDOWS:
        headers = subprocess.check_output(["llvm-readobj", "--coff-imports", path], text=True)
        used = set(re.findall(r"^  name: (\S+)", headers.lower(), re.M))
        allowed = {name + ".dll" for name in
                   "advapi32 bcrypt bcryptprimitives dbghelp iphlpapi kernel32 ntdll "
                   "ole32 shell32 ucrtbase user32 userenv ws2_32".split()}
        extra = {dll for dll in used if dll not in allowed and
                 not re.fullmatch(r"api-ms-win-(core-synch|crt-[a-z]+)-l1-[12]-0\.dll", dll)}
        correct = "Format: COFF-x86-64" in headers
    else:
        headers = subprocess.check_output(["readelf", "-hd", path], text=True)
        used = set(re.findall(r"\(NEEDED\).*?\[(.+?)\]", headers))
        extra = used - {"libm.so.6", "libstdc++.so.6", "libgcc_s.so.1", "libc.so.6",
                        "ld-linux-x86-64.so.2"}
        correct = "ELF64" in headers and "X86-64" in headers
    if not correct or not used or extra:
        raise ValueError(f"Unexpected architecture or dependencies for {path.name} {used}")
    return sorted(used)
