"""Linker arguments shared by the RustyLR and Bison timing drivers."""

import subprocess


def layout_args(tmp, offset):
    # Order an unreachable executable section first. Nothing jumps to the padding.
    obj = tmp / f"pad-{offset}.o"
    order = tmp / "prefix.order"
    order.write_text("rustylr_layout_prefix\n")
    source = f""".section .text.rustylr_layout_prefix,"ax",@progbits
.p2align 4
.globl rustylr_layout_prefix
.type rustylr_layout_prefix,@function
rustylr_layout_prefix:
.fill {offset},1,0x90
.size rustylr_layout_prefix,.-rustylr_layout_prefix
.section .note.GNU-stack,"",@progbits
"""
    subprocess.run(["cc", "-x", "assembler", "-c", "-o", obj, "-"],
                   input=source, text=True, check=True)
    return ["--", "-C", f"link-arg={obj}",
            "-C", "link-arg=-Wl,--undefined=rustylr_layout_prefix",
            "-C", f"link-arg=-Wl,--symbol-ordering-file={order}"]
