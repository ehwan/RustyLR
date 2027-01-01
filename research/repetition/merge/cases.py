"""Fixed grammar families and boundary inputs for the counted loop study."""
import csv
from pathlib import Path
import random
import re


def grammars():
    with Path(__file__).with_name("grammars.tsv").open() as source:
        for row in csv.DictReader(source, delimiter="\t"):
            name = row["case"]
            bad = name in {"z_badcount", "z_badsep", "z_cycle", "z_long", "z_lower"}
            yield name, row["grammar"].replace("%% ", "\n%%\n"), bad

    for lo, hi in [(2, 4), (2, 8), (2, 9), (2, 16), (2, 32), (2, 128),
                   (0, 128), (1, 32), (4, 24), (5, 256), (32, 64), (32, 32), (128, 128)]:
        for keep in (False, True):
            for shape in ("end", "semi", "rows"):
                name = f"{'v' if keep else 'd'}{lo}_{hi}_{shape}"
                yield name, field(lo, hi, keep, shape), False

    # One seeded case per legal upper bound. Keep the seed local to each
    # bound so adding a case does not perturb the other grammars.
    for hi in range(1, 257):
        rng = random.Random(0xDEAF + hi)
        lo = min(hi - 1, rng.choice([0, 1, 2, 3, 4, 6, 8, 10, hi // 2, hi - 1, 32, 48]))
        keep = rng.randrange(2)
        item = rng.choice(["[b'0'-b'9']", "[b'a'-b'z' b'0'-b'9' b'-']", "b'9'"])
        lazy = rng.randrange(4) == 0
        shape = rng.choice(["semi", "wrap", "rows", "sep", "end"])
        mode = rng.choice(["", "%lalr;", "%optimize balanced;", "%optimize speed;", "%optimize size;"])
        name = f"random{lo}_{hi}_{shape}"
        yield name, field(lo, hi, keep, shape, item, lazy, mode), lo == 0 and shape == "sep"


def field(lo, hi, keep, shape, item="[b'0'-b'9']", lazy=False, mode=""):
    prefix = f"%%\n%tokentype u8;\n%start S;\n{mode}\n"
    ty = "(Vec<u8,$allocator>)" if keep else ""
    atom = item + f"{{{lo},{hi}}}" + ("?" if lazy else "")
    part = "xs=" + atom if keep else atom + "!"
    action = " { xs }" if keep else ""
    return prefix + {
        "end": f"S{ty}: {part}{action};",
        "semi": f"S{ty}: {part} b';'!{action};",
        "wrap": f"S{ty}: b'['! {part} b']'!{action};",
        "rows": f"S: Row+!; Row{ty}: {part} b';'!{action};",
        "sep": f"S: $sep(Row,b',',+,trailing)! b';'!; Row{ty}: {part}{action};",
    }[shape]


APPLICATIONS = {
    "branch": (
        ['A123X', 'B987Y', 'A' + '1' * 40 + 'X'],
        ['C', 'A', 'A1X', 'B12Y', 'A123Y', 'B987X', 'B' + '1' * 41 + 'Y'],
    ),
    "code": (
        ['#123456', '#12aAbBff', '#ABCDEF' + '0' * 18],
        ['', '#', '#12', '#AABB', '#12345', '#abcdefg', '#' + 'a' * 25],
    ),
    "commit_ids": (
        ['aB34Def\n', 'ABCDEF0123\n' * 80, '5' * 40 + '\n', '0012345\n' + 'f' * 40 + '\n'],
        ['', 'fa\n', 'abc012\n', '1234567', '0' * 41 + '\n', 'a' * 7 + '\ng'],
    ),
    "ipv4_fields": (
        ['0.0.0.0', '192.168.1.20', '255.255.255.255'],
        ['', '.1.2.3', '1.2.3', '1..2.3', '192.168.0.1234'],
    ),
    "ipv6_parts": (
        ['0', 'A:B', '2001:db8:0:0:0:0:0:1'],
        ['', 'a:', ':b', '1::2', '1:23456', 'g:1'],
    ),
    "outer_list": (
        ['(9);', '(10),(222),;', '(1),' * 80 + ';'],
        ['', '();', '(0)', '(12),,;', '(' + '1' * 65 + ');'],
    ),
    "records": (
        ['a:1\r\n', 'Foo:900\r\n' * 80, 'Z' * 40 + ':' + '9' * 18 + '\r\n'],
        ['', 'a:1\n', 'a:1\r', ':1\r\n', 'a:\r\n', 'a:1\r\nb:-1\r\n'],
    ),
    "dns": (
        ['x', 'api.example.test', 'EXAMPLE.com.', 'x.' * 127, 'abcdefgh' * 7 + '1234567.test', 'ns0.dev-zone.example.net'],
        ['.', 'x..y', '#test', 'a' * 64, 'abc.def/', 'example. ', 'a.' * 120 + '..'],
    ),
    "version_id": (
        ['0.0.1', '1.101.0', '2027.01.01', '999999999999.0.123456789012'],
        ['1', '1.2', '1..3', '1.2.3.', '1.2.3-x', '1234567890123.0.0'],
    ),
    "big_decimal": (
        ['0.1', '31415.92653589', '1' * 128 + '.' + '9' * 32],
        ['.', '.7', '90.', '123.x', '1.0.2', '1' * 129 + '.1', '2.' + '7' * 33],
    ),
    "path": (
        ['/v1', '/api/v2/users/42', '/v1/Order_By/date/', '/a' * 50, '/' + 'X' * 120],
        ['', '/', '//', '/a//b', '/abc.txt', '/' + 'a' * 121],
    ),
    "pair_lines": (
        ['a=\n', 'prod=on\n', 'x64=abc-456\nos=LINUX\n', 'test_key=test_value\n' * 80, 'B=\n' * 128],
        ['=', 'a', 'a==\n', 'a=b', 'x=x\nx\n', 'z=' + '7' * 97 + '\n'],
    ),
    "numeric_csv": (
        ['\n', ',,,\n', '1,,12,\n', '10,20,,30\n' * 100, '1,' * 511 + '\n'],
        ['1;2\n', 'ab', '1,2', '1,' + '9' * 25 + '\n'],
    ),
    "quoted": (
        ['""', '"ok"', '"Hello, world!"', '"' + 'x' * 80 + '"'],
        ['"', '"\n"', '"\\\\"', '"abc', '"' + 'x' * 81 + '"'],
    ),
    "header_tags": (
        ['[t]', '[rust,LR_1,beta]', '[foo,' + 'bar,' * 99 + '4]'],
        ['[]', '[foo,]', '[foo, ,x]', '[a,,b]', '[foo', '[' + 'x' * 33 + ']'],
    ),
    "wide_action": (
        ['42;', '9876;'],
        ['0;', 'bad!'],
    ),
    "eight": (
        [':'.join(['0'] * 8), ':'.join(['1234567890123456'] * 8)],
        ['1:2:3', ':'.join(['1'] * 9)],
    ),
    "nested_counted": (
        ['[W]', '[Apple,apricot][Pear]', '[x,y,z]' * 16],
        ['[1]', '[]', '[X,]', '[z]' * 17],
    ),
    "char_labels": (
        ['한글.αβγ', '🍃', '한.글.α.\U0001fae7', '한글🍃' * 8],
        ['.', '.α', 'α.', 'αβa', '🍃' * 25],
    ),
    "check": (
        ['0;', '42;', '123456789;'],
        ['00;', '01;', '0;1', '?', '000', '0' * 25 + ';'],
    ),
    "two_fields": (
        ['<00:00>', '<10:12345>', '<' + '1' * 64 + ':' + '2' * 64 + '>'],
        ['<>', '<123>', '<12:34:', '<12:34', '<1:1>'],
    ),
}


def digits(n):
    return "".join(str((i * 3 + 2) % 10) for i in range(n))


def lengths(lo, hi, shape, constant=False):
    for n in sorted({0, 1, max(lo-1, 0), lo, min(lo+1, hi), (lo+hi)//2, hi-1, hi, hi+1}):
        s = "9" * n if constant else digits(n)
        text = {"end": s, "wrap": f"[{s}]", "rows": (s + ";") * 5,
                "sep": (s + ",") * 3 + ";", "semi": s + ";"}[shape]
        yield str(n), text, lo <= n <= hi


def inputs(name):
    if name.startswith("app_"):
        yes, no = APPLICATIONS[name[4:]]
        for label, values, valid in [("ok", yes, True), ("err", no, False)]:
            for i, text in enumerate(values):
                yield label + str(i), text, valid
        return
    if match := re.fullmatch(r"(random|[dv])(\d+)_(\d+)_(\w+)", name):
        family, lo, hi, shape = match.groups()
        yield from lengths(int(lo), int(hi), shape, family == "random")
        # Preserve the extra short prefixes from the shift-chain batch.
        # The driver deduplicates inputs that also occur at a boundary.
        if family in ("d", "v") and (lo, hi) == ("5", "256"):
            for n in (2, 3, 4):
                yield f"s{n}", digits(n) + ("" if shape == "end" else ";"), False
    elif name in ("wide0", "z_empty", "z_nullable"):
        yield from lengths(0, {"wide0": 127, "z_empty": 128, "z_nullable": 8}[name], "semi")
    elif name == "z_wildcard":
        yield from lengths(2, 128, "end")
    elif name == "z_shared":
        for n in [1, 2, 8, 128, 129]:
            for left, right in [("a", "x"), ("b", "y"), ("a", "y")]:
                valid = 2 <= n <= 128 and (left, right) != ("a", "y")
                yield left + str(n) + right, left + digits(n) + right, valid
    elif name in ("z_multisame", "z_multisame_t"):
        for n in [0, 1, 2, 3, 64, 128, 129]:
            text = "t" + digits(n) + "." if name.endswith("_t") else digits(n) + ";"
            yield str(n), text, 2 <= n <= 128
    elif name.startswith("z_"):
        hi = 64 if name == "z_char" else 128
        for n in [0, 1, 2, 4, 7, hi, hi+1]:
            s = digits(n)
            text = {
                "z_before": "h" + s + ";", "z_drop": "#" + s + ";",
                "z_nested": ("(" + s + ")") * 3 + ";", "z_counter2": s + ":" + s + ";",
                "z_sepbody": s + "," + s + ";", "z_twoexit": s + "!",
                "z_unicode": ("😉α한" * n)[:n] + ";", "z_end": "x" + s,
            }.get(name, s + ";")
            yield str(n), text, 2 <= n <= hi and name != "z_before"
        if name == "z_reject":
            yield "reject", "012;", False
    else:
        for n in [1, 2, 8, 12, 16, 32, 64, 128]:
            s = digits(n)
            text, valid = {
                "version": (".".join([s]*3), n <= 12),
                "ident": ("P"*n + ";", n <= 64),
                "manifest": ("@items:00124\n"*n, True),
                "multiple": (("A" + "x"*(n+1) + "." + s + ";")*4, n <= 16),
                "nested": (("(" + s + ")")*4 + ";", n <= 32),
                "sep": (",".join([s]*11) + ";", n <= 32),
            }[name]
            yield str(n), text, valid
    yield "miss", "?", False
    yield "blank", "", name.startswith(("d0_", "v0_", "random0_")) and name.endswith("_end")
