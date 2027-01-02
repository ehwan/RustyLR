"""Check expansion of counted runs against real emitted parser tables."""

from copy import deepcopy
import json
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory

from check import CHECKER, run
from paths import emit, rust_client, save


def main(cli, tmp):
    def counted(name, grammar):
        cert = emit(cli, tmp, name, "%start S;\n" + grammar)
        assert "counted" in dict(json.loads(cert.read_bytes())), name
        return cert

    retained = counted("retained", """
        %tokentype u8;
        S(Vec<u8, $allocator>): xs=[b'0'-b'9']{2,128} b';'! { xs };
    """)
    subprocess.run(["lake", "env", "lean", "--run", "CountedTests.lean", retained.resolve()],
                   cwd=Path(__file__).resolve().parent, check=True)
    rust = rust_client(tmp, """
mod retained;
use rusty_lr::parser::{Parser, table::ParserTables};
fn main() {
    assert!(retained::Parser::get_tables().state_count() < 16);
    for n in [2, 3, 127, 128] {
        let mut input: Vec<u8> = (0..n).map(|j| b'0' + (j%10) as u8).collect();
        input.push(b';');
        let answer = retained::SContext::new().parse_with_witness(input.as_slice()).unwrap();
        assert_eq!(answer.value.as_slice(), &input[..n]);
        for split in 0..=input.len() {
            let mut c = retained::SContext::new();
            c.begin_witness().unwrap();
            c.feed_many(&input[..split]).unwrap();
            c.feed_many(&input[split..]).unwrap();
            let other = c.accept_with_witness().unwrap();
            assert_eq!(other.value, answer.value);
            assert_eq!(other.witness.to_string(), answer.witness.to_string());
        }
        println!("[{},{:?}]", answer.witness, answer.value);
    }
}
""", "counter-client")
    path = save(tmp / "path.json", dict(version=1, start=0, slots=[]))

    def args(cert, word, kind="u8"):
        return cert, save(tmp / "input.json", dict(start=0, kind=kind, tokens=list(map(ord, word)))), path

    def verify(cert, word, expected, kind="u8"):
        request = args(cert, word, kind)
        out = json.loads(run(CHECKER, "--emit-counted", *request).stdout)
        result = run(CHECKER, "--check-counted", *request, save(tmp / "out.json", out))
        assert result.stdout.strip() == b"Certified counted execution"
        visits = [s["visit"] for s in out["segments"] if s["visit"] is not None]
        assert [(v["left"], v["right"], v["kept"]) for v in visits] == expected, visits
        plan = dict(json.loads(cert.read_bytes()))["counted"]
        for v in visits:
            f = plan["fields"][v["field"]]
            rows = [plan["image"][f["exit"]] if count == f["max"]
                    else f["early"] if count < f["min"] else f["openRow"]
                    for count in range(1, v["right"] - v["left"] + 1)]
            assert v["rows"] == rows, (v, f)
        moves = [m for seg in out["segments"] for m in seg["moves"]]
        assert moves.count(0) == len(word) + 2 and moves[0] == moves[-1] == 0
        assert all(len(seg["moves"]) == 1 for seg in out["segments"] if seg["visit"] is None)
        return out

    def damaged(change):
        bad = deepcopy(out)
        seg = next(s for s in bad["segments"] if s["visit"] is not None)
        change(seg, seg["visit"])
        assert bad != out
        result = run(CHECKER, "--check-counted", *request, save(tmp / "bad.json", bad), reject=True)
        assert not result.stdout and b"different compact" in result.stderr, result

    assert [len(v) for _, v in rust] == [2, 3, 127, 128]
    for witness, values in rust:
        assert witness == dict(version=1, start=0, slots=[])
        save(path, witness)
        word = "".join(map(chr, values)) + ";"
        n = len(values)
        out = verify(retained, word, [(0, n, list(range(n)))])
        request = args(retained, word)
        damaged(lambda s, v: v.update(right=n-1))
        damaged(lambda s, v: v.update(look=v["look"]+1))
        damaged(lambda s, v: v.update(field=8))
        damaged(lambda s, v: v["kept"].reverse())
        damaged(lambda s, v: v["rows"].pop())
        damaged(lambda s, v: s["moves"].pop())
        damaged(lambda s, v: s.update(word=0))
    run(CHECKER, "--emit-counted", *request, "--steps", "1", reject=True)
    for word in ("", ";", "0;", "123", "012?", "9" * 129 + ";"):
        run(CHECKER, "--emit-counted", *args(retained, word), reject=True)

    ignored = counted("ignored", "%tokentype u8; S: [b'0'-b'9']{17,32}! b';'!;")
    verify(ignored, "5" * 17 + ";", [(0, 17, None)])
    verify(ignored, "5" * 32 + ";", [(0, 32, None)])
    optional = counted("optional", "%tokentype u8; S(Vec<u8, $allocator>): [b'0'-b'9']{0,128};")
    verify(optional, "", [])
    verify(optional, "1", [(0, 1, [0])])
    verify(optional, "12", [(0, 2, [0, 1])])
    for n in (127, 128):
        verify(optional, "1"*n, [(0, n, list(range(n)))])
    run(CHECKER, "--emit-counted", *args(optional, "1"*129), reject=True)

    short = counted("short", "%tokentype u8; S: [b'0'-b'9']{3,8}! b';'!;")
    for n in (3, 7, 8):
        verify(short, "0"*n + ";", [(0, n, None)])
    for n in (2, 9):
        run(CHECKER, "--emit-counted", *args(short, "0"*n + ";"), reject=True)

    shared_grammar = """
        %tokentype u8;
        S((Vec<u8, $allocator>, Vec<u8, $allocator>)):
            a=[b'0'-b'9']{2,128} b':'! b=[b'0'-b'9']{2,128} b';'! {(a,b)};
    """
    shared = counted("shared", shared_grammar)
    assert all(f["failedReturns"] for f in dict(json.loads(shared.read_bytes()))["counted"]["fields"])
    emit(cli, tmp, "control", "%start S;\n" + shared_grammar, "--optimize", "none")
    verify(shared, "12:345;", [(0, 2, [0, 1]), (3, 6, [3, 4, 5])])
    # Distinct fields can start in one row. Exercise both at each boundary.
    fields = counted("fields", """
        %tokentype u8;
        S: Record+;
        Record: [b'0'-b'9']{2,128}! b';'! | [b'a'-b'z']{3,128}! b';'!;
    """)
    plan = dict(json.loads(fields.read_bytes()))["counted"]["fields"]
    parts = ["55", "zzz", "1"*127, "x"*127, "0"*128, "y"*128]
    word = ";".join(parts) + ";"
    results = rust_client(tmp, """
mod fields;
mod shared;
mod control;
mod short;
fn main() {
    for n in [2, 3, 7, 8, 9] {
        let mut input = vec![b'0'; n];
        input.push(b';');
        for split in 0..=input.len() {
            let mut c = short::SContext::new();
            let ok = c.feed_many(&input[..split]).is_ok()
                && c.feed_many(&input[split..]).is_ok() && c.accept().is_ok();
            assert_eq!(ok, (3..=8).contains(&n), "length {n}, split {split}");
        }
    }
    macro_rules! expected {
        ($ctx:ty, $wrong:expr) => {{
            let mut ctx = <$ctx>::new();
            ctx.feed_many(&b"12"[..]).unwrap();
            let err = ctx.feed($wrong).unwrap_err();
            assert_eq!(err.input_index(), Some(2));
            err.as_syntax().unwrap().expected_token_str().unwrap()
                .map(|s| s.to_string()).collect::<Vec<_>>()
        }}
    }
    for wrong in [b';', b'x'] {
        let terms = expected!(shared::SContext, wrong);
        assert_eq!(terms, expected!(control::SContext, wrong));
        if wrong == b';' {
            assert_eq!(terms, ["b':'"]);
        } else {
            assert_eq!(terms, ["[b'0'-b'9']", "b':'"]);
        }
    }
    let input = b"WORD";
    let x = fields::SContext::new().parse_with_witness(input.as_slice()).unwrap();
    println!("{}", x.witness);
}
""".replace("WORD", word), "shared-counter-client")
    assert results == [dict(version=1, start=0, slots=[])]
    save(path, results[0])
    expected = []
    left = 0
    for item in parts:
        expected.append((left, left + len(item), None))
        left += len(item) + 1
    out = verify(fields, word, expected)
    visits = [s["visit"] for s in out["segments"] if s["visit"] is not None]
    for v, item in zip(visits, parts, strict=True):
        f = plan[v["field"]]
        assert f["min"] == (2 if item.isdigit() else 3)
    request = args(fields, word)
    first = plan[visits[0]["field"]]
    wrong = next(i for i, f in enumerate(plan)
                 if f["entry"] == first["entry"] and f["key"] != first["key"])
    damaged(lambda s, v: v.update(field=wrong))
    damaged(lambda s, v: v.update(kept=[]))
    damaged(lambda s, v: v.update(rows=list(reversed(v["rows"]))))
    damaged(lambda s, v: s.update(key=plan[wrong]["key"]))
    for key in ("version", "start"):
        bad = dict(out)
        bad[key] += 1
        run(CHECKER, "--check-counted", *request, save(tmp / "bad.json", bad), reject=True)
    text = counted("text", """
        %tokentype char;
        S(Vec<char, $allocator>): xs=['α'-'ω' '한' '😉']{5,256} ';'! {xs};
    """)
    verify(text, "한😉αωβ;", [(0, 5, list(range(5)))], "char")
    plain = emit(cli, tmp, "plain", "%tokentype u8; %start S; S: b'5';")
    result = run(CHECKER, "--emit-counted", *args(plain, "5"), reject=True)
    assert b"expected a counted translation" in result.stderr
    print("Checked counted runs, optional, discarded, shared and Unicode fields and Rust chunk splits")


if __name__ == "__main__":
    with TemporaryDirectory() as directory:
        main(Path(sys.argv[1]).resolve(), Path(directory))
