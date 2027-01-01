"""Check expansion of counted runs against real emitted parser tables."""

from copy import deepcopy
import json
from pathlib import Path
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
        assert all(len(v["rows"]) == v["right"] - v["left"] for v in visits)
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
    shared = counted("shared", """
        %tokentype u8;
        S((Vec<u8, $allocator>, Vec<u8, $allocator>)):
            a=[b'0'-b'9']{2,128} b':'! b=[b'0'-b'9']{2,128} b';'! {(a,b)};
    """)
    verify(shared, "12:345;", [(0, 2, [0, 1]), (3, 6, [3, 4, 5])])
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
