"""Exercise complete recovery frontiers, locations and independent consumer checks."""

from copy import deepcopy
import json
from pathlib import Path
import sys
from tempfile import TemporaryDirectory

from check import CHECKER, run
from paths import check_path, emit, rust_client, save


def request(tmp, word):
    i = save(tmp / "input.json", dict(start=0, kind="char", tokens=list(map(ord, word))))
    spans = [dict(start=1 + 4*j, stop=2 + 4*j) for j in range(len(word))]
    loc = save(tmp / "locations.json", dict(spans=spans, eof=4*len(word)))
    return i, loc


def folded_spans(cli, tmp):
    """Compare folded list appends, holes and empty source ranges with Rust."""
    examples = [
        ("plain", "'x'!+", ["ab", "axb", "axxb", "axx?b", "axx??b", "axxxxx?b"]),
        ("separated", "$sep('x'!,',',+)", ["ab", "axb", "ax,xb", "ax,x?b", "ax,x??b", "ax,x,x,?b"]),
    ]
    for kind, term, words in examples:
        for layout in ("dense", "sparse"):
            name = kind + layout
            grammar = """
                %tokentype char; %start S;
                %location core::ops::Range<usize>;
                S($location): 'a' error 'b' { @error } | 'a' TERM ';' {{0..0}};
            """.replace("TERM", term)
            cert = emit(cli, tmp, name, grammar, "--optimize", "speed", "--layout", layout)
            records = json.loads(cert.read_bytes())
            assert any(edge["fold"][0] for tag, table in records if tag == "table"
                       for row in table["input"] for edge in row["shifts"])
            actual = rust_client(tmp, """
mod MOD;
fn main() {
    for zero in [false, true] {
        for word in WORDS {
            let pairs = word.chars().enumerate().map(|(i, c)| (c, 1+4*i..1+4*i+usize::from(!zero)));
            let v = MOD::SContext::new().parse_with_locations(pairs).unwrap();
            println!("[{},{}]", v.start, v.end);
        }
    }
}
""".replace("MOD", name).replace("WORDS", json.dumps(words)), "folded-recovery")
            assert len(actual) == 2 * len(words)
            for j, (word, expected) in enumerate(zip(words * 2, actual)):
                i, loc = request(tmp, word)
                if j >= len(words):
                    data = json.loads(loc.read_bytes())
                    for span in data["spans"]:
                        span["stop"] = span["start"]
                    save(loc, data)
                report = json.loads(run(CHECKER, "--emit-recovery", cert, i, loc).stdout)
                run(CHECKER, "--check-recovery", cert, i, loc, save(tmp / "out.json", report))
                [events] = report["paths"]
                repairs = [event["repair"] for event in events if event["repair"]]
                assert len(repairs) == max(1, word.count("?"))
                span = repairs[-1]["location"]["span"]
                assert [span["start"], span["stop"]] == expected, (word, repairs, expected)


def main(cli, tmp):
    cert = emit(cli, tmp, "parser", """
        %tokentype char;
        %start S;
        %optimize none;
        %location core::ops::Range<usize>;
        S($location): 'a' error 'b' { @error } | 'a' 'x' 'y' 'z' {{ 0..0 }};
    """)
    results = rust_client(tmp, """
mod parser;
fn main() {
    for word in ["ab", "axb", "a?b", "ax?b", "ax??b"] {
        let pairs = word.chars().enumerate().map(|(i,c)| (c, 1+4*i..2+4*i));
        let loc = parser::SContext::new().parse_with_locations(pairs).unwrap();
        println!("[{},{}]", loc.start, loc.end);
    }
}
""", "recovery-client")

    # On an error-enabled grammar, strict recording accepts only
    # ordinary syntax. Replay the actual witness on the decoded parser.
    [witness] = rust_client(tmp, """
mod parser;
fn main() {
    let mut ctx = parser::SContext::new();
    assert!(ctx.begin_witness().is_err());
    ctx.begin_strict_witness().unwrap();
    assert!(ctx.parse_with_witness("ax?b").is_err());
    ctx.reset();
    ctx.begin_strict_witness().unwrap();
    println!("{}", ctx.parse_with_witness("axyz").unwrap().witness);
}
""", "strict-recovery")
    for word in ("axyz", "ax?b"):
        check_path(tmp, cert, dict(start=0, kind="char", tokens=list(map(ord, word))), witness,
                   error=None if word == "axyz" else "blocked")

    def report(word):
        i, loc = request(tmp, word)
        out = json.loads(run(CHECKER, "--emit-recovery", cert, i, loc).stdout)
        check(out)
        assert all(len(events) == len(word) + 2 for events in out["paths"])
        return out

    def check(out, *options, error=None):
        result = run(CHECKER, "--check-recovery", cert, tmp / "input.json", tmp / "locations.json",
                     save(tmp / "report.json", out), *options, reject=error is not None)
        if error:
            assert not result.stdout and error.encode() in result.stderr, result
        else:
            assert result.stdout.strip() == b"Certified syntax recovery paths", result

    def change(out, mutate):
        other = deepcopy(out)
        mutate(other["paths"])
        assert other != out
        check(other, error="different recovery")

    assert results == [[2, 2], [5, 6], [5, 6], [5, 10], [5, 14]], results
    for word, (start, stop) in zip(("ab", "axb", "a?b", "ax?b", "ax??b"), results):
        out = report(word)
        [events] = out["paths"]
        repairs = [e for e in events if e["repair"] is not None]
        assert len(repairs) == max(1, word.count("?")), out
        assert repairs[0]["repair"]["popped"] == int("x" in word), out
        assert (repairs[-1]["choice"] is None) == ("?" in word), out
        assert repairs[-1]["repair"]["location"] == dict(
            span=dict(start=start, stop=stop), occupied=word != "ab"), out

    out = report("ax?b")
    change(out, lambda p: p[0][3]["repair"].update(popped=0))
    change(out, lambda p: p[0][3]["repair"].update(choice=1))
    change(out, lambda p: p[0][3]["repair"]["location"]["span"].update(start=1))
    change(out, lambda p: p[0][3].update(choice=0))
    change(out, lambda p: p[0][-1].update(reductions=[]))
    check(out, "--steps", "1", error="probe limit")
    save(tmp / "locations.json", dict(spans=[], eof=0))
    check(out, error="one span per token")
    assert not report("a")["paths"]  # EOF never inserts error.
    assert not report("b")["paths"]  # No recovery point on this prefix.
    out = report("a?b")
    i, loc = request(tmp, "a?b")
    spans = json.loads(loc.read_bytes())
    spans["spans"][1]["stop"] = 5
    save(loc, spans)
    zero = json.loads(run(CHECKER, "--emit-recovery", cert, i, loc).stdout)
    assert zero["paths"][0][2]["repair"]["location"] == dict(
        span=dict(start=5, stop=5), occupied=True)
    check(out, error="different recovery")
    spans["spans"][1]["stop"] = 10
    save(loc, spans)
    check(out, error="invalid recovery token location")

    for both in (False, True):
        second = "error" if both else ""
        cert = emit(cli, tmp, "fork", f"""
            %tokentype char;
            %start S;
            S: A '!' error 'b' | B '!' {second} 'b';
            A: 'a';
            B: 'a';
        """)
        out = report("a!b")
        assert len(out["paths"]) == (2 if both else 1), out
        assert all((p[3]["repair"] is not None) == both for p in out["paths"]), out
        if both:
            assert [p[2]["choice"] for p in out["paths"]] == [0, 1]
            change(out, lambda p: p.pop())
            change(out, lambda p: p.reverse())
            change(out, lambda p: p.append(p[0]))
        out = report("a!?b")
        assert len(out["paths"]) == (2 if both else 1), out
        assert all(p[3]["repair"] is not None for p in out["paths"]), out
    for level in ("none", "speed"):
        for name, middle, word, span, count, rules in [
            ("popped", "", "axb", [5, 6], 2, []),
            ("reduced", "E", "ab", [2, 2], 0, [2]),
        ]:
            cert = emit(cli, tmp, name, """
                %tokentype char; %start S; %location core::ops::Range<usize>;
                S($location): 'a' E 'x' 'y' {{0..0}} | 'a' MID error 'b' { @error };
                E: ;
            """.replace("MID", middle), "--optimize", level)
            [events] = report(word)["paths"]
            [cut] = [e["repair"] for e in events if e["repair"]]
            assert cut["popped"] == count and cut["reductions"] == rules
            assert cut["location"]["span"] == dict(start=span[0], stop=span[1])
            assert rust_client(tmp, """
mod MOD;
fn main() {
    let pairs = "WORD".chars().enumerate().map(|(i,c)| (c, 1+4*i..2+4*i));
    let v = MOD::SContext::new().parse_with_locations(pairs).unwrap();
    println!("[{},{}]", v.start, v.end);
}
""".replace("MOD", name).replace("WORD", word), "epsilon-repair") == [span]

        cert = emit(cli, tmp, "cuts", """
            %tokentype char; %start S;
            S(i32): A error T 'b' { 10*A+T } | B error T 'b' { 10*B+T } | 'a' 'x' 'y' {{0}};
            A(i32): 'a' {{1}}; B(i32): 'a' {{2}};
            T(i32): {{1}} | {{2}};
        """, "--optimize", level)
        out = report("axb")
        retries = [p[3] for p in out["paths"]]
        cuts = [e["repair"] for e in retries]
        assert [(c["popped"], c["choice"], c["reductions"]) for c in cuts] == [
            (1, 0, [3]), (1, 0, [3]), (1, 1, [4]), (1, 1, [4])]
        assert [(e["choice"], e["reductions"]) for e in retries] == [(0, [5]), (1, [6])] * 2
        actual = rust_client(tmp, """
mod cuts;
fn main() {
    for v in cuts::SContext::new().parse_all("axb").unwrap() {
        println!("{}", v.unwrap());
    }
}
""", "repair-order")
        assert actual == [10*(c["choice"]+1) + e["choice"]+1 for c, e in zip(cuts, retries)]
        change(out, lambda p: p[2][3]["repair"].update(choice=0))
        change(out, lambda p: p[1][3].update(choice=0))
        change(out, lambda p: p[0][3]["repair"].update(reductions=[4]))
        change(out, lambda p: p.reverse())

        cert = emit(cli, tmp, "repeat", "%tokentype char; %start S; S: 'a' error+ 'b';",
                    "--optimize", level)
        [events] = report("a??b")["paths"]
        assert [e["repair"]["location"]["span"] for e in events if e["repair"]] == [
            dict(start=5, stop=6), dict(start=9, stop=10)]
    folded_spans(cli, tmp)
    print("Checked recovery, strict recording, retry, discard, EOF and 57 generated Rust spans")


if __name__ == "__main__":
    with TemporaryDirectory() as directory:
        main(Path(sys.argv[1]).resolve(), Path(directory))
