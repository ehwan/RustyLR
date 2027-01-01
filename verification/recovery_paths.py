"""Exercise complete recovery frontiers, locations and independent consumer checks."""

from copy import deepcopy
import json
from pathlib import Path
import sys
from tempfile import TemporaryDirectory

from check import CHECKER, run
from paths import emit, rust_client, save


def request(tmp, word):
    i = save(tmp / "input.json", dict(start=0, kind="char", tokens=list(map(ord, word))))
    spans = [dict(start=1 + 4*j, stop=2 + 4*j) for j in range(len(word))]
    loc = save(tmp / "locations.json", dict(spans=spans, eof=4*len(word)))
    return i, loc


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
    print("Checked recovery frontiers, retry, discard, EOF and five generated Rust spans")


if __name__ == "__main__":
    with TemporaryDirectory() as directory:
        main(Path(sys.argv[1]).resolve(), Path(directory))
