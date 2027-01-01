"""Compare DFS orders for one C conflict using recorded Rust parser results."""

import argparse
import json

SAMPLES = ("const T (*p);", "int a[3];", "int x;")
# Rows follow SAMPLES. Each pair counts buffered token attempts, shift first
# then reduce first. Only the first two inputs contribute to the workload.
MEASURED = {
    "first": ((0, 2), (1, 0), (0, 0)),
    "all": ((3, 2), (1, 2), (2, 2)),
}
ROLES = {"0": None, "1": "type_specifier", "2": "direct_declarator"}


def costs(a_count, mode):
    a, b, _ = MEASURED[mode]
    return tuple(a_count * x + (100 - a_count) * y for x, y in zip(a, b))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--a-count", type=int, help="copies of input A in 100 parses of A or B")
    parser.add_argument("--mode", choices=MEASURED, default="first",
                        help="first result (default) or exhaustive enumeration")
    parser.add_argument("--ask", action="store_true", help="choose a reading for int x;")
    parser.add_argument("--verify", action="store_true",
                        help="rebuild the C fixture and verify the recorded measurements")
    args = parser.parse_args()
    if args.verify:
        if not __debug__:
            parser.error("verification requires Python assertions")
        from verify import verify
        verify(SAMPLES, MEASURED)
        return
    if args.a_count is not None and not 0 <= args.a_count <= 100:
        parser.error("--a-count must be between 0 and 100")

    print("C syntax only | declaration_specifier+ followed by ident")
    print("A   Only the shift path succeeds        const T (*p);   T is a type name")
    print("B   Only the reduction path succeeds    int a[3];       a is a declarator")
    print("\nBoth paths accept int x; before type checking.")
    print("1  Read x as another type specifier (shift first)")
    print("2  Read x as the declarator (reduce first)")
    print("0  No preference")
    print("parse() returns the first tree. parse_all() yields both in order.")
    print("Changing the order here would also affect A and B. This preview edits no files.")
    choice = "0"
    if args.ask:
        try:
            choice = input("Which reading should come first? [0] ").strip() or "0"
        except EOFError:
            pass
        if choice not in ROLES:
            parser.error("choose 0, 1 or 2")

    if args.a_count is None:
        print("\nNo input mix supplied. Use --a-count to compare replay work.")
    else:
        s, r = costs(args.a_count, args.mode)
        mode = "First result" if args.mode == "first" else "All results"
        print(f"\n{mode} | {args.a_count} copies of A and {100 - args.a_count} of B")
        print(f"Buffered token attempts | shift first {s} | reduce first {r}")
        if s == r:
            print("The replay counts are equal.")
        else:
            lower = "1" if s < r else "2"
            print(f"The order with fewer attempts also selects reading {lower} for int x;")
            if choice not in ("0", lower):
                print("That conflicts with your preferred reading.")
    if args.ask:
        print(json.dumps({"input": SAMPLES[2], "first_role_of_x": ROLES[choice]}))


if __name__ == "__main__":
    main()
