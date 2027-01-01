include!(concat!(env!("OUT_DIR"), "/pair.rs"));

fn main() {
    use rusty_lr::parser::semantic_value::SemanticValue;
    const {
        assert!(Data::MOVE_UNIT_LOCATION);
        assert!(!Data::ELIDE_NOOP_LOCATION_STACK);
    }
    // A zero-width middle token still contributes its own location.
    for lhs in ['9', 'z'] {
        for sep in ['3', '-', 'z'] {
            for rhs in ['2', 'z'] {
                let tokens = [(lhs, 2..3), (sep, 5..5), (rhs, 11..13)];
                let value = PairContext::new().parse_with_locations(tokens).unwrap();
                assert_eq!(value, (lhs as i32 - rhs as i32, 2, 5, 11, 13));
            }
        }
    }
    // The result of the middle Digit would be discarded on success.
    let err = PairContext::new()
        .parse_with_locations([('9', 2..3), ('z', 7..7), ('2', 11..13)])
        .unwrap_err();
    let branch = &err.as_syntax().unwrap().branch_errors[0];
    assert_eq!(branch.reduce_action_error(), Some(&"rejected digit"));
    eprintln!("Rust parser accepted 12 inputs and preserved rejection at the discarded Digit");
    // Call the generated reductions with a live caller below the RHS.
    for (reduce, end, expected) in [
        (
            Data::reduce_Pair_0 as fn(&mut _, &mut _, _, &_) -> _,
            13,
            (7, 2, 5, 11, 13),
        ),
        (Data::swap_data, 13, (-7, 2, 5, 11, 13)),
        (Data::swap_locations, 13, (7, 11, 5, 2, 13)),
        // Negative control outside the model. Supply an incorrect parent span.
        (Data::reduce_Pair_0, 99, (7, 2, 5, 11, 99)),
    ] {
        let mut data = Vec::new();
        data.extend([
            Data::__terminals('p'),
            Data::__terminals('9'),
            Data::Empty,
            Data::__terminals('2'),
        ]);
        let mut loc = Vec::new();
        loc.extend([0..1, 2..3, 5..5, 11..13]);
        reduce(&mut data, &mut loc, true, &(2..end)).unwrap();
        let [Data::__terminals('p'), Data::__variant1(actual)] = &data[..] else {
            panic!("wrong result frame");
        };
        assert_eq!(*actual, expected);
        assert_eq!(loc.as_slice(), &[0..1]);
        eprintln!("Rust reduction on 932 with parent 2..{end} returned {actual:?}");
    }
    // The runtime has already moved the sole child location into location0.
    for (reduce, push, retained) in [
        (
            Data::reduce_Digit_1 as fn(&mut _, &mut _, _, &_) -> _,
            true,
            true,
        ),
        (Data::reduce_Digit_1, false, false),
        (Data::always_store, false, true),
    ] {
        let mut data = Vec::new();
        data.push(Data::__terminals('z'));
        let mut loc = Vec::new();
        loc.push(0..1);
        reduce(&mut data, &mut loc, push, &(5..5)).unwrap();
        assert!(matches!(
            (retained, &data[..]),
            (true, [Data::__terminals('z')]) | (false, [Data::Empty])
        ));
        assert_eq!(loc.as_slice(), &[0..1]);
    }
    eprintln!("With push=false, Digit left Empty and the unguarded mutant retained 'z'");
    println!("{}", include_str!(concat!(env!("OUT_DIR"), "/pair.json")));
}
