pub mod parser;

fn main() {
    let mut context = parser::EContext::with_default_userdata();

    let input = "1+2*3+4";
    for ch in input.chars() {
        println!("feed: {}, possible: {}", ch, context.can_feed(&ch));
        match context.feed(ch) {
            Ok(()) => {
                println!("checkpoints: {}", context.checkpoint_count());
            }
            Err(e) => {
                println!("Error: {}", e);
                return;
            }
        }
        context.debug_check();
    }
    let result = match context.accept() {
        Ok((result, _)) => result,
        Err(e) => {
            println!("Error: {}", e);
            return;
        }
    };
    println!("Result: {}", result);

    let input = "1+2**3+4";
    let mut context = parser::EBfsContext::with_default_userdata();
    for ch in input.chars() {
        println!("feed: {}, can_feed(): {}", ch, context.can_feed(&ch));
        match context.feed(ch) {
            Ok(_) => {
                println!("nodes: {}", context.len_paths());
            }
            Err(e) => {
                println!("Error: {}", e);
                return;
            }
        }
    }

    for (result, _) in context.accept_all().unwrap() {
        println!("Result: {}", result);
    }

    // for mut n in c.current_nodes.nodes.into_iter() {
    //     loop {
    //         println!("{}", n.state());
    //         if let Some(par) = n.parent() {
    //             n = std::rc::Rc::clone(par);
    //         } else {
    //             break;
    //         }
    //     }
    //     println!("---");
    // }
}

#[test]
fn test_parser() {
    let mut context = parser::EBfsContext::with_default_userdata();
    let input1 = "  1 + 2 * 3 * 4 + 5 * 6 + 7 ";
    for ch in input1.chars() {
        context.feed(ch).unwrap();
    }

    let answer = 1 + 2 * 3 * 4 + 5 * 6 + 7;

    let mut results = context
        .accept_all()
        .unwrap()
        .map(|(result, _)| result)
        .collect::<Vec<_>>();
    results.sort();
    assert_eq!(results.len(), 1);
    assert_eq!(results, [answer]);

    let mut dfs = parser::EContext::with_default_userdata();
    for ch in input1.chars() {
        dfs.feed(ch).unwrap();
        dfs.debug_check();
    }
    let (dfs_result, _) = dfs.accept().unwrap();
    assert_eq!(dfs_result, answer);
}

#[test]
fn test_multiple_start_symbols() {
    // Test parsing with the EContext (DFS default) and EBfsContext entry points
    {
        let mut context = parser::EBfsContext::with_default_userdata();
        let mut dfs = parser::EContext::with_default_userdata();
        for ch in "12+34".chars() {
            context.feed(ch).unwrap();
            dfs.feed(ch).unwrap();
            dfs.debug_check();
        }
        let (val, _) = context.accept().unwrap();
        let (dfs_val, _) = dfs.accept().unwrap();
        assert_eq!(val, 46);
        assert_eq!(dfs_val, 46);
    }

    // Test parsing with the NumberContext (DFS default) and NumberBfsContext entry points
    {
        let mut context = parser::NumberBfsContext::with_default_userdata();
        let mut dfs = parser::NumberContext::with_default_userdata();
        for ch in " 567 ".chars() {
            context.feed(ch).unwrap();
            dfs.feed(ch).unwrap();
            dfs.debug_check();
        }
        let (val, _) = context.accept().unwrap();
        let (dfs_val, _) = dfs.accept().unwrap();
        assert_eq!(val, 567);
        assert_eq!(dfs_val, 567);
    }
}
