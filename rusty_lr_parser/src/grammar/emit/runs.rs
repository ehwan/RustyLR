//! Specializations for deterministic eager batches using implicit payload tags.
use super::{Grammar, list};
use crate::utils;
use proc_macro2::{Ident, Span, TokenStream};
use quote::{format_ident, quote};

impl Grammar {
    // Recognize E op atom • op. The final automaton must reduce atom
    // to E, then E op E to E, and shift the ignored operator back to
    // its original state. Verify the remaining predecessor at runtime.
    pub(super) fn reduction_cycles(
        &self,
        variants: &[Ident],
        direct_terms: &std::collections::BTreeMap<usize, Ident>,
        appended: &std::collections::BTreeMap<(usize, usize), (usize, Ident)>,
        terminal_lists: &std::collections::BTreeMap<(usize, usize), (usize, Ident)>,
    ) -> Option<(TokenStream, TokenStream)> {
        use crate::nonterminal_info::ReduceAction;
        use rusty_lr_core::{Symbol, TerminalSymbol::Terminal};
        if !self.use_payload_stack()
            || self.is_tokentype_boxed
            || self.custom_location
            || self.states.len() > 256
        {
            return None;
        }
        use std::collections::{BTreeMap, BTreeSet};
        let module = &self.module_prefix;
        let mut budget = 32usize;
        let mut arms = TokenStream::new();
        let mut routines = TokenStream::new();
        let mut family = None;
        let mut operands = BTreeMap::new();
        let mut operators = BTreeMap::new();
        let mut pairs = BTreeSet::new();
        let token = &self.token_typename;
        let location = &self.location_typename;
        let user = &self.userdata_typename;
        let error = &self.error_typename;
        let data = Ident::new(utils::USER_DATA_PARAMETER_NAME, Span::call_site());
        let mut helpers = std::collections::BTreeMap::new();
        // Use the normal reducers for action chains, positional aliases and
        // locations. Both operands must actually be live on the typed stack.
        let simple = |r: &crate::nonterminal_info::Rule| {
            r.tokens.iter().enumerate().all(|(i, t)| {
                t.reduce_action_chains.is_empty()
                    && !r.reduce_action_contains_ident(&format!("__rustylr_location_{i}"))
                    && !r.reduce_action_contains_ident(&format!("__rustylr_data_{i}"))
                    && t.mapto.as_ref().is_none_or(|id| {
                        // Ordinary reducers bind names in a nested scope.
                        // A helper parameter cannot shadow another argument.
                        !matches!(id.value().as_str(), "lookahead" | "__rustylr_location0")
                            && id.value().as_str() != utils::USER_DATA_PARAMETER_NAME
                            && !r.reduce_action_contains_ident(&format!(
                                "__rustylr_location_{}",
                                id.value()
                            ))
                    })
            })
        };
        for (op_state, s) in self.states.iter().enumerate() {
            if s.chain.is_some() {
                continue;
            }
            for &(atom, target) in &s.shift_goto_map_term {
                if !target.push || target.fold.rule().is_some() {
                    continue;
                }
                let end = &self.states[target.state];
                for &(op, ref ids) in &end.reduce_map {
                    let [first] = ids.as_slice() else { continue };
                    let Terminal(_) = op else { continue };
                    let (nt, a) = self.rule_id_to_indices(*first)?;
                    let info = &self.nonterminals[nt];
                    let leaf = &info.rules[a];
                    if !matches!(leaf.tokens.as_slice(),[t] if t.symbol==Symbol::Terminal(atom))
                        || !matches!(leaf.reduce_action, Some(ReduceAction::Custom(_)))
                    {
                        continue;
                    }
                    let Some((_, mid)) = s
                        .shift_goto_map_nonterm
                        .iter()
                        .find(|(x, m)| *x == nt && m.push)
                    else {
                        continue;
                    };
                    let Some((_, rules)) = self.states[mid.state]
                        .reduce_map
                        .iter()
                        .find(|(t, _)| *t == op)
                    else {
                        continue;
                    };
                    let [second] = rules.as_slice() else { continue };
                    let (lhs, b) = self.rule_id_to_indices(*second)?;
                    if lhs != nt {
                        continue;
                    }
                    let bin = &info.rules[b];
                    if !matches!(bin.tokens.as_slice(),[x,t,y] if x.symbol==Symbol::NonTerminal(nt) && x.symbol==y.symbol && t.symbol==Symbol::Terminal(op))
                        || !matches!(bin.reduce_action, Some(ReduceAction::Custom(_)))
                    {
                        continue;
                    }
                    let bases = self
                        .states
                        .iter()
                        .enumerate()
                        .filter_map(|(idx, base)| {
                            base.shift_goto_map_term
                                .iter()
                                .any(|&(t, shift)| {
                                    t == op
                                        && shift.state == op_state
                                        && !shift.push
                                        && shift.fold.rule().is_none()
                                })
                                .then_some(idx)
                        })
                        .collect::<Vec<_>>();
                    if bases.is_empty() {
                        continue;
                    }
                    budget = budget.checked_sub(1)?;
                    let Some(ty) = info.ruletype.as_ref() else {
                        continue;
                    };
                    if info.ruletype_boxed
                        || !simple(leaf)
                        || !simple(bin)
                        || !self.rule_token_data_observed(leaf, 0)
                        || !self.rule_token_data_observed(bin, 0)
                        || !self.rule_token_data_observed(bin, 2)
                        || self.rule_token_data_observed(bin, 1)
                    {
                        continue;
                    }
                    // Keep one expression type in locals. Unrelated nonterminals
                    // still use the ordinary state dispatcher.
                    if *family.get_or_insert(nt) != nt {
                        continue;
                    }
                    let one = format_ident!("__atom_{}", first);
                    let two = format_ident!("__combine_{}", second);
                    let x = leaf.token_binding_ident(0);
                    let left_arg = bin.token_binding_ident(0);
                    let right_arg = bin.token_binding_ident(2);
                    let Some(ReduceAction::Custom(leaf_body)) = &leaf.reduce_action else {
                        continue;
                    };
                    let Some(ReduceAction::Custom(bin_body)) = &bin.reduce_action else {
                        continue;
                    };
                    // Keep the user action in its own function on Data. In
                    // particular, ? must reject the same reduction and the
                    // current lookahead must remain available for errors.
                    for (id, name, args, body) in [
                        (*first, &one, quote!(mut #x:#token), &leaf_body.body),
                        (
                            *second,
                            &two,
                            quote!(mut #left_arg:#ty,mut #right_arg:#ty),
                            &bin_body.body,
                        ),
                    ] {
                        helpers.entry(id).or_insert_with(||quote!{
                            #[inline(always)]
                            fn #name(#args,lookahead:&#module::TerminalSymbol<#token>,#data:&mut #user,__rustylr_location0:&mut #location)->Result<#ty,#error>{
                                Ok(#body)
                            }
                        });
                    }
                    let class = self.terminal_index(op);
                    let last = target.state;
                    let atom_class = self.terminal_index(atom);

                    let operand = (last, *first);
                    if operands
                        .insert(atom_class, operand)
                        .is_some_and(|old| old != operand)
                    {
                        return None;
                    }
                    let variant = &variants[nt];
                    let routine = format_ident!("__repeat_{}", budget);
                    routines.extend(quote!{
                        #[inline(never)]
                        fn #routine<I:#module::parser::table::Index,T:Iterator<Item=(#token,#location,usize)>>(
                            stack:&mut __Payloads,cursor:#module::parser::semantic_value::BinaryRun<'_,Data,I,T>,base:usize,class:usize
                        )->Result<(),(usize,#error)>{
                            let #module::parser::semantic_value::BinaryRun{states,tables:_,user,input,consumed,look}=cursor;

                            // The goto and ignored operator exactly recreate
                            // the previous two states. Only the atom state
                            // disappears, and the next atom restores it.
                            let mut acc=stack.#variant.pop().unwrap();
                            let mut current=stack.__terminals.pop().unwrap();
                            loop {
                                let term=&look.as_ref().unwrap().0;
                                let next=Data::#one(current,term,user,&mut Default::default()).map_err(|e|(#op_state,e))?;
                                acc=Data::#two(acc,next,term,user,&mut Default::default()).map_err(|e|(base,e))?;
                                *consumed+=1;
                                *look=None;
                                let Some((token,loc,c))=input.next() else {states.pop();break};
                                if c!=#atom_class{
                                    states.pop();
                                    *look=Some((#module::TerminalSymbol::Terminal(token),loc,c));
                                    break;
                                }
                                *consumed+=1;
                                let Some((t,l,c))=input.next() else {stack.__terminals.push(token);break};
                                *look=Some((#module::TerminalSymbol::Terminal(t),l,c));
                                if c!=class{stack.__terminals.push(token);break;}
                                current=token;
                            }
                            stack.#variant.push(acc);
                            Ok(())
                        }
                    });
                    arms.extend(quote!{
                        (#last,#class,#op_state) if matches!(left,#(#bases)|*) && tables.gotos[base*tables.goto_width+#nt] as usize==(left | 0x8000)=>{
                                return Data::#routine(stack,#module::parser::semantic_value::BinaryRun{states,tables,user,input,consumed,look},base,class);
                        }
                    });
                    let operator = (op_state, mid.state, *second, bases);
                    if operators.get(&class).is_some_and(|old| *old != operator) {
                        return None;
                    }
                    operators.insert(class, operator);
                    pairs.insert((atom_class, class));
                }
            }
        }
        let nt = family?;
        // Every operator must allow every leaf, with identical leaf
        // state and reducer. The diagonal checks above then also prove
        // that each leaf reduces on every operator in this family.
        if pairs.len() != operators.len() * operands.len() {
            return None;
        }
        let variant = &variants[nt];
        let mut lefts = operators.values().next()?.3.clone();
        let mut low = BTreeSet::new();
        let mut high = BTreeSet::new();
        let mut op_states = BTreeSet::new();
        for (&class, (op, mid, _, bases)) in &operators {
            if !op_states.insert(*op) {
                return None;
            }
            lefts.retain(|l| bases.contains(l));
            for &(t, m) in &self.states[*mid].shift_goto_map_term {
                if !matches!(t, Terminal(_)) {
                    continue;
                }
                let next = self.terminal_index(t);
                if operators.contains_key(&next) {
                    low.insert(class);
                    high.insert(next);
                    if m.push || m.fold.rule().is_some() || m.state != operators[&next].0 {
                        return None;
                    }
                }
            }
        }
        if lefts.is_empty()
            || !low.is_disjoint(&high)
            || (!high.is_empty() && low.len() + high.len() != operators.len())
        {
            return None;
        }
        // Validate every cross-operator cell, including equal-precedence
        // alternatives. Only a low/high pair may shift before reducing.
        for (&class, (_, mid, rule, _)) in &operators {
            let state = &self.states[*mid];
            for &next in operators.keys() {
                let matches_class = |t| matches!(t, Terminal(_)) && self.terminal_index(t) == next;
                if low.contains(&class) && high.contains(&next) {
                    if !state
                        .shift_goto_map_term
                        .iter()
                        .any(|&(t, _)| matches_class(t))
                    {
                        return None;
                    }
                } else if !state
                    .reduce_map
                    .iter()
                    .any(|(t, ids)| matches_class(*t) && ids.as_slice() == [*rule])
                {
                    return None;
                }
            }
        }
        let mut enter = TokenStream::new();
        let mut on_op = TokenStream::new();
        let mut combine = TokenStream::new();
        let mut on_atom = TokenStream::new();
        let mut atom_actions = TokenStream::new();
        let mut atom_states = BTreeSet::new();
        // Carry just the terminal class in the loop. Resolve the shift
        // and goto states only to report an error or resume the LR driver.
        for (&class, &(op, mid, rule, _)) in &operators {
            let name = format_ident!("__combine_{}", rule);

            enter.extend(quote!(#op=>#class,));
            on_op.extend(quote!(#class=>(#op,#mid),));
            combine.extend(quote!(#class=>Data::#name(a,b,term,user,&mut Default::default()),));
        }
        for (&class, &(state, rule)) in &operands {
            if !atom_states.insert(state) {
                return None;
            }
            let name = format_ident!("__atom_{}", rule);
            on_atom.extend(quote!(#class=>#state,));
            atom_actions.extend(quote!(#state=>Data::#name(t,term,user,&mut Default::default()),));
        }
        // Share the entire call when only the byte tag changes.
        // Restrict this to direct operands and simple wrapper calls, so
        // the rewritten expression preserves argument order and hygiene.
        let shared = (|| {
            use syn::{Expr, Lit, Stmt};
            let mut common = None;
            let mut tags = TokenStream::new();
            let mut sample = None;
            for (&op, &(_, _, rule, _)) in &operators {
                let (_, idx) = self.rule_id_to_indices(rule)?;
                let bin = &self.nonterminals[nt].rules[idx];
                let Some(ReduceAction::Custom(action)) = &bin.reduce_action else {
                    return None;
                };
                let block = syn::parse2::<syn::Block>(action.body.clone()).ok()?;
                let [Stmt::Expr(Expr::Call(call), None)] = block.stmts.as_slice() else {
                    return None;
                };
                let path = |x: &Expr| {
                    matches!(x,Expr::Path(p) if p.attrs.is_empty()
                    && p.qself.is_none() && p.path.segments.len()>1
                    && p.path.segments.iter().all(|s|s.arguments.is_none()))
                };
                if !call.attrs.is_empty() || !path(&call.func) || call.args.len() != 3 {
                    return None;
                }
                let Expr::Lit(lit) = &call.args[0] else {
                    return None;
                };
                if !lit.attrs.is_empty() || !matches!(lit.lit, Lit::Byte(_)) {
                    return None;
                }
                let lhs = bin.token_binding_ident(0);
                let rhs = bin.token_binding_ident(2);
                if lhs == "__rustylr_tag" || rhs == "__rustylr_tag" {
                    return None;
                }
                for (expr, id) in [(&call.args[1], &lhs), (&call.args[2], &rhs)] {
                    let wrapped = matches!(expr,Expr::Call(c) if c.attrs.is_empty()
                        && c.args.len()==1 && list::binding(&c.args[0],id) && path(&c.func));
                    if !list::binding(expr, id) && !wrapped {
                        return None;
                    }
                }
                let mut body = call.clone();
                body.args[0] = syn::parse_quote!(__rustylr_tag);
                if common.as_ref().is_some_and(|x| x != &body) {
                    return None;
                }
                common = Some(body);
                sample = Some((lhs, rhs));
                tags.extend(quote!(#op=>#lit,));
            }
            let call = common?;
            let (lhs, rhs) = sample?;
            let ty = self.nonterminals[nt].ruletype.as_ref()?;
            Some(quote! {
                #[inline(always)]
                fn __binary_new(__rustylr_tag:u8,#lhs:#ty,#rhs:#ty)->#ty{#call}
                #[inline(always)]
                fn __binary_dispatch(op:usize,a:#ty,b:#ty)->#ty{
                    let tag=match op{#tags _=>unreachable!()};
                    Self::__binary_new(tag,a,b)
                }
            })
        })();
        let fuse = |op: TokenStream| {
            if shared.is_some() {
                quote!(Ok::<_,#error>(Data::__binary_dispatch(#op,a,b)))
            } else {
                quote!(match #op{#combine _=>unreachable!()})
            }
        };
        let upper_combine = fuse(quote!(upper));
        let lower_combine = fuse(quote!(op));
        // Keep the concrete leaf constructor visible at the point where
        // the binary action consumes its right operand. This lets LLVM
        // move just the active fields of large enums into a child box.
        // Bound duplication to small, shared constructor families.
        let with_leaf = |action: &TokenStream, shift: TokenStream, base: TokenStream| {
            if shared.is_none() || operands.len() > 4 {
                return quote!({
                    let b=match leaf_state{#atom_actions _=>unreachable!()}.map_err(|e|(#shift,e))?;
                    #action.map_err(|e|(#base,e))?
                });
            }
            let arms = operands.values().map(|&(state, rule)| {
                let leaf = format_ident!("__atom_{}", rule);
                quote!(#state=>{
                    let b=Data::#leaf(t,term,user,&mut Default::default()).map_err(|e|(#shift,e))?;
                    #action.map_err(|e|(#base,e))?
                })
            });
            quote!(match leaf_state{#(#arms)* _=>unreachable!()})
        };
        let upper_leaf = with_leaf(
            &upper_combine,
            quote!(restore(upper).0),
            quote!(restore(op).0),
        );
        let lower_leaf = with_leaf(&lower_combine, quote!(restore(op).0), quote!(base));
        let routine = if high.is_empty() {
            format_ident!("__cycle_{}", nt)
        } else {
            format_ident!("__mixed_cycle_{}", nt)
        };

        let classes = operators.keys();
        let keys_op = operators.keys();
        let tier = if high.is_empty() {
            quote!(false)
        } else {
            let tight = high.iter();
            quote!(matches!(c,#(#tight)|*))
        };
        let all_classes = operators.keys();
        // On a delimiter both the final leaf and its enclosing binary
        // production can reduce on the same lookahead. Intersect the exact
        // LR cells so no branch guesses the precedence or action order.
        let ends = operands
            .values()
            .copied()
            .chain(operators.values().map(|&(_, mid, rule, _)| (mid, rule)))
            .map(|(id, rule)| {
                let state = &self.states[id];
                if state.chain.is_some() {
                    return BTreeSet::new();
                }
                state
                    .reduce_map
                    .iter()
                    .filter_map(|(t, rr)| {
                        if !matches!(t, Terminal(_)) || rr.as_slice() != [rule] {
                            return None;
                        }
                        let class = self.terminal_index(*t);
                        (!operators.contains_key(&class)).then_some(class)
                    })
                    .collect::<BTreeSet<_>>()
            })
            .reduce(|mut a, b| {
                a.retain(|c| b.contains(c));
                a
            })
            .unwrap_or_default();

        let group = if shared.is_some() && !high.is_empty() && !ends.is_empty() {
            self.run_group(nt, &operators, &lefts, &ends)
        } else {
            None
        };
        let op_keys: Vec<_> = operators.keys().copied().collect();
        let note_group = group.as_ref().map(|g| {
            let open = g.open;
            quote! {*grouped=matches!(look,Some((_,_,#open)));}
        });
        // A repeated low/high pair has a fixed reduction order. Avoid
        // tier dispatch inside that loop, but cap expansion for large
        // operator families and stop speculating after a short run.
        let mut alternating = TokenStream::new();
        let mut mixed_budget = 16usize;
        if low.len() * high.len() * operands.len() <= mixed_budget {
            for &class in &low {
                let (op_state, middle, second, _) = operators[&class];
                let two = format_ident!("__combine_{}", second);
                let bases = &lefts;
                for &tight_class in &high {
                    let (high_state, _, upper, _) = operators[&tight_class];
                    let hi_fn = format_ident!("__combine_{}", upper);
                    for (&atom_class, &(last, first)) in &operands {
                        let one = format_ident!("__atom_{}", first);
                        mixed_budget -= 1;
                        let routine = format_ident!("__alternate_{}", mixed_budget);
                        routines.extend(quote!{
                            #[inline(never)]
                            fn #routine<I:#module::parser::table::Index,T:Iterator<Item=(#token,#location,usize)>>(
                                stack:&mut __Payloads,cursor:#module::parser::semantic_value::BinaryRun<'_,Data,I,T>,base:usize
                            )->Result<(),(usize,#error)>{
                                let #module::parser::semantic_value::BinaryRun{states,tables:_,user,input,consumed,look}=cursor;

                                let mut acc=stack.#variant.pop().unwrap();
                                let mut current=stack.__terminals.pop().unwrap();
                                loop{
                                    let lhs=Data::#one(current,&look.as_ref().unwrap().0,user,&mut Default::default()).map_err(|e|(#op_state,e))?;
                                    *consumed+=1;
                                    *look=None;
                                    // If the next pair does not match, materialize
                                    // the exact prefix already consumed.
                                    let rhs=match input.next(){
                                        Some((t,_,#atom_class))=>t,
                                        other=>{
                                            *states.last_mut().unwrap()=I::from_usize_unchecked(#middle);
                                            states.push(I::from_usize_unchecked(#high_state));
                                            stack.#variant.push(acc); stack.#variant.push(lhs);
                                            *look=other.map(|(t,l,c)|(#module::TerminalSymbol::Terminal(t),l,c));
                                            break;
                                        }
                                    };
                                    *consumed+=1;
                                    *look=input.next().map(|(t,l,c)|(#module::TerminalSymbol::Terminal(t),l,c));
                                    if !matches!(look,Some((_,_,#class))){
                                        *states.last_mut().unwrap()=I::from_usize_unchecked(#middle);
                                        states.push(I::from_usize_unchecked(#high_state));
                                        states.push(I::from_usize_unchecked(#last));
                                        stack.#variant.push(acc);stack.#variant.push(lhs);stack.__terminals.push(rhs);
                                        break;
                                    }
                                    let term=&look.as_ref().unwrap().0;
                                    let value=Data::#one(rhs,term,user,&mut Default::default()).map_err(|e|(#high_state,e))?;
                                    let value=Data::#hi_fn(lhs,value,term,user,&mut Default::default()).map_err(|e|(#op_state,e))?;
                                    acc=Data::#two(acc,value,term,user,&mut Default::default()).map_err(|e|(base,e))?;
                                    *consumed+=1;
                                    *look=None;
                                    current=match input.next(){
                                        Some((t,_,#atom_class))=>t,
                                        other=>{
                                            states.pop();
                                            stack.#variant.push(acc);
                                            *look=other.map(|(t,l,c)|(#module::TerminalSymbol::Terminal(t),l,c));
                                            break;
                                        }
                                    };
                                    *consumed+=1;
                                    *look=input.next().map(|(t,l,c)|(#module::TerminalSymbol::Terminal(t),l,c));
                                    if !matches!(look,Some((_,_,#tight_class))){
                                        stack.#variant.push(acc);stack.__terminals.push(current);break;
                                    }
                                }
                                Ok(())
                            }
                        });
                        alternating.extend(quote!{
                            (#last,#tight_class,#op_state) if matches!(left,#(#bases)|*) && tables.gotos[base*tables.goto_width+#nt] as usize==(left | 0x8000)=>{
                                let start=*consumed;
                                let result=Data::#routine(stack,#module::parser::semantic_value::BinaryRun{states,tables,user,input,consumed,look},base);
                                #note_group *alternate=!*grouped && *consumed-start>=8;
                                return result;
                            }
                        });
                    }
                }
            }
        }

        let can_alternate = !alternating.is_empty();
        // Only switch after a real disagreement with the alternating run.
        // The grouped loop is a separate instantiation so flat expressions
        // pay no per-operand test for delimiters.
        let mut grouped_methods = TokenStream::new();
        let mut grouped_cases = TokenStream::new();
        if let Some(Group {
            open,
            close,
            inside,
            expr,
            done,
        }) = group
        {
            let keys: Vec<_> = ends.iter().chain(operators.keys()).copied().collect();
            let ty = self.nonterminals[nt].ruletype.as_ref()?;
            // Each eligible leaf adds two loop bodies. Bound the
            // generated code independently of the operator budget.
            let mut remaining = 2;
            for (&class, &(atom, first)) in &operands {
                // A leaf that can also shift (for example, a callee before
                // an argument list) needs the original dispatch.
                if remaining == 0
                    || !self.states[atom].shift_goto_map_term.is_empty()
                    || !self.states[inside]
                        .shift_goto_map_term
                        .iter()
                        .any(|(t, m)| {
                            matches!(t, Terminal(_))
                                && self.terminal_index(*t) == class
                                && m.state == atom
                                && m.push
                                && m.fold.rule().is_none()
                        })
                {
                    continue;
                }
                remaining -= 1;
                let func = format_ident!("__operand_run_{}", first);
                let leaf = format_ident!("__atom_{}", first);
                grouped_cases.extend(quote!{
                    #atom=>{
                        let op=match op.into_usize(){#enter _=>return Ok(())};
                        states.truncate(states.len()-2);
                        let a=stack.#variant.pop().unwrap();
                        let args=#module::parser::semantic_value::BinaryRun{states,tables,user,input,consumed,look};
                        if *grouped{return Data::#func::<true,_,_>(stack,args,a,op);}
                        return Data::#func::<false,_,_>(stack,args,a,op);
                    }
                });
                let fetch =
                    quote!(input.next().map(|(t,l,c)|(#module::TerminalSymbol::Terminal(t),l,c)));
                // Restore the suspended outer operators before publishing a
                // partial group. Never repeat an action or reread a token.
                let operand = |op: TokenStream, restore: TokenStream| {
                    let save =
                        |state: TokenStream| quote!(states.push(I::from_usize_unchecked(#state)););
                    let open_stack = save(quote!(#inside));
                    let atom_stack = save(quote!(#atom));
                    let left_stack = save(quote!(#expr));
                    let op_stack = save(quote!(shift(inner).0));
                    let close_stack = save(quote!(#done));
                    quote! {
                        match input.next(){
                            Some((t,_,#class))=>{
                                *consumed+=1;
                                *look=#fetch;
                                let Some((term,_,after @ (#(#keys)|*)))=look.as_ref()else{
                                    #restore #atom_stack
                                    Data::__resume_terminal(stack,t);return Ok(());
                                };
                                let value=Data::#leaf(t,term,user,&mut Default::default()).map_err(|e|(shift(#op).0,e))?;
                                (value,*after)
                            }
                            Some((delimiter,_,#open)) if GROUP=>{
                                ::std::mem::drop(delimiter);*consumed+=1;
                                let pair=input.next();
                                let Some((t,_,#class))=pair else{
                                    #restore #open_stack
                                    *look=pair.map(|(t,l,c)|(#module::TerminalSymbol::Terminal(t),l,c));return Ok(());
                                };
                                *consumed+=1;*look=#fetch;
                                let Some((term,_,inner))=look.as_ref().filter(|(_,_,c)|matches!(*c,#(#op_keys)|*)) else{
                                    #restore #open_stack #atom_stack
                                    Data::__resume_terminal(stack,t);return Ok(());
                                };
                                let inner=*inner;
                                let lhs=Data::#leaf(t,term,user,&mut Default::default()).map_err(|e|(#inside,e))?;
                                ::std::mem::drop(look.take());*consumed+=1;
                                let pair=input.next();
                                let Some((t,_,#class))=pair else{
                                    #restore #open_stack #left_stack #op_stack
                                    Data::__resume_value(stack,lhs);
                                    *look=pair.map(|(t,l,c)|(#module::TerminalSymbol::Terminal(t),l,c));return Ok(());
                                };
                                *consumed+=1;*look=#fetch;
                                let Some((term,_,#close))=look.as_ref()else{
                                    #restore #open_stack #left_stack #op_stack #atom_stack
                                    Data::__resume_value(stack,lhs);Data::__resume_terminal(stack,t);return Ok(());
                                };
                                let rhs=Data::#leaf(t,term,user,&mut Default::default()).map_err(|e|(shift(inner).0,e))?;
                                let child=Data::__binary_dispatch(inner,lhs,rhs);
                                ::std::mem::drop(look.take());*consumed+=1;*look=#fetch;
                                let Some((_,_,after @ (#(#keys)|*)))=look.as_ref()else{
                                    #restore #open_stack #left_stack #close_stack
                                    Data::__resume_value(stack,child);return Ok(());
                                };
                                (child,*after)
                            }
                            other=>{
                                #restore
                                *look=other.map(|(t,l,c)|(#module::TerminalSymbol::Terminal(t),l,c));return Ok(());
                            }
                        }
                    }
                };
                let left = operand(
                    quote!(op),
                    quote! {Data::__resume_operand(stack,states,a,shift(op),None);},
                );
                let right = operand(
                    quote!(next),
                    quote! {Data::__resume_operand(stack,states,a,shift(op),Some((b,shift(next).0)));},
                );
                grouped_methods.extend(quote!{
                    #[inline(never)]
                    #[allow(dropping_copy_types)]
                    fn #func<const GROUP:bool,I:#module::parser::table::Index,T:Iterator<Item=(#token,#location,usize)>>(
                        stack:&mut __Payloads,cursor:#module::parser::semantic_value::BinaryRun<'_,Data,I,T>,a:#ty,op:usize
                    )->Result<(),(usize,#error)>{
                        let #module::parser::semantic_value::BinaryRun{states,tables:_,user,input,consumed,look}=cursor;
                        let shift=|c:usize|match c{#on_op _=>unreachable!()};
                        let tight=|c:usize|#tier;
                        let output=look;
                        let mut tmp=output.take();
                        let look=&mut tmp;
                        let result=(||{
                            let mut a=a;
                            let mut op=op;
                            // The entry state proves the first leaf and
                            // its operator lookahead. Only later operands
                            // can require a group or a partial restore.
                            let (term,_,class)=look.as_ref().unwrap();
                            let mut next=*class;
                            let mut b=Data::#leaf(stack.__terminals.pop().unwrap(),term,user,&mut Default::default()).map_err(|e|(shift(op).0,e))?;
                            loop{
                                if !tight(op){
                                    while tight(next){
                                        ::std::mem::drop(look.take());*consumed+=1;
                                        let (x,after)=#right;
                                        b=Data::__binary_dispatch(next,b,x);
                                        next=after;
                                    }
                                }
                                a=Data::__binary_dispatch(op,a,b);
                                if !matches!(next,#(#op_keys)|*){stack.#variant.push(a);return Ok(())}
                                op=next;*consumed+=1;::std::mem::drop(look.take());
                                (b,next)=#left;
                            }
                        })();
                        *output=tmp;
                        result
                    }
                });
            }
            if !grouped_cases.is_empty() {
                // An interrupted operand has one or two pending operators.
                // Share these stack writes across both precedence levels
                // and all leaf kinds, outside the normal expression loop.
                grouped_methods.extend(quote! {
                    // Keep the payload capacity checks for partially
                    // recognized groups out of the two operand loops.
                    #[cold]
                    #[inline(never)]
                    fn __resume_terminal(stack:&mut __Payloads,t:#token){
                        stack.__terminals.push(t);
                    }
                    #[cold]
                    #[inline(never)]
                    fn __resume_value(stack:&mut __Payloads,value:#ty){
                        stack.#variant.push(value);
                    }
                    #[cold]
                    #[inline(never)]
                    fn __resume_operand<I:#module::parser::table::Index>(
                        stack:&mut __Payloads,states:&mut Vec<I>,a:#ty,
                        op:(usize,usize),upper:Option<(#ty,usize)>
                    ){
                        stack.#variant.push(a);
                        states.push(I::from_usize_unchecked(op.0));
                        if let Some((b,next))=upper {
                            stack.#variant.push(b);
                            states.push(I::from_usize_unchecked(op.1));
                            states.push(I::from_usize_unchecked(next));
                        }
                    }
                });
            }
        }
        let grouped_dispatch=(!grouped_cases.is_empty()).then(||quote!{
            if !*alternate && matches!(left,#(#lefts)|*) && tables.gotos[base*tables.goto_width+#nt]as usize==(left|0x8000){
                match atom.into_usize(){#grouped_cases _=>{}}
            }
        });
        let mut pair_method = TokenStream::new();
        let mut open_pair = TokenStream::new();
        if !ends.is_empty() {
            let keys = ends.iter();
            let open_classes = operators.keys();
            open_pair = quote! {
                if matches!(state,#(#atom_states)|*) && matches!(class,#(#open_classes)|*){
                    *look=Some((sym,loc0,class));
                    Data::__open_pair(self,#module::parser::semantic_value::BinaryRun{states,tables,user,input,consumed,look})?;
                    state=states.last().unwrap().into_usize();
                    let Some(current)=look.take()else{break};
                    (sym,loc0,class)=current;
                }
            };
            pair_method = quote! {
                #[inline(never)]
                fn __open_pair<I:#module::parser::table::Index,T:Iterator<Item=(#token,#location,usize)>>(
                    stack:&mut __Payloads,cursor:#module::parser::semantic_value::BinaryRun<'_,Data,I,T>
                )->Result<(),(usize,#error)>{
                    let #module::parser::semantic_value::BinaryRun{states,tables,user,input,consumed,look}=cursor;
                    let [..,base,atom]=states.as_slice()else{return Ok(())};
                    let (base,atom)=(base.into_usize(),atom.into_usize());
                    // The atom state proves its reduction on this operator.
                    // Verify the live goto and the ignored shift from the
                    // actual predecessor before running either user action.
                    let dest=tables.gotos[base*tables.goto_width+#nt] as usize;
                    let left=dest&0x7fff;
                    if dest&0x8000==0 || !matches!(left,#(#lefts)|*){return Ok(())}
                    let (term,_,op)=look.as_ref().unwrap();
                    let op=*op;
                    let prior=match op{#on_op _=>unreachable!()}.0;
                    let t=stack.__terminals.pop().unwrap();
                    let a=match atom{#atom_actions _=>unreachable!()}.map_err(|e|(base,e))?;
                    *states.last_mut().unwrap()=I::from_usize_unchecked(left);
                    *look=None;
                    *consumed+=1;
                    // Stop at the first unsupported token. Restore exactly
                    // the shifted prefix, including a pending operator or RHS.
                    let pair=input.next();
                    if let Some((_,_,c))=pair.as_ref(){
                        let state=match *c{#on_atom _=>usize::MAX};
                        if state!=usize::MAX{
                            let t=pair.unwrap().0;
                            *consumed+=1;
                            *look=input.next().map(|(t,l,c)|(#module::TerminalSymbol::Terminal(t),l,c));
                            // Both reductions see this same real lookahead.
                            if let Some((term,_,#(#keys)|*))=look.as_ref(){
                                let b=match state{#atom_actions _=>unreachable!()}.map_err(|e|(prior,e))?;
                                let value=#lower_combine.map_err(|e|(base,e))?;
                                stack.#variant.push(value);
                            }else{
                                stack.#variant.push(a);
                                stack.__terminals.push(t);
                                states.push(I::from_usize_unchecked(prior));
                                states.push(I::from_usize_unchecked(state));
                            }
                            return Ok(());
                        }
                    }
                    stack.#variant.push(a);
                    states.push(I::from_usize_unchecked(prior));
                    *look=pair.map(|(t,l,c)|(#module::TerminalSymbol::Terminal(t),l,c));
                    Ok(())
                }
            };
        }
        let code = self.emit_batch_states(direct_terms, appended, terminal_lists)?;
        let endings = self.typed_endings();
        let methods = helpers.into_values();
        Some((
            quote! {
                #(#methods)* #shared #routines #pair_method #grouped_methods
                #[inline(never)]
                fn #routine<I:#module::parser::table::Index,T:Iterator<Item=(#token,#location,usize)>>(
                    stack:&mut __Payloads,cursor:#module::parser::semantic_value::BinaryRun<'_,Data,I,T>,alternate:&mut bool,grouped:&mut bool
                )->Result<(),(usize,#error)>{
                    let #module::parser::semantic_value::BinaryRun{states,tables,user,input,consumed,look}=cursor;
                    let [..,base,left,op,atom]=states.as_slice()else{return Ok(())};
                    let (base,left)=(base.into_usize(),left.into_usize());
                    let class=look.as_ref().unwrap().2;
                    match (atom.into_usize(),class,op.into_usize()){#arms _=>{}}
                    if *alternate {match (atom.into_usize(),class,op.into_usize()){#alternating _=>{}}}
                    #grouped_dispatch
                    // Keep dispatch for fixed patterns out of the mixed
                    // loop so its accumulators have shorter live ranges.
                    Data::__vary(stack,#module::parser::semantic_value::BinaryRun{states,tables,user,input,consumed,look},*alternate)
                }
                #[inline(never)]
                fn __vary<I:#module::parser::table::Index,T:Iterator<Item=(#token,#location,usize)>>(
                    stack:&mut __Payloads,cursor:#module::parser::semantic_value::BinaryRun<'_,Data,I,T>,alternate:bool
                )->Result<(),(usize,#error)>{
                    let #module::parser::semantic_value::BinaryRun{states,tables,user,input,consumed,look}=cursor;
                    let [..,base,left,op,atom]=states.as_slice()else{return Ok(())};
                    let (base,left)=(base.into_usize(),left.into_usize());
                    let class=look.as_ref().unwrap().2;
                    let is_high=|c:usize|#tier;
                    let restore=|c:usize|match c{#on_op _=>unreachable!()};
                    let mut op=match op.into_usize(){#enter _=>return Ok(())};
                    // A leading tight operator must reduce before a pair
                    // can start. Let the normal state loop consume it.
                    if alternate && is_high(op) && !is_high(class) {return Ok(())}
                    if !matches!(left,#(#lefts)|*) || tables.gotos[base*tables.goto_width+#nt] as usize!=(left|0x8000){return Ok(());}
                    // Keep the lookahead local across both precedence loops.
                    // All exits, including a rejected action, publish it once.
                    let atom=atom.into_usize();
                    let output=look;
                    let mut temporary=output.take();
                    let look=&mut temporary;
                    let result=(||{
                        let mut state=atom;
                        let mut t=stack.__terminals.pop().unwrap();
                        let mut acc=stack.#variant.pop().unwrap();
                        let depth=states.len()-2;
                        states.truncate(depth);
                        loop{
                            let Some((term,_,class))=look.as_ref()else{unreachable!()};
                            let mut next=*class;
                            // Only a low operator followed by a tight one
                            // needs a second accumulator. On every other edge
                            // reduce the pair directly on the current lookahead.
                            if is_high(op) || !is_high(next) {
                                let a=acc;
                                let leaf_state=state;
                                acc=#lower_leaf;
                            }else{
                                let mut rhs=match state{#atom_actions _=>unreachable!()}.map_err(|e|(restore(op).0,e))?;
                                while is_high(next) {
                                    let upper=next;
                                    *consumed+=1;
                                    *look=None;
                                    // The lower operator remains pending while its RHS
                                    // grows. At a batch boundary or an unsupported token
                                    // reconstruct exactly the prefix already shifted.
                                    let pair=input.next();
                                    let Some((_,_,c))=pair.as_ref() else{
                                        states.push(I::from_usize_unchecked(restore(op).0));
                                        states.push(I::from_usize_unchecked(restore(op).1));
                                        states.push(I::from_usize_unchecked(restore(upper).0));
                                        stack.#variant.push(acc);stack.#variant.push(rhs);return Ok(());
                                    };
                                    let high_state=match *c{#on_atom _=>{
                                        states.push(I::from_usize_unchecked(restore(op).0));
                                        states.push(I::from_usize_unchecked(restore(op).1));
                                        states.push(I::from_usize_unchecked(restore(upper).0));
                                        stack.#variant.push(acc);stack.#variant.push(rhs);
                                        *look=pair.map(|(t,l,c)|(#module::TerminalSymbol::Terminal(t),l,c));return Ok(());
                                    }};
                                    let t=pair.unwrap().0;
                                    *consumed+=1;
                                    *look=input.next().map(|(t,l,c)|(#module::TerminalSymbol::Terminal(t),l,c));
                                    let mut resume=||{
                                        states.push(I::from_usize_unchecked(restore(op).0));
                                        states.push(I::from_usize_unchecked(restore(op).1));
                                        states.push(I::from_usize_unchecked(restore(upper).0));
                                        states.push(I::from_usize_unchecked(high_state));
                                    };
                                    let Some((term,_,class))=look.as_ref()else{
                                        resume();stack.#variant.push(acc);stack.#variant.push(rhs);stack.__terminals.push(t);return Ok(());
                                    };
                                    next=match *class{#(#keys_op)|* =>*class,_=>{
                                        resume();stack.#variant.push(acc);stack.#variant.push(rhs);stack.__terminals.push(t);return Ok(());
                                    }};
                                    let a=rhs;
                                    let leaf_state=high_state;
                                    rhs=#upper_leaf;
                                }
                                let term=&look.as_ref().unwrap().0;
                                let (a,b)=(acc,rhs);
                                acc=#lower_combine.map_err(|e|(base,e))?;
                            }
                            op=next;
                            *consumed+=1;
                            *look=None;
                            let Some((token,l,c))=input.next()else{break};
                            state=match c{#on_atom _=>{*look=Some((#module::TerminalSymbol::Terminal(token),l,c));break;}};
                            t=token;
                            *consumed+=1;
                            *look=input.next().map(|(t,l,c)|(#module::TerminalSymbol::Terminal(t),l,c));
                            if !matches!(look,Some((_,_,#(#all_classes)|*))){
                                states.push(I::from_usize_unchecked(restore(op).0));
                                states.push(I::from_usize_unchecked(state));
                                stack.#variant.push(acc);stack.__terminals.push(t);return Ok(());
                            }
                        }
                        states.push(I::from_usize_unchecked(restore(op).0));
                        stack.#variant.push(acc);
                        Ok(())
                    })();
                    *output=temporary;
                    result
                }
            },
            quote! {
                #[inline(always)]
                fn has_runs(&self)->bool {true}
                fn complete_runs(&self)->bool{true}
                #endings
                #[inline(always)]
                fn run<I:#module::parser::table::Index,T:Iterator<Item=(#token,#location,usize)>>(
                    &mut self,cursor:#module::parser::semantic_value::BinaryRun<'_,Data,I,T>
                )->Result<(),(usize,#error)>{
                    let #module::parser::semantic_value::BinaryRun{states,tables,user,input,consumed,look}=cursor;
                    let mut state=states.last().unwrap().into_usize();
                    let mut loc=Vec::new();
                    let mut first=look.take();
                    let mut alternate=#can_alternate;let mut grouped=false;
                    'shift:loop {
                        let Some((mut sym,mut loc0,mut class))=first.take().or_else(||input.next().map(|(t,l,c)|(#module::TerminalSymbol::Terminal(t),l,c)))else{break};
                        #open_pair
                        if matches!(state,#(#atom_states)|*) && matches!(class,#(#classes)|*) && states.len()>=4 && matches!(states[states.len()-2].into_usize(),#(#op_states)|*){

                            *look=Some((sym,loc0,class));
                            Data::#routine(self,#module::parser::semantic_value::BinaryRun{states,tables,user,input,consumed,look},&mut alternate,&mut grouped)?;
                            state=states.last().unwrap().into_usize();
                            let Some(current)=look.take()else{break};
                            (sym,loc0,class)=current;
                        }
                        let dest=loop{
                            state=match state{#code _=>{*look=Some((sym,loc0,class));return Ok(())}};
                        };
                        let #module::TerminalSymbol::Terminal(t)=sym else{unreachable!()};
                        *consumed+=1;
                        self.shift(t,false);
                        state=dest;
                        states.push(I::from_usize_unchecked(dest));
                    }

                    Ok(())
                }
            },
        ))
    }

    // Specialize short, non-nullable EOF paths. Replacing a nonempty RHS
    // exposes either the same predecessor or a deeper one in the original
    // stack. No state needs to be written back on a complete owned input.
    fn typed_endings(&self) -> TokenStream {
        use rusty_lr_core::TerminalSymbol::Eof;
        let module = &self.module_prefix;
        let user = &self.userdata_typename;
        let mut paths = TokenStream::new();
        let mut budget = 96usize;
        // Each candidate records the predecessor indices needed to prove
        // every goto before running any action, including a rejecting one.
        for top in 0..self.states.len() {
            let mut pending = vec![(
                top,
                0usize,
                Vec::<(usize, usize)>::new(),
                Vec::<(usize, bool)>::new(),
            )];
            let mut visits = 64usize;
            while let Some((id, depth, tests, steps)) = pending.pop() {
                if visits == 0 || budget == 0 {
                    break;
                }
                visits -= 1;
                let state = &self.states[id];
                if state.chain.is_some() {
                    continue;
                }
                if state.shift_goto_map_term.iter().any(|(t, _)| *t == Eof) {
                    if steps.is_empty() || steps.len() > budget {
                        continue;
                    }
                    budget -= steps.len();
                    // Only specialize stacks ending with the virtual
                    // start and one result. Other shapes use the planner.
                    let last = depth + 1;
                    let size = last + 1;
                    let checks = tests.iter().map(|&(offset, origin)| {
                        let idx = last - offset;
                        quote!( && states[#idx].into_usize()==#origin)
                    });
                    let actions=steps.iter().map(|&(rule,push)|quote! {
                        if Data::__dispatch(self,&mut loc,#push,#rule,&#module::TerminalSymbol::Eof,user,&mut Default::default()).is_err(){
                            return Some(None);
                        }
                    });
                    paths.extend(quote! {
                        if states.len()==#size && states[#last].into_usize()==#top #(#checks)* {
                            let mut loc=Vec::new();
                            #(#actions)*
                            return Some(self.finish(#id));
                        }
                    });
                    continue;
                }
                if steps.len() >= 8 {
                    continue;
                }
                let Some((_, rules)) = state.reduce_map.iter().find(|(t, _)| *t == Eof) else {
                    continue;
                };
                let [rule] = rules.as_slice() else { continue };
                let (lhs, r) = self.rule_id_to_indices(*rule).unwrap();
                let len = self.nonterminals[lhs].rules[r].tokens.len();
                if len == 0 || depth + len > 32 {
                    continue;
                }
                // All but the first reduction consume the preceding
                // result. A reduction of length n therefore decreases
                // the simulated stack height by n - 1. Each predecessor
                // still refers to the original stack, counting from its top.
                let offset = depth + len;
                for (origin, source) in self.states.iter().enumerate() {
                    if pending.len() >= 64 {
                        break;
                    }
                    let Some((_, goto)) = source
                        .shift_goto_map_nonterm
                        .iter()
                        .find(|(n, _)| *n == lhs)
                    else {
                        continue;
                    };
                    // A unary reduction exposes the previous origin again.
                    if tests
                        .last()
                        .is_some_and(|&(k, i)| k == offset && i != origin)
                    {
                        continue;
                    }
                    let mut next = tests.clone();
                    if next.last() != Some(&(offset, origin)) {
                        next.push((offset, origin));
                    }
                    let mut actions = steps.clone();
                    actions.push((*rule, goto.push));
                    pending.push((goto.state, offset - 1, next, actions));
                }
            }
        }
        if paths.is_empty() {
            return paths;
        }
        quote! {
            #[inline(never)]
            fn finish_path<I:#module::parser::table::Index>(&mut self,states:&[I],user:&mut #user)->Option<Option<Data>>{
                #paths
                None
            }
        }
    }

    // Keep the lookahead in a local across reductions. Only emit real
    // terminal actions and group identical edges. A miss (including entry
    // into a compressed chain) returns that same lookahead to the driver.
    fn emit_batch_states(
        &self,
        direct_terms: &std::collections::BTreeMap<usize, Ident>,
        appended: &std::collections::BTreeMap<(usize, usize), (usize, Ident)>,
        terminal_lists: &std::collections::BTreeMap<(usize, usize), (usize, Ident)>,
    ) -> Option<TokenStream> {
        use rusty_lr_core::TerminalSymbol::Terminal;
        let module = &self.module_prefix;
        let mut code = TokenStream::new();
        use rusty_lr_core::Symbol;
        use std::collections::BTreeSet;
        // Walk the final LR graph backwards along the exact RHS. A
        // compressed chain may synthesize intermediate states, so forget
        // the proof at its exit. An empty production stays at its origin.
        let mut incoming = vec![Vec::new(); self.states.len()];
        let mut opaque = BTreeSet::new();
        for (src, state) in self.states.iter().enumerate() {
            for &(t, m) in &state.shift_goto_map_term {
                incoming[m.state].push((Symbol::Terminal(t), src));
            }
            for &(nt, m) in &state.shift_goto_map_nonterm {
                incoming[m.state].push((Symbol::NonTerminal(nt), src));
            }
            if let Some(chain) = &state.chain {
                opaque.insert(chain.target);
            }
        }
        let resolve = |start: usize, nt: usize, r: usize, pop: usize| {
            let mut predecessors = BTreeSet::from([start]);
            for token in self.nonterminals[nt].rules[r].tokens[..pop].iter().rev() {
                if !predecessors.is_disjoint(&opaque) {
                    predecessors.clear();
                    break;
                }
                predecessors = predecessors
                    .iter()
                    .flat_map(|&d| incoming[d].iter())
                    .filter_map(|&(sym, src)| (sym == token.symbol).then_some(src))
                    .collect();
            }
            let mut gotos = BTreeSet::new();
            for (src, state) in self.states.iter().enumerate() {
                if !predecessors.is_empty() && !predecessors.contains(&src) {
                    continue;
                }
                for &(lhs, m) in &state.shift_goto_map_nonterm {
                    if lhs == nt {
                        gotos.insert((m.state, m.push));
                    }
                }
            }
            let bottom = if predecessors.len() == 1 {
                let id = predecessors.first().unwrap();
                quote!(#id)
            } else {
                quote!(states[depth - 1].into_usize())
            };
            let goto = if gotos.len() == 1 {
                let &(dst, push) = gotos.first().unwrap();
                let value = dst | if push { 0x8000 } else { 0 };
                quote!(#value)
            } else {
                quote!(tables.gotos[bottom*tables.goto_width+#nt])
            };
            (bottom, goto, predecessors)
        };
        for (id, state) in self.states.iter().enumerate() {
            if state.chain.is_some() {
                continue;
            }
            let mut cases = TokenStream::new();
            let mut edges = std::collections::BTreeMap::<(usize, bool), Vec<usize>>::new();
            for &(t, target) in &state.shift_goto_map_term {
                if matches!(t, Terminal(_)) && target.fold.rule().is_none() {
                    edges
                        .entry((target.state, target.push))
                        .or_default()
                        .push(self.terminal_index(t));
                }
            }
            for ((dest, push), classes) in edges {
                // A live suffix terminal need not travel through the stack if
                // the next real lookahead immediately reduces it. Do not take
                // this path for leaf rules, which can start an operator run.
                let mut fused = TokenStream::new();
                if push && self.states[dest].chain.is_none() {
                    let mut rules = std::collections::BTreeMap::<usize, Vec<usize>>::new();
                    for (t, rr) in &self.states[dest].reduce_map {
                        if let [rule] = rr.as_slice() {
                            if matches!(t, Terminal(_)) && direct_terms.contains_key(rule) {
                                rules
                                    .entry(*rule)
                                    .or_default()
                                    .push(self.terminal_index(*t));
                            }
                        }
                    }
                    for (rule, keys) in rules {
                        let (nt, r) = self.rule_id_to_indices(rule)?;
                        let len = self.nonterminals[nt].rules[r].tokens.len() - 1;
                        if len == 0 {
                            continue;
                        }
                        let (bottom, goto, _) = resolve(id, nt, r, len);
                        let mut commit = TokenStream::new();
                        // The terminal is still in a local. If the same real
                        // lookahead commits the result to a list, construct
                        // that element once and bypass the element stack.
                        for (&(producer, next), &(parent, ref method)) in terminal_lists {
                            if producer != rule {
                                continue;
                            }
                            let (lhs, idx) = self.rule_id_to_indices(next)?;
                            let rhs = &self.nonterminals[lhs].rules[idx].tokens;
                            for (before, origin) in self.states.iter().enumerate() {
                                let Some((_, edge)) = origin
                                    .shift_goto_map_nonterm
                                    .iter()
                                    .find(|(n, m)| *n == nt && m.push)
                                else {
                                    continue;
                                };
                                let row = &self.states[edge.state];
                                if row.chain.is_some()
                                    || !keys.iter().all(|key| {
                                        row.reduce_map.iter().any(|&(t, ref rr)| {
                                            matches!(t, Terminal(_))
                                                && self.terminal_index(t) == *key
                                                && rr.as_slice() == [next]
                                        })
                                    })
                                {
                                    continue;
                                }
                                let update = match rhs.len() {
                                    1 => {
                                        let Some((_, to)) = origin
                                            .shift_goto_map_nonterm
                                            .iter()
                                            .find(|(n, m)| *n == parent && m.push)
                                        else {
                                            continue;
                                        };
                                        let dst = to.state;
                                        quote! {states[depth]=I::from_usize_unchecked(#dst);states.truncate(depth+1);state=#dst;}
                                    }
                                    2 | 3 => {
                                        // The list below the ignored separator remains
                                        // live. Its goto has already been pushed.
                                        let n = rhs.len() - 2;
                                        quote! {states.truncate(depth-#n);state=states.last().unwrap().into_usize();}
                                    }
                                    _ => continue,
                                };
                                commit.extend(quote!{
                                    if bottom==#before{
                                        if let Err(e)=Data::#method(t,self,&mut loc,&sym,user,&mut Default::default()){
                                            *look=Some((sym,loc0,class));return Err((bottom,e));
                                        }
                                        #update
                                        continue;
                                    }
                                });
                            }
                        }
                        let method = &direct_terms[&rule];
                        fused.extend(quote!{
                            #(#keys)|* =>{
                                let depth=states.len()-#len;
                                let bottom=#bottom;
                                #commit
                                let goto=#goto;
                                let dst=(goto&0x7fff)as usize;
                                if let Err(e)=Data::#method(t,self,&mut loc,goto&0x8000!=0,&sym,user,&mut Default::default()){
                                    *look=Some((sym,loc0,class));return Err((bottom,e));
                                }
                                states.truncate(depth);
                                states.push(I::from_usize_unchecked(dst));
                                state=dst;
                                continue;
                            }
                        });
                    }
                }
                if !push {
                    cases.extend(quote!(#(#classes)|* =>break #dest,));
                    continue;
                }
                let advance = if fused.is_empty() {
                    quote! {
                        self.shift(t,#push);
                        states.push(I::from_usize_unchecked(#dest));
                        state=#dest;continue 'shift;
                    }
                } else {
                    quote! {
                        if let Some((u,l,c))=input.next(){
                            sym=#module::TerminalSymbol::Terminal(u);loc0=l;class=c;
                            match c{#fused _=>{}}
                            first=Some((sym,loc0,class));
                            self.shift(t,true);
                            states.push(I::from_usize_unchecked(#dest));
                            state=#dest;continue 'shift;
                        }else{
                            self.shift(t,true);
                            states.push(I::from_usize_unchecked(#dest));
                            break 'shift;
                        }
                    }
                };
                cases.extend(quote! {
                    #(#classes)|* =>{
                        let #module::TerminalSymbol::Terminal(t)=sym else{unreachable!()};
                        *consumed+=1;
                        #advance
                    }
                });
            }
            let mut reductions = std::collections::BTreeMap::<usize, Vec<usize>>::new();
            for &(t, ref rules) in &state.reduce_map {
                if matches!(t, Terminal(_)) && rules.len() == 1 {
                    reductions
                        .entry(rules[0])
                        .or_default()
                        .push(self.terminal_index(t));
                }
            }
            for (rule, classes) in reductions {
                let (nt, r) = self.rule_id_to_indices(rule)?;
                let len = self.nonterminals[nt].rules[r].tokens.len();
                // An empty RHS has a known base and pushes a new state.
                let depth = (len != 0).then(|| quote!(let depth=states.len()-#len;));
                let store = if len == 0 {
                    quote!(states.push(I::from_usize_unchecked(dest));)
                } else {
                    quote!(states[depth]=I::from_usize_unchecked(dest);states.truncate(depth+1);)
                };
                let (bottom, goto, mut remaining) = resolve(id, nt, r, len);
                let covered = !remaining.is_empty();
                let mut forward = TokenStream::new();
                // Require an exact LR cell, even when the preceding reduction
                // is legal on other lookaheads. Do not cross compressed chains.
                for (&(producer, next), &(parent, ref method)) in appended {
                    if rule != producer {
                        continue;
                    }
                    for (before, src) in self.states.iter().enumerate() {
                        let Some((_, m)) = src
                            .shift_goto_map_nonterm
                            .iter()
                            .find(|(lhs, m)| *lhs == nt && m.push)
                        else {
                            continue;
                        };
                        let dest = &self.states[m.state];
                        if dest.chain.is_some() {
                            continue;
                        }
                        let mut keys = Vec::new();
                        for (t, rr) in &dest.reduce_map {
                            if matches!(t, Terminal(_)) && rr.as_slice() == [next] {
                                let key = self.terminal_index(*t);
                                if classes.contains(&key) {
                                    keys.push(key);
                                }
                            }
                        }
                        if keys.is_empty() {
                            continue;
                        }
                        // When all lookaheads agree, the first reduction has
                        // already proved the lookahead test for the second.
                        let complete = keys.len() == classes.len();
                        let guard = (!complete).then(|| quote!(&&matches!(class,#(#keys)|*)));
                        let (lhs, idx) = self.rule_id_to_indices(next)?;
                        let rhs = &self.nonterminals[lhs].rules[idx].tokens;
                        if rhs.len() == 1 {
                            // L -> item replaces the whole item RHS with
                            // one state. The parent goto starts at bottom.
                            let Some((_, target)) = src
                                .shift_goto_map_nonterm
                                .iter()
                                .find(|(n, m)| *n == parent && m.push)
                            else {
                                continue;
                            };
                            let dst = target.state;
                            if complete {
                                remaining.remove(&before);
                            }
                            forward.extend(quote!{
                                if bottom==#before #guard{
                                    if let Err(e)=Data::#method(self,&mut loc,&sym,user,&mut Default::default()){
                                        *look=Some((sym,loc0,class));return Err((bottom,e));
                                    }
                                    states[depth]=I::from_usize_unchecked(#dst);
                                    states.truncate(depth+1);
                                    state=#dst;
                                    continue;
                                }
                            });
                            continue;
                        }
                        // Reducing L -> L item recreates the same L state.
                        // Verify its incoming goto, including the live bit.
                        let target = before | 0x8000;
                        // If every live goto for the list has this one target,
                        // its actual predecessor cannot affect the result.
                        let fixed = self.states.iter().all(|row| {
                            row.shift_goto_map_nonterm
                                .iter()
                                .all(|&(n, g)| n != parent || (g.state == before && g.push))
                        });
                        let check=(!fixed).then(||quote!(&& tables.gotos[states[depth-2].into_usize()*tables.goto_width+#parent] as usize==#target));
                        if fixed && complete {
                            remaining.remove(&before);
                        }
                        forward.extend(quote!{
                            if bottom==#before #guard #check{
                                if let Err(e)=Data::#method(self,&mut loc,&sym,user,&mut Default::default()){
                                    *look=Some((sym,loc0,class));return Err((bottom,e));
                                }
                                states.truncate(depth);
                                state=bottom;
                                continue;
                            }
                        });
                    }
                }
                // All viable origins use a direct continuation. Do not
                // duplicate the unfused value constructor in the state loop.
                if covered && remaining.is_empty() {
                    cases.extend(quote! {
                        #(#classes)|* => {
                            #depth
                            let bottom=#bottom;
                            #forward
                            unreachable!()
                        }
                    });
                    continue;
                }
                cases.extend(quote!{
                    #(#classes)|* =>{
                        #depth
                        let bottom=#bottom;
                        let goto=#goto;
                        let dest=(goto&0x7fff)as usize;
                        #forward
                        if let Err(e)=Data::__dispatch(self,&mut loc,goto&0x8000!=0,#rule,&sym,user,&mut Default::default()){
                            *look=Some((sym,loc0,class));return Err((bottom,e));
                        }
                        #store
                        dest
                    }
                });
            }
            if !cases.is_empty() {
                code.extend(quote!(#id=>match class{#cases _=>{*look=Some((sym,loc0,class));return Ok(())}},));
            }
        }
        Some(code)
    }
}

// The grouped path uses a single matched pair whose reduction forwards
// its middle value. The ordinary driver handles deeper nesting.
struct Group {
    open: usize,
    close: usize,
    inside: usize,
    expr: usize,
    done: usize,
}

impl Grammar {
    fn run_group(
        &self,
        nt: usize,
        operators: &std::collections::BTreeMap<usize, (usize, usize, usize, Vec<usize>)>,
        lefts: &[usize],
        ends: &std::collections::BTreeSet<usize>,
    ) -> Option<Group> {
        use crate::nonterminal_info::ReduceAction;
        use rusty_lr_core::{Symbol, TerminalSymbol::Terminal};
        let shift = |src: usize, class: usize| {
            let (_, m) = self.states[src]
                .shift_goto_map_term
                .iter()
                .find(|(t, _)| matches!(t, Terminal(_)) && self.terminal_index(*t) == class)?;
            (!m.push && m.fold.rule().is_none() && self.states[m.state].chain.is_none())
                .then_some(m.state)
        };
        // Every operator must enter the same group state. Verify the
        // identity action on the closing state for all fast lookaheads.
        let first = operators.values().next()?.0;
        for &(open_key, _) in &self.states[first].shift_goto_map_term {
            let Terminal(_) = open_key else { continue };
            let open = self.terminal_index(open_key);
            let Some(inside) = shift(first, open) else {
                continue;
            };
            if operators.values().any(|p| shift(p.0, open) != Some(inside)) {
                continue;
            }
            let Some((_, entry)) = self.states[inside]
                .shift_goto_map_nonterm
                .iter()
                .find(|(n, m)| *n == nt && m.push)
            else {
                continue;
            };
            let expr = entry.state;
            if !lefts.contains(&expr) || self.states[expr].chain.is_some() {
                continue;
            }
            'delimiter: for &close in ends {
                let Some(done) = shift(expr, close) else {
                    continue;
                };
                let row = &self.states[done];
                let mut identity = None;
                for key in ends.iter().chain(operators.keys()) {
                    let Some((_, rules)) = row
                        .reduce_map
                        .iter()
                        .find(|(t, _)| matches!(t, Terminal(_)) && self.terminal_index(*t) == *key)
                    else {
                        continue 'delimiter;
                    };
                    let [rule] = rules.as_slice() else {
                        continue 'delimiter;
                    };
                    if *identity.get_or_insert(*rule) != *rule {
                        continue 'delimiter;
                    }
                }
                let (lhs, id) = self.rule_id_to_indices(identity?)?;
                let r = &self.nonterminals[lhs].rules[id];
                let [a, b, c] = r.tokens.as_slice() else {
                    continue;
                };
                if lhs != nt
                    || !matches!(r.reduce_action, Some(ReduceAction::Identity(1)))
                    || a.symbol != Symbol::Terminal(open_key)
                    || b.symbol != Symbol::NonTerminal(nt)
                    || !matches!(c.symbol,Symbol::Terminal(t) if matches!(t,Terminal(_)) && self.terminal_index(t)==close)
                    || r.tokens.iter().any(|t| !t.reduce_action_chains.is_empty())
                {
                    continue;
                }
                return Some(Group {
                    open,
                    close,
                    inside,
                    expr,
                    done,
                });
            }
        }
        None
    }
}
