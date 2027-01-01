mod action_checks;
pub(super) use action_checks::ActionCheck;
mod batch;
mod counted;
mod docs;
mod explain;
pub(super) use docs::type_name;
mod list;
mod runs;
mod tables;
mod value_sizes;

use proc_macro2::Ident;
use proc_macro2::Span;
use proc_macro2::TokenStream;

use quote::format_ident;
use quote::quote;

use crate::grammar::Grammar;
use crate::grammar::ResolvedTableLayout;
use crate::utils;

#[cfg(feature = "certificate-data")]
impl tables::PackedTables {
    fn certificate_name(&self) -> &'static str {
        match self {
            Self::Shared => "shared",
            Self::Separate(_) => "separate",
            Self::Disabled(_) => "disabled",
        }
    }
}

#[cfg(feature = "certificate-data")]
impl Grammar {
    /// The packing strategy selected for the current table, as recorded in
    /// generator certificates. Distinct optimization levels can share a strategy.
    pub fn certificate_packing(&self) -> &'static str {
        if self.counted_plan().is_some() {
            "counted"
        } else {
            self.table_plan().packed.certificate_name()
        }
    }
}

// Give rustc the expected type inside the action. Annotating the value
// after the closure runs is too late for coercions and closure arguments.
fn action_result(
    body: &TokenStream,
    result: Option<&TokenStream>,
    error: &TokenStream,
) -> TokenStream {
    let inferred = quote!(_);
    let ty = result.unwrap_or(&inferred);
    quote!((|| -> Result<#ty, #error> { Ok(#body) })())
}

enum StackKind {
    Values,
    Columns,
}

/// emit Rust code for the parser
impl Grammar {
    /// Write type aliases for the generated contexts, rules and errors.
    fn emit_type_aliases(&self, stream: &mut TokenStream) {
        let module_prefix = &self.module_prefix;
        let global = quote!(#module_prefix::__prelude::Global);
        let rule_typename = Ident::new("Rule", Span::call_site());
        let nonterm_typename = Ident::new("NonTerminals", Span::call_site());
        let parse_error_typename = Ident::new("ParseError", Span::call_site());
        let parser_struct_name = Ident::new("Parser", Span::call_site());
        let semantic_value_typename = Ident::new("Data", Span::call_site());
        let termclass_typename = Ident::new("TerminalClasses", Span::call_site());
        let location_typename = &self.location_typename;
        let reduce_error_typename = &self.error_typename;

        let token_typename = &self.token_typename;

        let state_index_typename = if self.states.len() <= u8::MAX as usize {
            quote! { u8 }
        } else if self.states.len() <= u16::MAX as usize {
            quote! { u16 }
        } else if self.states.len() <= u32::MAX as usize {
            quote! { u32 }
        } else {
            quote! { usize }
        };
        let max_reduce_rules = self
            .states
            .iter()
            .flat_map(|s| s.reduce_map.iter().map(|(_, rules)| rules.len()))
            .max()
            .unwrap_or(1);
        let mut context_structs = TokenStream::new();
        for start_rule_name in &self.start_rule_names {
            let ctx_name = format_ident!("{}Context", start_rule_name.value());
            let stream_storage = (self.use_payload_stack()
                && !super::input::is_integer_range(&self.location_typename))
            .then(|| quote!(, ::core::option::Option<#module_prefix::__prelude::Box<__Payloads<__RustyLRAllocator>,__RustyLRAllocator>>));
            let start_extracter_typename = format_ident!("{}Extracter", start_rule_name.value());

            let dfs_ctx_name = format_ident!("{}DfsContext", start_rule_name.value());
            let ctx_doc = self.context_doc(start_rule_name.value());
            let dfs_doc = format!(
                "Depth-first context for [`{ctx_name}`]. The allocator can be a borrowed handle."
            );
            context_structs.extend(quote! {
                    #[doc = #ctx_doc]
                    #[allow(non_camel_case_types, dead_code)]
                    pub type #ctx_name<__RustyLRAllocator=#global> = #dfs_ctx_name<__RustyLRAllocator>;
                    #[allow(non_camel_case_types, dead_code)]
                    #[doc = #dfs_doc]
                    pub type #dfs_ctx_name<__RustyLRAllocator=#global> = #module_prefix::parser::nondeterministic::DfsContext<
                        #parser_struct_name, __Data<__RustyLRAllocator>, #start_extracter_typename,
                        #state_index_typename, #max_reduce_rules,
                        { <#semantic_value_typename as #module_prefix::parser::semantic_value::SemanticValue>::HAS_LIST_FOLDS as usize }
                        #stream_storage
                    >;
                });
        }
        stream.extend(context_structs);
        let syntax_error_doc = self.syntax_error_doc();

        stream.extend(quote! {
                #[allow(non_camel_case_types,dead_code)]
                pub type #rule_typename = #module_prefix::production::Production<#termclass_typename, #nonterm_typename>;
                #[allow(non_camel_case_types,dead_code)]
                /// A parsing failure, either `Failure::Syntax` with [`SyntaxError`] diagnostics or `Failure::Allocation`.
                ///
                /// Use `kind()` to classify the failure and `as_syntax()` to borrow the diagnostics.
                /// `input_index()` gives the zero-based token index. For allocation failures and
                /// invalid contexts, `input_index()`, `location()` and `term()` all return `None`.
                ///
                /// Check each `parse_all` item for a late allocation failure.
                /// Call `reset()` before reusing the context.
                pub type #parse_error_typename<__RustyLRAllocator=#global> = #module_prefix::parser::Failure<SyntaxError<__RustyLRAllocator>>;
                #[allow(unused_imports)]
                use #module_prefix::parser::allocation::PushValue as _;
                #[allow(dead_code)]
                #[doc = #syntax_error_doc]
                pub type SyntaxError<__RustyLRAllocator=#global> = #module_prefix::parser::nondeterministic::ParseError<#token_typename, #location_typename, #reduce_error_typename, #termclass_typename, __RustyLRAllocator>;
            });
    }

    // Lookup tables and fast scans must agree on overlapping ranges and
    // the implicit class for terminals left out of every explicit range.
    fn terminal_lut(&self) -> Vec<usize> {
        let limit = if self.is_char { 127 } else { 255 };
        let mut lut = vec![self.other_terminal_class_id; limit + 1];
        for (class, def) in self.terminal_classes.iter().enumerate().rev() {
            if class != self.other_terminal_class_id {
                for &(lo, hi) in &def.ranges {
                    if lo as usize <= limit {
                        lut[lo as usize..=(hi as usize).min(limit)].fill(class);
                    }
                }
            }
        }
        lut
    }

    fn emit_termclass_enum(&self, stream: &mut TokenStream) {
        let termclass_typename = Ident::new("TerminalClasses", Span::call_site());
        let module_prefix = &self.module_prefix;
        let error_name = format_ident!("{}", utils::ERROR_NAME);
        let eof_name = format_ident!("{}", utils::EOF_NAME);
        let token_typename = &self.token_typename;

        let mut class_variants = Vec::with_capacity(self.terminal_classes.len());
        let mut as_str_match_stream = TokenStream::new();
        for (class_id, class_def) in self.terminal_classes.iter().enumerate() {
            let (variant_name, pretty_name) = if self.is_u8 || self.is_char {
                let name = format_ident!("TermClass{}", class_id);
                let pretty_name = self
                    .class_pretty_name_list(rusty_lr_core::TerminalSymbol::Terminal(class_id), 4);
                (name, pretty_name)
            } else {
                if class_def.terminals.len() == 1 {
                    let term_idx = class_def.terminals[0];
                    let term = self.terminals[term_idx].name.name_ident(Span::call_site());
                    let label = if term_idx == self.other_terminal_index {
                        self.term_pretty_name(term_idx)
                    } else {
                        term.to_string()
                    };
                    (term, label)
                } else {
                    let name = format_ident!("TermClass{}", class_id);
                    let pretty_name = self.class_pretty_name_list(
                        rusty_lr_core::TerminalSymbol::Terminal(class_id),
                        4,
                    );
                    (name, pretty_name)
                }
            };
            as_str_match_stream.extend(quote! {
                #termclass_typename::#variant_name => #pretty_name,
            });
            class_variants.push(variant_name);
        }

        let other_class_id = self.other_terminal_class_id;
        let empty_fallback = (self.terminal_classes[other_class_id].terminals.len() == 1
            && self.covers_literal_domain())
        .then(|| {
            let other = &class_variants[other_class_id];
            quote! {
                const EMPTY_FALLBACK: ::core::option::Option<Self> = ::core::option::Option::Some(Self::#other);
            }
        });

        let from_term_body = if self.is_u8 {
            let byte_lut = self.terminal_lut();
            if self.terminal_classes.len() <= (u8::MAX as usize) + 1 {
                let lut_u8: Vec<u8> = byte_lut.into_iter().map(|id| id as u8).collect();
                quote! {
                    static BYTE_TO_CLASS: [u8; 256] = [#(#lut_u8),*];
                    Self::from_usize(BYTE_TO_CLASS[*terminal as usize] as usize)
                }
            } else {
                let lut_u16: Vec<u16> = byte_lut.into_iter().map(|id| id as u16).collect();
                quote! {
                    static BYTE_TO_CLASS: [u16; 256] = [#(#lut_u16),*];
                    Self::from_usize(BYTE_TO_CLASS[*terminal as usize] as usize)
                }
            }
        } else if self.is_char {
            // 128-byte ASCII fast-path LUT (= 2 cache lines on all modern CPUs) with range match
            // fallback only for non-ASCII Unicode codepoints (>= 0x80).
            let ascii_lut = self.terminal_lut();
            let lut_decl = if self.terminal_classes.len() <= (u8::MAX as usize) + 1 {
                let lut_u8: Vec<u8> = ascii_lut.into_iter().map(|id| id as u8).collect();
                quote! {
                    static ASCII_TO_CLASS: [u8; 128] = [#(#lut_u8),*];
                }
            } else if self.terminal_classes.len() <= (u16::MAX as usize) + 1 {
                let lut_u16: Vec<u16> = ascii_lut.into_iter().map(|id| id as u16).collect();
                quote! {
                    static ASCII_TO_CLASS: [u16; 128] = [#(#lut_u16),*];
                }
            } else {
                quote! {
                    static ASCII_TO_CLASS: [usize; 128] = [#(#ascii_lut),*];
                }
            };

            let mut non_ascii_arms = TokenStream::new();
            for (class_id, class_def) in self.terminal_classes.iter().enumerate() {
                if class_id == other_class_id {
                    continue;
                }
                let mut match_case_stream = TokenStream::new();
                let mut arm_count = 0usize;
                for &(s, e) in &class_def.ranges {
                    if e < 128 {
                        continue;
                    }
                    let s = unsafe { char::from_u32_unchecked(s.max(128)) };
                    let e = unsafe { char::from_u32_unchecked(e) };
                    let stream = if s == e {
                        quote! { #s }
                    } else {
                        quote! { #s..=#e }
                    };
                    if arm_count > 0 {
                        match_case_stream.extend(quote! { | });
                    }
                    match_case_stream.extend(stream);
                    arm_count += 1;
                }
                if arm_count > 0 {
                    let class_variant = &class_variants[class_id];
                    non_ascii_arms.extend(quote! {
                        #match_case_stream => #termclass_typename::#class_variant,
                    });
                }
            }
            let other_variant = &class_variants[other_class_id];
            let non_ascii_fallback = if non_ascii_arms.is_empty() {
                quote! { #termclass_typename::#other_variant }
            } else {
                quote! {
                    #[allow(unreachable_patterns)]
                    match terminal {
                        #non_ascii_arms
                        _ => #termclass_typename::#other_variant,
                    }
                }
            };
            quote! {
                #lut_decl
                let code = *terminal as u32;
                if code < 128 {
                    Self::from_usize(ASCII_TO_CLASS[code as usize] as usize)
                } else {
                    #non_ascii_fallback
                }
            }
        } else {
            // Rust patterns can overlap. Keep one arm per declaration, even
            // when its class merged with the fallback and could shadow a later arm.
            let mut arms = TokenStream::new();
            for (index, terminal) in self.terminals.iter().enumerate() {
                if index == self.other_terminal_index {
                    continue;
                }
                let pattern = &terminal.body;
                let variant = &class_variants[self.terminal_class_id[index]];
                arms.extend(quote! {
                    #pattern => #termclass_typename::#variant,
                });
            }
            let fallback = &class_variants[other_class_id];
            quote! {
                #[allow(unreachable_patterns, unused_variables)]
                match terminal {
                    #arms
                    _ => #termclass_typename::#fallback,
                }
            }
        };

        let mut virtual_start_variants = Vec::new();
        let mut branch_indices = Vec::new();
        for i in 0..self.start_rule_names.len() {
            virtual_start_variants.push(format_ident!("VirtualStart{}", i));
            branch_indices.push(i as u32);
        }

        let max_variants = self.terminal_classes.len() + 2 + virtual_start_variants.len();
        // Dense lookups index directly with usize. Keep compact enum
        // discriminants for sparse grammars and their chain metadata.
        let repr_ty = if self.resolved_layout.is_dense() {
            quote! { usize }
        } else if max_variants <= (u8::MAX as usize) + 1 {
            quote! { u8 }
        } else if max_variants <= (u16::MAX as usize) + 1 {
            quote! { u16 }
        } else if max_variants <= (u32::MAX as usize).saturating_add(1) {
            quote! { u32 }
        } else {
            quote! { usize }
        };

        stream.extend(quote! {
            /// A enum that represents terminal classes
            #[allow(non_camel_case_types, dead_code)]
            #[derive(Clone, Copy, ::core::hash::Hash, ::core::cmp::PartialEq, ::core::cmp::Eq, ::core::cmp::PartialOrd, ::core::cmp::Ord)]
            #[repr(#repr_ty)]
            pub enum #termclass_typename {
                #(#class_variants,)*
                #error_name,
                #eof_name,
                #(#virtual_start_variants,)*
            }

            impl #termclass_typename {
                // Decodes a terminal class from its integer index stored in the serialized parser tables.
                // This avoids verbose static enum instantiations and significantly reduces compiled binary size.
                #[inline]
                pub const fn from_usize(value: usize) -> Self {
                    assert!(value < #max_variants, "Terminal class index out of bounds");
                    unsafe { ::core::mem::transmute(value as #repr_ty) }
                }
            }

            impl #module_prefix::parser::terminalclass::TerminalClass for #termclass_typename {
                type Term = #token_typename;
                const ERROR:Self = Self::#error_name;
                const EOF:Self = Self::#eof_name;
                #empty_fallback

                fn as_str(&self) -> &'static str {
                    match self {
                        #as_str_match_stream
                        #termclass_typename::#error_name => "error",
                        #termclass_typename::#eof_name => "eof",
                        #( #termclass_typename::#virtual_start_variants => "virtual_start", )*
                    }
                }
                #[inline]
                fn to_usize(&self) -> usize {
                    *self as usize
                }

                #[inline]
                fn from_term(terminal: &Self::Term) -> Self {
                    #from_term_body
                }

                fn from_virtual_start(branch_idx: u32) -> Self {
                    match branch_idx {
                        #( #branch_indices => Self::#virtual_start_variants, )*
                        _ => panic!("Invalid virtual start branch index: {}", branch_idx),
                    }
                }
            }

            impl ::core::fmt::Display for #termclass_typename {
                fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
                    use #module_prefix::parser::terminalclass::TerminalClass;
                    write!(f, "{}", self.as_str())
                }
            }
            impl ::core::fmt::Debug for #termclass_typename {
                fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
                    use #module_prefix::parser::terminalclass::TerminalClass;
                    write!(f, "{}", self.as_str())
                }
            }
        });
    }

    /// write `NonTerminal` enum
    fn emit_nonterm_enum(&self, stream: &mut TokenStream) {
        // =====================================================================
        // =====================Writing NonTerminal Enum========================
        // =====================================================================

        let enum_typename = format_ident!("NonTerminals");
        let module_prefix = &self.module_prefix;

        let mut comma_separated_variants = TokenStream::new();
        let mut case_as_str = TokenStream::new();
        let mut nonterm_type_case = TokenStream::new();
        for nonterm in self.nonterminals.iter() {
            let name = utils::ident_from_located(
                nonterm.name.value().as_str(),
                &nonterm.name.location(),
                &self.span_manager,
            );
            // enum variants definition
            comma_separated_variants.extend(quote! {
                #name,
            });

            // impl `Display` and `Debug` for NonTerminal
            let display_str = nonterm.pretty_name.as_str();
            case_as_str.extend(quote! {
                #enum_typename::#name => #display_str,
            });

            if let Some(enum_name) = &nonterm.nonterm_type {
                let enum_name = format!("{:?}", enum_name);
                let enum_name = Ident::new(&enum_name, Span::call_site());
                nonterm_type_case.extend(quote! {
                    #enum_typename::#name => Some(#module_prefix::parser::nonterminal::NonTerminalType::#enum_name),
                });
            } else {
                nonterm_type_case.extend(quote! {
                    #enum_typename::#name => None,
                });
            }
        }

        let max_variants = self.nonterminals.len();
        let repr_ty = if self.resolved_layout.is_dense() {
            quote! { usize }
        } else if max_variants <= (u8::MAX as usize) + 1 {
            quote! { u8 }
        } else if max_variants <= (u16::MAX as usize) + 1 {
            quote! { u16 }
        } else if max_variants <= (u32::MAX as usize).saturating_add(1) {
            quote! { u32 }
        } else {
            quote! { usize }
        };

        stream.extend(
    quote! {
            /// An enum that represents non-terminal symbols
            #[allow(non_camel_case_types, dead_code)]
            #[derive(Clone, Copy, ::core::hash::Hash, ::core::cmp::PartialEq, ::core::cmp::Eq, ::core::cmp::PartialOrd, ::core::cmp::Ord)]
            #[repr(#repr_ty)]
            pub enum #enum_typename {
                #comma_separated_variants
            }

            impl #enum_typename {
                // Decodes a non-terminal from its integer index stored in the serialized parser tables.
                // This avoids verbose static enum instantiations and significantly reduces compiled binary size.
                #[inline]
                pub const fn from_usize(value: usize) -> Self {
                    assert!(value < #max_variants, "Non-terminal index out of bounds");
                    unsafe { ::core::mem::transmute(value as #repr_ty) }
                }
            }
            impl ::core::fmt::Display for #enum_typename {
                fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
                    use #module_prefix::parser::nonterminal::NonTerminal;
                    write!(f, "{}", self.as_str())
                }
            }
            impl ::core::fmt::Debug for #enum_typename {
                fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
                    use #module_prefix::parser::nonterminal::NonTerminal;
                    write!(f, "{}", self.as_str())
                }
            }

            impl #module_prefix::parser::nonterminal::NonTerminal for #enum_typename{
                fn as_str(&self) -> &'static str {
                    match self {
                        #case_as_str
                    }
                }
                fn nonterm_type(&self) -> Option<#module_prefix::parser::nonterminal::NonTerminalType> {
                    match self {
                        #nonterm_type_case
                    }
                }
                fn to_usize(&self) -> usize {
                    *self as usize
                }
            }
        }
        );
    }

    // Overlay sparse goto columns. A reduction looks up only a viable
    // (base, LHS) pair, so no check array is needed for empty cells.
    // Wide grammars can share cells with identical transitions.
    // Keep displacements within ten bits and cap the resulting table.
    fn emit_continuations(
        &self,
        width: usize,
        #[cfg(feature = "verification")] evidence: Option<&mut serde_json::Value>,
    ) -> TokenStream {
        let wide = (self.optimization == crate::Optimization::Speed
            || self.optimization == crate::Optimization::Balanced)
            && self.states.len() > 256
            && !self.error_used
            && !self.use_payload_stack()
            && self.merges.is_empty()
            && !self.custom_location;
        if !(self.use_payload_stack()
            || ((self.optimization == crate::Optimization::Speed) && self.error_used)
            || wide)
            || self.states.len() > if wide { 1024 } else { 256 }
            || self.nonterminals.len() > 128
            || width > 128
        {
            return TokenStream::new();
        }
        let mut columns = vec![Vec::new(); self.nonterminals.len()];
        for (base, state) in self.states.iter().enumerate() {
            for &(lhs, target) in &state.shift_goto_map_nonterm {
                columns[lhs].push((base, target));
            }
        }
        let mut order: Vec<_> = (0..columns.len()).collect();
        order.sort_by_key(|&i| std::cmp::Reverse(columns[i].len()));
        let mut offsets = vec![0u16; columns.len()];
        // Encode the displacement in the ten LHS bits of the batch
        // action. Leave the ordinary actions intact for EOF and recovery.
        let mut rows = vec![None; if wide { 1024 } else { (8192 / width).min(1024) }];
        // Different columns may share a slot only when the destination
        // and its value liveness agree. XOR keeps every wide slot below
        // 1024 even for high-numbered predecessor states.
        let mut targets = vec![None; rows.len()];
        let row = |offset: usize, base: usize| if wide { offset ^ base } else { offset + base };
        for lhs in order {
            let cells = &columns[lhs];
            if cells.is_empty() {
                continue;
            }
            let Some(offset) = (0..rows.len().min(1024)).find(|&offset| {
                cells.iter().all(|&(base, target)| {
                    matches!(rows.get(row(offset, base)), Some(None))
                        || (wide && targets[row(offset, base)] == Some(target))
                })
            }) else {
                return TokenStream::new();
            };
            offsets[lhs] = offset as u16;
            for &(base, target) in cells {
                targets[row(offset, base)] = Some(target);
                rows[row(offset, base)] = Some(base * columns.len() + lhs);
            }
        }
        let Some(last) = rows.iter().rposition(Option::is_some) else {
            return TokenStream::new();
        };
        let count = (last + 1) * width;
        if count > 131072 {
            return TokenStream::new();
        }
        let actions = self.states.len() * width;
        let sources = rows[..=last].iter().map(|x| x.unwrap_or(0));
        #[cfg(feature = "verification")]
        if let Some(evidence) = evidence {
            *evidence = serde_json::json!({
                "sources": sources.clone().collect::<Vec<_>>(),
                "offsets": offsets, "wide": wide, "count": count,
            });
        }
        let module = &self.module_prefix;
        let indexing = wide.then(|| quote! { const XOR_CONTINUATIONS:bool=true; });
        // Keep the common reduction loop free of guard checks. A zero
        // batch cell leaves the current stack materialized for the slow
        // path. DIRECT still carries every action for the check itself.
        let guarded = wide && !self.lookahead_guards.is_empty();
        let mark = guarded.then(|| {
            let indices = self
                .lookahead_guards
                .iter()
                .map(|&(row, key)| row * width + key);
            quote! {
                let guarded = [#(#indices),*];
                let mut i = 0;
                while i < guarded.len() {
                    let at = guarded[i];
                    assert!(cells[at] >> 31 == 1);
                    cells[at] = 0;
                    i+=1;
                }
            }
        });
        quote! {
            #indexing
            const BATCH_ACTIONS:&'static [u32]={
                static CELLS:[u32;#actions]={
                    let direct=<Parser as #module::parser::Parser>::DIRECT.unwrap();
                    let offsets=[#(#offsets),*];
                    let mut cells=[0;#actions];
                    let mut i=0;
                    while i<#actions {
                        let raw=direct.actions[i];
                        cells[i]=if raw>>31!=0 {
                            (raw & !(0x3ff<<12)) | (offsets[(raw>>12 & 0x3ff) as usize] as u32)<<12
                        }else{raw};
                        i+=1;
                    }
                    #mark
                    cells
                };
                &CELLS
            };
            #[allow(long_running_const_eval)]
            const CONTINUATIONS:&'static [u64]={
                // The same terminal drives every reduction up to the next
                // shift. Preserve zero cells for chain steps and errors.
                static NEXT:[u64;#count]={
                    let direct=<Parser as #module::parser::Parser>::DIRECT.unwrap();
                    let sources=[#(#sources),*];
                    let mut rows=[0;#count];
                    let mut i=0;
                    while i<#count {
                        let target=direct.gotos[sources[i/#width]];
                        let action=<Parser as #module::parser::Parser>::BATCH_ACTIONS[(target as usize&0x7fff)*#width+i%#width];
                        rows[i]=(action as u64)<<16|target as u64;
                        i+=1;
                    }
                    rows
                };
                &NEXT
            };
        }
    }

    fn emit_parser(&self, stream: &mut TokenStream, counted: Option<&counted::Plan>) {
        let module_prefix = &self.module_prefix;
        let nonterminals_enum_name = format_ident!("NonTerminals");
        let tables_typename = format_ident!("Tables");
        let parser_struct_name = format_ident!("Parser");
        let token_typename = &self.token_typename;
        let termclass_typename = format_ident!("TerminalClasses");
        let (parser_version_major, parser_version_minor, parser_version_patch) =
            crate::current_rusty_lr_parser_version();
        let parser_version_major = proc_macro2::Literal::usize_unsuffixed(parser_version_major);
        let parser_version_minor = proc_macro2::Literal::usize_unsuffixed(parser_version_minor);
        let parser_version_patch = proc_macro2::Literal::usize_unsuffixed(parser_version_patch);
        let (rustylr_version_major, rustylr_version_minor, rustylr_version_patch) =
            crate::compatible_rustylr_version();
        let rustylr_version_major = proc_macro2::Literal::usize_unsuffixed(rustylr_version_major);
        let rustylr_version_minor = proc_macro2::Literal::usize_unsuffixed(rustylr_version_minor);
        let rustylr_version_patch = proc_macro2::Literal::usize_unsuffixed(rustylr_version_patch);
        let (rusty_lr_version_major, rusty_lr_version_minor, rusty_lr_version_patch) =
            crate::target_rusty_lr_version();
        let rusty_lr_version_major = proc_macro2::Literal::usize_unsuffixed(rusty_lr_version_major);
        let rusty_lr_version_minor = proc_macro2::Literal::usize_unsuffixed(rusty_lr_version_minor);
        let rusty_lr_version_patch = proc_macro2::Literal::usize_unsuffixed(rusty_lr_version_patch);

        // ======================
        // building grammar
        // ======================

        // do not build at runtime
        // write all parser tables and production rules directly here

        let state_index_typename = if self.states.len() <= u8::MAX as usize {
            quote! { u8 }
        } else if self.states.len() <= u16::MAX as usize {
            quote! { u16 }
        } else if self.states.len() <= u32::MAX as usize {
            quote! { u32 }
        } else {
            quote! { usize }
        };

        let rule_index_typename = if self.builder.rules.len() <= u8::MAX as usize {
            quote! { u8 }
        } else if self.builder.rules.len() <= u16::MAX as usize {
            quote! { u16 }
        } else if self.builder.rules.len() <= u32::MAX as usize {
            quote! { u32 }
        } else {
            quote! { usize }
        };
        let tables::TablePlan {
            width,
            nt_width,
            term_shifts,
            nonterm_shifts,
            fold_words,
            reduction_words,
            max_reduce_rules,
            has_conflicts,
            packed,
        } = self.table_plan();
        let rule_container_type = if max_reduce_rules > 1 {
            quote! { #module_prefix::parser::table::StaticRules<#rule_index_typename, #max_reduce_rules> }
        } else {
            rule_index_typename.clone()
        };

        // ------------------
        // Rules Serialization
        // ------------------
        let mut rule_names = Vec::new();
        let mut rule_lengths = Vec::new();

        for rule in &self.builder.rules {
            assert!(
                rule.rule.lhs < 32768,
                "Non-terminal index {} exceeds 15-bit serialization limit (32768)",
                rule.rule.lhs
            );
            rule_names.push(rule.rule.lhs as u32);
            rule_lengths.push(rule.rule.rhs.len() as u32);
        }

        // ------------------
        // Table Row Serialization
        // ------------------
        let mut shift_term_data = Vec::with_capacity(term_shifts);
        let mut shift_term_offsets = Vec::new();
        let mut shift_term_folds = Vec::with_capacity(fold_words);
        let mut shift_nonterm_data = Vec::with_capacity(nonterm_shifts);
        let mut shift_nonterm_offsets = Vec::new();
        let mut reduce_data = Vec::with_capacity(reduction_words);
        let mut reduce_offsets = Vec::new();
        let mut chain_state_meta = Vec::new();
        let mut chain_steps = Vec::new();

        shift_term_offsets.push(0);
        shift_nonterm_offsets.push(0);
        reduce_offsets.push(0);

        for (state_idx, state) in self.states.iter().enumerate() {
            // 1. shift_goto_map_term
            for &(term, next_state) in &state.shift_goto_map_term {
                let term_idx = self.terminal_index(term);
                let state_idx = next_state.state;
                let push = next_state.push;
                assert!(
                    term_idx < 32768,
                    "Terminal class index {} exceeds 15-bit limit (32768)",
                    term_idx
                );
                assert!(
                    state_idx < 65536,
                    "State index {} exceeds 16-bit limit (65536)",
                    state_idx
                );
                if next_state.fold != rusty_lr_core::parser::table::FoldAction::None {
                    shift_term_folds.push(shift_term_data.len() as u32);
                    shift_term_folds.push(next_state.fold.to_packed());
                }
                let val = (term_idx as u32) | ((state_idx as u32) << 15) | ((push as u32) << 31);
                shift_term_data.push(val);
            }
            shift_term_offsets.push(shift_term_data.len() as u32);

            // 2. shift_goto_map_nonterm
            for &(nonterm, next_state) in &state.shift_goto_map_nonterm {
                let nonterm_idx = nonterm;
                let state_idx = next_state.state;
                let push = next_state.push;
                assert!(
                    nonterm_idx < 32768,
                    "Non-terminal index {} exceeds 15-bit limit (32768)",
                    nonterm_idx
                );
                assert!(
                    state_idx < 65536,
                    "State index {} exceeds 16-bit limit (65536)",
                    state_idx
                );
                debug_assert_eq!(
                    next_state.fold,
                    rusty_lr_core::parser::table::FoldAction::None
                );
                let val = (nonterm_idx as u32) | ((state_idx as u32) << 15) | ((push as u32) << 31);
                shift_nonterm_data.push(val);
            }
            shift_nonterm_offsets.push(shift_nonterm_data.len() as u32);

            // 3. reduce_map: Vec<(TermClass, Vec<usize>)>
            for (term, rules) in &state.reduce_map {
                let term_idx = self.terminal_index(*term);
                assert!(
                    term_idx < 32768,
                    "Terminal class index {} exceeds 15-bit limit (32768)",
                    term_idx
                );
                let shift_first = state.shift_first_terms.binary_search(term).is_ok();
                let term_val = (term_idx as u32) | ((shift_first as u32) << 31);
                reduce_data.push(term_val);
                reduce_data.push(rules.len() as u32);
                for &rule in rules {
                    assert!(
                        rule < 65536,
                        "Rule index {} exceeds 16-bit limit (65536)",
                        rule
                    );
                    reduce_data.push(rule as u32);
                }
            }
            reduce_offsets.push(reduce_data.len() as u32);

            // 4. compressed linear terminal-shift chain (if any)
            if let Some(chain) = &state.chain {
                assert!(
                    state_idx < 65536,
                    "Chain state index {} exceeds 16-bit limit (65536)",
                    state_idx
                );
                assert!(
                    chain.target < 65536,
                    "Chain target state index {} exceeds 16-bit limit (65536)",
                    chain.target
                );
                assert!(
                    chain.steps.len() >= 2 && chain.steps.len() <= u16::MAX as usize,
                    "Chain length {} out of valid u16 range",
                    chain.steps.len()
                );
                chain_state_meta.push(state_idx as u16);
                chain_state_meta.push(chain.target as u16);
                chain_state_meta.push(chain.steps.len() as u16);
                for &(term, push) in &chain.steps {
                    let term_idx = self.terminal_index(term);
                    assert!(
                        term_idx < 32768,
                        "Chain terminal class index {} exceeds 15-bit limit (32768)",
                        term_idx
                    );
                    let raw = (term_idx as u16) | ((push as u16) << 15);
                    chain_steps.push(raw);
                }
            }
        }

        // The packed table budgets must track the serialized representation
        // even when --analyze skips this loop.
        debug_assert_eq!(shift_term_data.len(), term_shifts);
        debug_assert_eq!(shift_nonterm_data.len(), nonterm_shifts);
        debug_assert_eq!(shift_term_folds.len(), fold_words);
        debug_assert_eq!(reduce_data.len(), reduction_words);

        let num_rules = self.builder.rules.len();
        let num_states = self.states.len();
        let error_used = self.error_used;
        let plan_reductions = (self.lookahead_savings != 0).then(|| {
            // Group rows with the same lookahead mask to keep sparse
            // automata small. The default parser has no extra dispatch.
            let mut masks = std::collections::BTreeMap::<_, Vec<_>>::new();
            for &(state, key) in &self.lookahead_guards {
                masks.entry(state).or_default().push(key);
            }
            let mut groups = std::collections::BTreeMap::<_, Vec<_>>::new();
            for (i, keys) in masks {
                groups.entry(keys).or_default().push(i);
            }
            let tests = if groups.len() > 1 && groups.len() <= 16 {
                // Two independent loads avoid a large switch on a hot
                // predecessor state. Only real classes enter this driver.
                let mut by_state = vec![0u16; num_states];
                let mut by_class = vec![0u16; width];
                for (i, (keys, states)) in groups.into_iter().enumerate() {
                    for state in states {
                        by_state[state] = 1 << i;
                    }
                    for key in keys {
                        by_class[key] |= 1 << i;
                    }
                }
                quote! {
                    const STATES: &[u16] = &[#(#by_state),*];
                    const CLASSES: &[u16] = &[#(#by_class),*];
                    STATES[state] & CLASSES[class] != 0
                }
            } else {
                let arms = groups
                    .into_iter()
                    .map(|(keys, states)| quote!(#(#states)|* => matches!(class, #(#keys)|*),));
                quote!(match state { #(#arms)* _=>false })
            };
            quote! {
                const PLAN_REDUCTIONS: bool = true;
                #[inline(always)]
                fn plan_reduction(state: usize, class: usize) -> bool {
                    #tests
                }
            }
        });

        #[cfg(feature = "verification")]
        let mut encoding = self.checker.is_some().then(|| {
            use rusty_lr_core::parser::table::BorrowedRows;
            let direct = (!matches!(packed, tables::PackedTables::Disabled(_))).then(|| {
                let rows = BorrowedRows {
                    rule_names: &rule_names,
                    rule_lengths: &rule_lengths,
                    shift_term_data: &shift_term_data,
                    shift_term_offsets: &shift_term_offsets,
                    shift_term_folds: &shift_term_folds,
                    shift_nonterm_data: &shift_nonterm_data,
                    shift_nonterm_offsets: &shift_nonterm_offsets,
                    reduce_data: &reduce_data,
                    reduce_offsets: &reduce_offsets,
                };
                tables::certificate::direct(&rows, num_states, width, nt_width)
            });
            let packing = packed.certificate_name();
            serde_json::json!({
                "source": self.certificate_table_source(), "packing": packing,
                "names": rule_names, "lengths": rule_lengths,
                "chains": chain_state_meta, "steps": chain_steps,
                "width": width, "ntWidth": nt_width,
                "direct": direct, "flat": null, "defaults": null,
                "continuation": null, "hasContinuation": false
            })
        });

        // to remove suffix from generated data
        let rule_names = rule_names
            .into_iter()
            .map(proc_macro2::Literal::u32_unsuffixed);

        let rule_lengths = rule_lengths
            .into_iter()
            .map(proc_macro2::Literal::u32_unsuffixed);

        let shift_term_data = shift_term_data
            .into_iter()
            .map(proc_macro2::Literal::u32_unsuffixed);
        let shift_term_offsets = shift_term_offsets
            .into_iter()
            .map(proc_macro2::Literal::u32_unsuffixed);
        let shift_nonterm_data = shift_nonterm_data
            .into_iter()
            .map(proc_macro2::Literal::u32_unsuffixed);
        let shift_nonterm_offsets = shift_nonterm_offsets
            .into_iter()
            .map(proc_macro2::Literal::u32_unsuffixed);
        let reduce_data = reduce_data
            .into_iter()
            .map(proc_macro2::Literal::u32_unsuffixed);
        let reduce_offsets = reduce_offsets
            .into_iter()
            .map(proc_macro2::Literal::u32_unsuffixed);
        let has_term_folds = !shift_term_folds.is_empty();
        let shift_term_folds = shift_term_folds
            .into_iter()
            .map(proc_macro2::Literal::u32_unsuffixed);
        let has_chains = self.states.iter().any(|s| s.chain.is_some());
        let has_chains = if has_chains && counted.is_some() {
            quote!(!Parser::__COUNTED)
        } else {
            quote!(#has_chains)
        };
        // A consistent state has a single default rule and no shifts.
        // Keep explicit error cells intact, including precedence exclusions.
        // Only eager feeds use this index. Bound the mask cost on wide alphabets.
        let defaults = (counted.is_none()
            && self.optimize
            && self.optimization != crate::Optimization::Size
            && !has_conflicts
            && !error_used
            && width <= 128
            && self.builder.rules.len() <= u16::MAX as usize)
            .then(|| {
                let words = width.div_ceil(64);
                let mut masks = vec![0u64; num_states * words];
                let mut defaults = vec![0u16; num_states];
                for (idx, state) in self.states.iter().enumerate() {
                    let Some((_, rules)) = state.reduce_map.first() else {
                        continue;
                    };
                    if !state.shift_goto_map_term.is_empty()
                        || state.reduce_map.iter().any(|(_, r)| r != rules)
                    {
                        continue;
                    }
                    defaults[idx] = rules[0] as u16 + 1;
                    for (term, _) in &state.reduce_map {
                        let t = self.terminal_index(*term);
                        masks[idx * words + t / 64] |= 1 << (t % 64);
                    }
                }
                #[cfg(feature = "verification")]
                if let Some(encoding) = &mut encoding {
                    encoding["defaults"] = serde_json::json!([defaults, masks]);
                }
                let size = masks.len();
                quote! {
                    #[inline(always)]
                    fn default_reduction(state: usize, class: Self::TermClass) -> Option<usize> {
                        static MASKS: [u64; #size] = [#(#masks),*];
                        static RULES: [u16; #num_states] = [#(#defaults),*];
                        let rule = RULES[state];
                        if rule == 0 {
                            return None;
                        }
                        let t = class as usize;
                        if MASKS[state * #words + t / 64] & (1 << (t % 64)) != 0 {
                            Some((rule - 1) as usize)
                        } else {
                            None
                        }
                    }
                }
            });
        let direct = (!matches!(packed, tables::PackedTables::Disabled(_))).then(|| {
            let actions = num_states * width;
            let gotos = num_states * nt_width;
            let continuation = self.emit_continuations(
                width,
                #[cfg(feature = "verification")]
                encoding.as_mut().map(|e| &mut e["continuation"]),
            );
            #[cfg(feature = "verification")]
            if let Some(encoding) = &mut encoding {
                encoding["hasContinuation"] = serde_json::json!(!continuation.is_empty());
            }
            let ordinary = quote! {
                // A named static keeps the same arrays across the batch and
                // EOF paths even when they land in separate codegen units.
                static ACTIONS: [u32; #actions] = #parser_struct_name::__ROWS.actions::<#actions>(#width);
                static GOTOS: [u16; #gotos] = #parser_struct_name::__ROWS.gotos::<#gotos>(#nt_width);
                Some(#module_prefix::parser::table::DirectTables {
                    width: #width,
                    goto_width: #nt_width,
                    actions: &ACTIONS,
                    gotos: &GOTOS,
                    folds: Self::__ROWS.shift_term_folds,
                })
            };
            let tables = if let Some(plan) = counted {
                let active = plan.direct(module_prefix, width, nt_width);
                quote! { if Parser::__COUNTED {#active} else {#ordinary} }
            } else {
                quote!({#ordinary})
            };
            quote! {
                #continuation
                const DIRECT: Option<#module_prefix::parser::table::DirectTables> = #tables;
            }
        });
        let (actions_type, actions) = if matches!(packed, tables::PackedTables::Shared) {
            let ty = quote! {
                #module_prefix::parser::table::PackedActions<#rule_index_typename, #width, #nt_width>
            };
            let actions = quote! {
                #module_prefix::parser::table::PackedActions {
                    direct: <Parser as #module_prefix::parser::Parser>::DIRECT.unwrap(),
                    rule_ids: &{
                        let mut ids = [0; #num_rules];
                        let mut i = 0;
                        while i < #num_rules {
                            ids[i] = i as #rule_index_typename;
                            i += 1;
                        }
                        ids
                    },
                }
            };
            (ty, actions)
        } else {
            let (w, n, sparse) = match self.resolved_layout {
                ResolvedTableLayout::DirectDense => (width, nt_width, false),
                ResolvedTableLayout::DenseFlat => (0, 0, false),
                ResolvedTableLayout::SparseFlat => (0, 0, true),
            };
            let ty = quote! {
                #module_prefix::parser::table::FlatActions<#rule_container_type, #state_index_typename, #w, #n, #sparse>
            };
            (
                ty,
                self.emit_flat_actions(
                    max_reduce_rules,
                    w,
                    n,
                    #[cfg(feature = "verification")]
                    encoding.as_mut().map(|e| &mut e["flat"]),
                ),
            )
        };
        #[cfg(feature = "verification")]
        if let Some(mut encoding) = encoding {
            encoding["hasDefaults"] = serde_json::json!(defaults.is_some());
            if let Some(plan) = counted {
                // Both the ordinary and the compact table are emitted.
                // A missing counter witness must fail standalone replay.
                encoding["packing"] = serde_json::json!("counted");
                self.record_certificate("counted", plan.evidence());
            }
            self.record_certificate("encoding", encoding);
        }
        let tables_type_expr = quote! {
            #module_prefix::parser::table::StaticTables<#termclass_typename, #nonterminals_enum_name, #state_index_typename, #actions_type>
        };
        // Only the deterministic interpreter needs the serialized rows.
        // Other parsers already have the full actions and only need the
        // production metadata for reductions.
        let (serialized, rule_data) = if direct.is_some() {
            let serialized = quote! {
                #[rustfmt::skip]
                impl #parser_struct_name {
                    const __ROWS: #module_prefix::parser::table::SerializedRows =
                        #module_prefix::parser::table::SerializedRows {
                            rule_names: &[#(#rule_names),*],
                            rule_lengths: &[#(#rule_lengths),*],
                            shift_term_data: &[#(#shift_term_data),*],
                            shift_term_offsets: &[#(#shift_term_offsets),*],
                            shift_term_folds: &[#(#shift_term_folds),*],
                            shift_nonterm_data: &[#(#shift_nonterm_data),*],
                            shift_nonterm_offsets: &[#(#shift_nonterm_offsets),*],
                            reduce_data: &[#(#reduce_data),*],
                            reduce_offsets: &[#(#reduce_offsets),*],
                        };
                }
            };
            (
                serialized,
                quote! {
                    let names = Parser::__ROWS.rule_names;
                    let lengths = Parser::__ROWS.rule_lengths;
                },
            )
        } else {
            (
                TokenStream::new(),
                quote! {
                    let names: &[u32] = &[#(#rule_names),*];
                    let lengths: &[u32] = &[#(#rule_lengths),*];
                },
            )
        };
        let get_tables = self.emit_static_tables(
            &rule_data,
            &actions,
            &state_index_typename,
            &chain_state_meta,
            &chain_steps,
            counted,
        );
        let choice = counted.map(|_| counted::Plan::active(module_prefix));
        stream.extend(quote! {
            #choice
            #[allow(non_camel_case_types,dead_code)]
            pub type #tables_typename = #tables_type_expr;

            /// A lightweight parser struct that references the static parser tables and production rules.
            ///
            /// Since this struct only holds `'static` references to shared, read-only static parser tables,
            /// it is extremely cheap to instantiate, copy, or clone, and takes very little space.
            #[allow(unused_braces, unused_parens, unused_variables, non_snake_case, unused_mut)]
            #[derive(Clone, Copy)]
            pub struct #parser_struct_name;

            unsafe impl ::core::marker::Send for #parser_struct_name {}
            unsafe impl ::core::marker::Sync for #parser_struct_name {}
            #serialized
            #[rustfmt::skip]
            impl #module_prefix::parser::Parser for #parser_struct_name {
                type Term = #token_typename;
                type TermClass = #termclass_typename;
                type NonTerm = #nonterminals_enum_name;
                type StateIndex = #state_index_typename;
                type ReduceRules = #rule_container_type;
                type Tables = #tables_typename;

                const ERROR_USED:bool = #error_used;
                const HAS_CONFLICTS:bool = #has_conflicts;
                const HAS_CHAINS:bool = #has_chains;
                const HAS_TERMINAL_FOLDS:bool = #has_term_folds;
                #plan_reductions


                #defaults
                #direct
                #get_tables

                #[doc(hidden)]
                fn __rusty_lr_parser_version() -> (usize, usize, usize) {
                    (#parser_version_major, #parser_version_minor, #parser_version_patch)
                }

                #[doc(hidden)]
                fn __rustylr_version() -> (usize, usize, usize) {
                    (#rustylr_version_major, #rustylr_version_minor, #rustylr_version_patch)
                }

                #[doc(hidden)]
                fn __rusty_lr_version() -> (usize, usize, usize) {
                    (#rusty_lr_version_major, #rusty_lr_version_minor, #rusty_lr_version_patch)
                }
            }
        });
    }

    fn emit_static_tables(
        &self,
        rule_data: &TokenStream,
        actions: &TokenStream,
        state_index_typename: &TokenStream,
        chain_state_meta: &[u16],
        chain_steps: &[u16],
        counted: Option<&counted::Plan>,
    ) -> TokenStream {
        let module_prefix = &self.module_prefix;
        let num_rules = self.builder.rules.len();
        let num_states = self.states.len();
        let num_steps = chain_steps.len();
        let accepting = self.states.iter().enumerate().filter_map(|(i, state)| {
            (state.chain.is_none()
                && state.shift_goto_map_term.is_empty()
                && state.shift_goto_map_nonterm.is_empty()
                && state.reduce_map.is_empty())
            .then_some(i)
        });
        let chain_state_meta = chain_state_meta
            .iter()
            .copied()
            .map(proc_macro2::Literal::u16_unsuffixed);
        let chain_steps = chain_steps
            .iter()
            .copied()
            .map(proc_macro2::Literal::u16_unsuffixed);
        let selected_steps = if counted.is_some() && num_steps != 0 {
            quote!(if Parser::__COUNTED { &[] } else { &{ steps } })
        } else {
            quote!(&{ steps })
        };
        let selected = if let Some(plan) = counted {
            let compact = plan.states();
            quote!(if Parser::__COUNTED {#compact} else {&{states}})
        } else {
            quote!(&{ states })
        };
        quote! {
            fn get_tables() -> &'static Tables {
                use #module_prefix::parser::table::{ChainStep, RuleInfo, ShiftTarget, StaticState};
                #[allow(long_running_const_eval)]
                static TABLES: Tables = {
                    #rule_data
                    let mut rules = [RuleInfo { lhs: NonTerminals::from_usize(0), len: 0 }; #num_rules];
                    let mut i = 0;
                    while i < #num_rules {
                        rules[i] = RuleInfo {
                            lhs: NonTerminals::from_usize(names[i] as usize),
                            len: lengths[i] as usize,
                        };
                        i += 1;
                    }
                    let mut states = [StaticState::Ordinary; #num_states];
                    #(states[#accepting] = StaticState::Accept;)*
                    const CHAINS: &[u16] = &[#(#chain_state_meta),*];
                    const STEPS: &[u16] = &[#(#chain_steps),*];
                    let mut steps = [ChainStep {
                        expected: TerminalClasses::from_usize(0),
                        target: ShiftTarget::new(0, false),
                        next_offset: 0,
                    }; #num_steps];
                    let mut cursor = 0usize;
                    i = 0;
                    while i < CHAINS.len() {
                        let state = CHAINS[i] as usize;
                        let exit = CHAINS[i + 1] as usize;
                        let len = CHAINS[i + 2] as usize;
                        states[state] = StaticState::Chain(cursor as u32);
                        let mut offset = 0;
                        while offset < len {
                            let raw = STEPS[cursor];
                            offset += 1;
                            steps[cursor] = ChainStep {
                                expected: TerminalClasses::from_usize((raw & 0x7fff) as usize),
                                target: ShiftTarget::new(
                                    (if offset == len { exit } else { state }) as #state_index_typename,
                                    raw >> 15 != 0,
                                ),
                                next_offset: if offset == len { 0 } else { offset as u16 },
                            };
                            cursor += 1;
                        }
                        i += 3;
                    }
                    Tables {
                        actions: #actions,
                        // Move each completed array into a promoted static.
                        states: #selected,
                        rules: &{rules},
                        steps: #selected_steps,
                        terminal: TerminalClasses::from_usize,
                        nonterminal: NonTerminals::from_usize,
                    }
                };
                &TABLES
            }
        }
    }

    // The cell can still include a competing shift. Only the reductions
    // need to agree on the stack transition.
    fn has_shared_reductions(&self) -> bool {
        self.states
            .iter()
            .flat_map(|state| &state.reduce_map)
            .any(|(_, rules)| {
                let shape = |id: &usize| {
                    let rule = &self.builder.rules[*id].rule;
                    (rule.lhs, rule.rhs.len())
                };
                let [first, rest @ ..] = rules.as_slice() else {
                    return false;
                };
                let first = shape(first);
                !rest.is_empty() && rest.iter().all(|id| shape(id) == first)
            })
    }

    fn emit_merges(&self, variants: &[Ident]) -> TokenStream {
        if self.merges.is_empty() {
            return TokenStream::new();
        }
        let module = &self.module_prefix;
        let mut targets = Vec::new();
        let mut local = Vec::new();
        let mut arms = TokenStream::new();
        // Iterate in grammar order for reproducible expansions.
        for (i, nt) in self.nonterminals.iter().enumerate() {
            let Some(merge) = self.merges.get(nt.name.value()) else {
                continue;
            };
            let name =
                utils::ident_from_located(nt.name.value(), &nt.name.location(), &self.span_manager);
            targets.push(name.clone());
            if merge.local_only {
                local.push(name.clone());
            }
            let action = &merge.action;
            let variant = &variants[i];
            let (values, wrap) = if nt.ruletype.is_some() {
                let unpack = nt
                    .ruletype_boxed
                    .then(|| quote! {let (lhs,rhs)=(*lhs,*rhs);});
                let value = if nt.ruletype_boxed {
                    quote! {#module::parser::allocation::try_box_in(__value,__rustylr_allocator)?}
                } else {
                    quote! {__value}
                };
                (
                    quote! {
                        let (Self::#variant(lhs),Self::#variant(rhs))=(__left,__right) else {unreachable!()};
                        #unpack
                    },
                    quote! {Self::#variant(#value)},
                )
            } else {
                (TokenStream::new(), quote! {Self::Empty})
            };
            let bind = if nt.ruletype.is_some() {
                quote!(let __value)
            } else {
                quote!(let ())
            };
            arms.extend(quote! {
                NonTerminals::#name=>{
                    #values
                    #bind = {let allocator=__rustylr_allocator; #action};
                    #wrap
                },
            });
        }
        let finish = (!local.is_empty()).then(|| {
            quote! {
                fn finish_merge(symbol:Self::NonTerm,value:&mut Self) {
                    if matches!(symbol,#(NonTerminals::#local)|*) {*value=Self::Empty;}
                }
            }
        });
        quote! {
            const HAS_MERGES:bool=true;
            fn is_merge_target(symbol:Self::NonTerm)->bool {
                matches!(symbol,#(NonTerminals::#targets)|*)
            }
            fn merge(symbol:Self::NonTerm,__left:Self,
                __right:Self,
                __rustylr_location0:&Self::Location,__rustylr_allocator:Self::Allocator
            )->#module::parser::allocation::AllocResult<Self>{
                Ok(match symbol {#arms _=>unreachable!()})
            }
            #finish
        }
    }

    // Every live LR stack is a path through the final automaton. Starting
    // after each edge that can produce this payload, search for another such
    // edge. Absence of a second occurrence proves that one slot suffices.
    // Ignore lookahead restrictions, which only shrink the set of paths.
    fn singleton_payload(&self, variant: &Ident, names: &[Ident]) -> bool {
        let mut seen = vec![false; self.states.len()];
        let mut pending = Vec::new();
        for state in &self.states {
            for &(symbol, shift) in &state.shift_goto_map_nonterm {
                if names[symbol] == *variant {
                    pending.push(shift.state);
                }
            }
            for (_, shift) in &state.shift_goto_map_term {
                if let Some(rule) = shift.fold.rule() {
                    if names[self.builder.rules[rule as usize].rule.lhs] == *variant {
                        return false;
                    }
                }
            }
        }
        while let Some(id) = pending.pop() {
            if std::mem::replace(&mut seen[id], true) {
                continue;
            }
            let state = &self.states[id];
            for &(symbol, shift) in &state.shift_goto_map_nonterm {
                if names[symbol] == *variant {
                    return false;
                }
                pending.push(shift.state);
            }
            pending.extend(
                state
                    .shift_goto_map_term
                    .iter()
                    .map(|(_, shift)| shift.state),
            );
            if let Some(chain) = &state.chain {
                pending.push(chain.target);
            }
        }
        true
    }

    // With implicit tags every incoming edge agrees on the live payload.
    // Count occurrences along viable prefixes, including nested productions
    // and different symbols sharing storage. The monotone search stops at
    // the third occurrence, so even positive cycles take at most two passes
    // over each edge after initialization. Compressed chains have hidden
    // steps which are not represented by one ordinary incoming edge.
    fn short_payload_bound(&self, tags: &[u16], tag: u16) -> Option<usize> {
        if self.states.iter().any(|s| s.chain.is_some()) {
            return None;
        }
        let mut depth = vec![0u8; tags.len()];
        let mut pending = Vec::new();
        for (id, &kind) in tags.iter().enumerate() {
            if kind == tag {
                depth[id] = 1;
                pending.push(id);
            }
        }
        let mut limit = 1;
        while let Some(id) = pending.pop() {
            let state = &self.states[id];
            for next in state
                .shift_goto_map_term
                .iter()
                .map(|(_, s)| s.state)
                .chain(state.shift_goto_map_nonterm.iter().map(|(_, s)| s.state))
            {
                let count = depth[id] + u8::from(tags[next] == tag);
                if count > 2 {
                    return None;
                }
                if count > depth[next] {
                    depth[next] = count;
                    limit = limit.max(count);
                    pending.push(next);
                }
            }
        }
        Some(limit as usize)
    }

    // A stack is a path in the final automaton. Require a unique incoming
    // payload kind and prove that every ignored RHS position is empty.
    // Overapproximate predecessor paths without assuming any lookahead.
    fn implicit_tags(&self, nonterms: &[u8], terminal: u8) -> Option<Vec<u16>> {
        use rusty_lr_core::TerminalSymbol;
        let n = self.states.len();
        if n > 512
            || self.nonterminals.len() > 512
            || self.builder.rules.len() > 4096
            || self.error_used
            || !self.merges.is_empty()
        {
            return None;
        }
        let mut edges = vec![Vec::new(); n];
        let mut ends = vec![Vec::new(); self.builder.rules.len()];
        let mut repeated = vec![None; n];
        for (i, state) in self.states.iter().enumerate() {
            for (t, shift) in &state.shift_goto_map_term {
                if shift.fold.rule().is_some() {
                    return None;
                }
                let tag = if shift.push && matches!(t, TerminalSymbol::Terminal(_)) {
                    terminal
                } else {
                    0
                };
                edges[shift.state].push((i, tag));
            }
            for &(nt, shift) in &state.shift_goto_map_nonterm {
                edges[shift.state].push((i, if shift.push { nonterms[nt] } else { 0 }));
            }
            if let Some(chain) = &state.chain {
                // Interior chain steps repeat the chain's entry state.
                // Expand one such step for analysis, then recognize it by
                // equality with the preceding state during restoration.
                let [(_, first), (_, last)] = chain.steps.as_slice() else {
                    return None;
                };
                if chain.target == i {
                    return None;
                }
                let mid = edges.len();
                let tag = if *first { terminal } else { 0 };
                repeated[i] = Some(tag);
                edges.push(vec![(i, tag)]);
                edges[chain.target].push((mid, if *last { terminal } else { 0 }));
            }
            for (_, ids) in &state.reduce_map {
                for &rule in ids {
                    ends[rule].push(i);
                }
            }
        }
        let mut tags = Vec::with_capacity(n);
        for (i, incoming) in edges[..n].iter().enumerate() {
            let tag = incoming.first().map_or(0, |e| e.1);
            if incoming
                .iter()
                .any(|&(from, t)| t != tag || (from == i && self.states[i].chain.is_some()))
            {
                return None;
            }
            // Low byte for ordinary incoming edges. A nonzero high byte
            // encodes the repeated chain step (its kind plus one).
            let repeat = repeated[i].map_or(0, |x| u16::from(x) + 1);
            tags.push(u16::from(tag) | repeat << 8);
        }
        // Bound work even for long productions with many possible bases.
        // Exceeding the budget keeps the existing explicit tag stack.
        let mut budget = 1_000_000usize;
        for (id, mut current) in ends.into_iter().enumerate() {
            if current.is_empty() {
                continue;
            }
            let (nt, local) = self.rule_id_to_indices(id)?;
            let rule = &self.nonterminals[nt].rules[local];
            for pos in (0..rule.tokens.len()).rev() {
                let observed = self.rule_token_data_observed(rule, pos);
                let mut prev = Vec::new();
                for state in current {
                    budget = budget.checked_sub(edges[state].len())?;
                    for &(base, tag) in &edges[state] {
                        if tag != 0 && !observed {
                            return None;
                        }
                        prev.push(base);
                    }
                }
                prev.sort_unstable();
                prev.dedup();
                current = prev;
            }
        }
        Some(tags)
    }

    // Recursive productions can leave many large values live. Limit the
    // extra dispatcher to small deterministic automata. The runtime also
    // checks the actual enum width and chunk length before splitting.
    fn use_payload_stack(&self) -> bool {
        (self.optimization == crate::Optimization::Speed
            || (self.optimization == crate::Optimization::Balanced && !self.is_u8 && !self.is_char))
            && self.optimize
            && !self.custom_location
            && !self.error_used
            && self.lookahead_savings == 0
            && self.merges.is_empty()
            && self.states.len() <= 256
            && self.states.iter().all(|state| {
                state.reduce_map.iter().all(|(term, rules)| {
                    rules.len() == 1 && !state.shift_goto_map_term.iter().any(|(t, _)| t == term)
                })
            })
            && self.nonterminals.iter().enumerate().any(|(id, nt)| {
                // Small arithmetic payloads benefit from dispatching the
                // enum directly. Save typed columns for potentially wide
                // recursive values. The runtime still checks their size.
                nt.ruletype.as_ref().is_some_and(|ty| {
                    super::input::is_integer_range(&self.location_typename)
                        || !list::primitive(&ty.to_string())
                }) && nt.rules.iter().any(|rule| {
                    rule.tokens
                    .iter()
                    .filter(
                        |t| matches!(t.symbol, rusty_lr_core::Symbol::NonTerminal(n) if n == id),
                    )
                    .count()
                    >= 2
                })
            })
    }

    // Compute the hint once for both stack layouts. Keep the scan out of
    // emit_compiletime, even when the generator is linked into a parser binary.
    #[inline(never)]
    fn emit_data_stack(&self, stream: &mut TokenStream, counted: Option<&counted::Plan>) {
        let has_shared_reductions = self.has_shared_reductions();
        self.emit_stack_kind(stream, StackKind::Values, has_shared_reductions, counted);
        if self.use_payload_stack() && self.optimize {
            self.emit_stack_kind(stream, StackKind::Columns, has_shared_reductions, None);
        }
    }
    fn emit_stack_kind(
        &self,
        stream: &mut TokenStream,
        kind: StackKind,
        has_shared_reductions: bool,
        counted: Option<&counted::Plan>,
    ) {
        let split = matches!(kind, StackKind::Columns);
        let module_prefix = &self.module_prefix;
        let stack = if split {
            quote!(__Payloads<__RustyLRAllocator>)
        } else {
            quote!(Vec<Self,__RustyLRAllocator>)
        };
        use rusty_lr_core::Symbol;
        use rusty_lr_core::TerminalSymbol;

        // Use Vec's amortized growth from the first item. A singleton
        // allocation otherwise has to grow immediately on the second item.
        let init_list = |first: TokenStream| {
            quote! {{
                let __first=#first;
                #module_prefix::parser::allocation::start_list(__first,__rustylr_allocator)?
            }}
        };

        let nonterminals_enum_name = format_ident!("NonTerminals");
        let reduce_error_typename = &self.error_typename;
        let data_enum_typename = quote!(__Data::<__RustyLRAllocator>);
        let generics = quote!(<__RustyLRAllocator: #module_prefix::__prelude::Allocator + Copy>);
        let token_typename = &self.token_typename;
        let location_typename = &self.location_typename;

        // empty tag name
        let empty_variant_name = format_ident!("Empty");
        // variant name for terminal symbol
        let terminal_variant_name = format_ident!("__terminals");

        // variant name for each non-terminal
        let mut variant_names_for_nonterm = Vec::with_capacity(self.nonterminals.len());

        // Sharing a stack variant and bypassing an identity reduction
        // must agree on the Rust type, including literals and boxing.
        let mut ruletype_variant_map: rusty_lr_core::hash::HashMap<(String, bool), Ident> =
            Default::default();

        // (variant_name, TokenStream for typename, is_boxed) sorted in insertion order
        // for consistent output
        let mut variant_names_in_order = Vec::new();

        let discard_one = quote! { __data_stack.truncate(__data_stack.len() - 1); };

        let mut terminal_data_used = false;

        // insert variant for terminal token type
        if self.terminal_classes.iter().any(|c| c.data_used) {
            terminal_data_used = true;
            let terminal_boxed = self.is_tokentype_boxed;
            let key = Self::ruletype_key(&self.token_typename, terminal_boxed);
            ruletype_variant_map.insert(key, terminal_variant_name.clone());
            variant_names_in_order.push((
                terminal_variant_name.clone(),
                self.token_typename.clone(),
                terminal_boxed,
            ));
        }

        let lists = list::Lists::analyze(self, |_, _| {});
        for (nt, nonterm) in self.nonterminals.iter().enumerate() {
            let storage = lists
                .storage
                .get(&nt)
                .map(|a| &a.ty)
                .or(nonterm.ruletype.as_ref());
            match storage.cloned() {
                Some(ruletype_stream) => {
                    let cur_len = ruletype_variant_map.len();
                    let key = Self::ruletype_key(&ruletype_stream, nonterm.ruletype_boxed);
                    let variant_name = ruletype_variant_map
                        .entry(key)
                        .or_insert_with(|| {
                            let new_variant_name = format_ident!("__variant{}", cur_len);
                            variant_names_in_order.push((
                                new_variant_name.clone(),
                                ruletype_stream.clone(),
                                nonterm.ruletype_boxed,
                            ));
                            new_variant_name
                        })
                        .clone();
                    variant_names_for_nonterm.push(variant_name);
                }
                _ => {
                    variant_names_for_nonterm.push(empty_variant_name.clone());
                }
            }
        }

        // Maps tokens to their corresponding variant names. If the token holds no data, it maps to `Empty`.
        let token_to_variant_name = |token: Symbol<TerminalSymbol<usize>, usize>| match token {
            Symbol::Terminal(term) => match term {
                TerminalSymbol::Terminal(term) => {
                    if self.terminal_classes[term].data_used {
                        &terminal_variant_name
                    } else {
                        &empty_variant_name
                    }
                }
                TerminalSymbol::Error | TerminalSymbol::Eof | TerminalSymbol::VirtualStart(_) => {
                    &empty_variant_name
                }
            },
            Symbol::NonTerminal(nonterm_idx) => &variant_names_for_nonterm[nonterm_idx],
        };

        let mut reduce_action_case_streams = quote! {};
        let mut empty_noop_rules_by_len: std::collections::BTreeMap<usize, Vec<usize>> =
            std::collections::BTreeMap::new();

        // TokenStream to define reduce function for each production rule
        let handle = if split {
            quote!(__data_stack.allocator)
        } else {
            quote!(*__data_stack.allocator())
        };
        let mut fn_reduce_for_each_rule_stream = if split {
            TokenStream::new()
        } else {
            self.elided_action_checks()
        };

        for (i, action) in self.custom_reduce_actions.iter().enumerate() {
            let fn_name = format_ident!("custom_reduce_action_{}", i);

            // An inlined unit action receives the symbol as a parameter. Do
            // not shadow a parameter named allocator with the context handle.
            let expose_allocator = (!action
                .input_type
                .as_ref()
                .is_some_and(|(name, _)| utils::ident_fragment(name) == "allocator")
                && action.body.contains_ident("allocator"))
            .then(|| quote!(let allocator = __rustylr_allocator;));

            let data_arg = action
                .input_type
                .as_ref()
                .map(|(name, ty)| {
                    let name_ident = format_ident!("{}", name);
                    let ty = lists.chains.get(&i).map_or(ty, |(ty, _)| ty);
                    quote! { mut #name_ident: #ty, }
                })
                .unwrap_or_default();

            let location_arg = action
                .input_location
                .as_ref()
                .map(|name| {
                    let name_ident = format_ident!("{}", name);
                    quote! { mut #name_ident: #location_typename, }
                })
                .unwrap_or_default();

            let body = lists
                .chains
                .get(&i)
                .map_or(&action.body.body, |(_, body)| body);

            let (output_type, evaluate) = if let Some(ty) = action.output_type.as_ref() {
                (ty.clone(), quote!(Ok(#body)))
            } else {
                // Match an ordinary untyped reduction: discard its expression
                // but propagate a rejection from the action.
                let result = action_result(body, None, reduce_error_typename);
                (quote!(()), quote! { #result?; Ok(()) })
            };

            fn_reduce_for_each_rule_stream.extend(quote! {
                fn #fn_name(
                    #data_arg
                    #location_arg
                    __rustylr_allocator:__RustyLRAllocator,
                ) -> Result<#output_type, #reduce_error_typename> {
                    #expose_allocator
                    #evaluate
                }
            });
        }

        // Give each variant a typed accessor. Reading the payload directly
        // avoids materializing an Option<Data> or copying an entire enum slot
        // when the value being extracted is much smaller than the largest one.
        let take_fn = |variant: &Ident| format_ident!("__take{}", variant);
        if self.optimize {
            for (variant, ty, boxed) in &variant_names_in_order {
                let take = take_fn(variant);
                let unpack = if *boxed {
                    quote!(*value)
                } else {
                    quote!(value)
                };
                // Keep the destination initialized even if unpacking or
                // the user action unwinds. Move the payload exactly once.
                fn_reduce_for_each_rule_stream.extend(quote! {
                    #[inline(always)]
                    fn #take<const KEEP: bool>(stack: &mut #module_prefix::__prelude::Vec<Self,__RustyLRAllocator>) -> #ty {
                        let slot = if KEEP {
                            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
                        } else {
                            stack.pop().unwrap()
                        };
                        let Self::#variant(value) = slot else { unreachable!() };
                        #unpack
                    }
                });
            }
        }

        // All runtime paths use the push bit of the actual goto transition.
        // If no goto discards this symbol, the action can write its result
        // without testing the bit or emitting a second copy of the action.
        let mut always_push = vec![self.optimize; self.nonterminals.len()];
        for state in &self.states {
            for &(lhs, target) in &state.shift_goto_map_nonterm {
                always_push[lhs] &= target.push;
            }
        }
        let implicit = if split && variant_names_in_order.len() < 255 {
            let kinds = variant_names_for_nonterm
                .iter()
                .map(|name| {
                    variant_names_in_order
                        .iter()
                        .position(|(n, _, _)| n == name)
                        .map_or(0, |idx| (idx + 1) as u8)
                })
                .collect::<Vec<_>>();
            self.implicit_tags(&kinds, u8::from(terminal_data_used))
        } else {
            None
        };
        let tracked = implicit.is_none();
        // Both dispatchers call the same action-chain helpers. The second
        // pass needs only the rule functions that read typed fields.
        if split {
            fn_reduce_for_each_rule_stream = TokenStream::new();
        }
        use crate::nonterminal_info::ReduceAction;
        // Index live, ordinary left-recursive lists by element. Exclude
        // accumulator rewrites and boxed values with different storage.
        let mut append_lists =
            std::collections::BTreeMap::<usize, Vec<(usize, usize, usize)>>::new();
        if self.use_payload_stack() && !tracked && !self.custom_location && self.states.len() <= 256
        {
            for (next, (parent, rr)) in self
                .nonterminals
                .iter()
                .enumerate()
                .flat_map(|(p, n)| n.rules.iter().map(move |r| (p, r)))
                .enumerate()
            {
                let info = &self.nonterminals[parent];
                if !always_push[parent]
                    || info.ruletype_boxed
                    || lists.storage.contains_key(&parent)
                    || info.nonterm_type
                        != Some(rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
                    || rr.tokens.iter().any(|t| !t.reduce_action_chains.is_empty())
                {
                    continue;
                }
                let elem = match rr.reduce_action {
                    Some(ReduceAction::VecInit(0)) if rr.tokens.len() == 1 => 0,
                    Some(ReduceAction::VecPush {
                        vec_idx: 0,
                        elem_idx,
                    }) if (elem_idx == 1
                        || (elem_idx == 2
                            && matches!(rr.tokens[1].symbol, Symbol::Terminal(_))
                            && !self.rule_token_data_observed(rr, 1)))
                        && rr.tokens.len() == elem_idx + 1
                        && rr.tokens[0].symbol == Symbol::NonTerminal(parent) =>
                    {
                        elem_idx
                    }
                    _ => continue,
                };
                if let Symbol::NonTerminal(child) = rr.tokens[elem].symbol {
                    append_lists
                        .entry(child)
                        .or_default()
                        .push((next, parent, elem));
                }
            }
        }
        let mut terminal_lists = std::collections::BTreeMap::new();
        let mut appended = std::collections::BTreeMap::new();
        let mut count_appends = std::collections::BTreeMap::new();
        let mut direct_terms = std::collections::BTreeMap::new();
        let mut identity_rules = Vec::new();
        let mut planned_folds = Vec::new();
        let mut rule_index: usize = 0;
        for (nonterm_idx, nonterm) in self.nonterminals.iter().enumerate() {
            for (rule_local_id, rule) in nonterm.rules.iter().enumerate() {
                let reduce_fn_ident = if split {
                    format_ident!("__typed_{}_{}", nonterm.name.value(), rule_local_id)
                } else {
                    format_ident!("reduce_{}_{}", nonterm.name.value(), rule_local_id)
                };

                let rule_debug_str = format!(
                    "{} -> {}",
                    self.nonterm_pretty_name(nonterm_idx),
                    rule.tokens
                        .iter()
                        .map(|t| {
                            match t.symbol {
                                Symbol::Terminal(term) => self.class_pretty_name_list(term, 5),
                                Symbol::NonTerminal(nonterm) => self.nonterm_pretty_name(nonterm),
                            }
                        })
                        .collect::<Vec<_>>()
                        .join(" ")
                );

                if rule.is_used {
                    if let Some(fold) = self.planned_list_fold(nonterm_idx, rule, rule_index) {
                        planned_folds.push(fold);
                    }
                    let variant_name = &variant_names_for_nonterm[nonterm_idx];
                    let has_chains = rule
                        .tokens
                        .iter()
                        .any(|t| !t.reduce_action_chains.is_empty());
                    // With implicit tags, ignored positions have no payload.
                    // A group or delimited list forwarding its only live
                    // binding can leave that payload in place.
                    if !tracked
                        && self.use_payload_stack()
                        && !self.custom_location
                        && !has_chains
                        && always_push[nonterm_idx]
                        && variant_name != &empty_variant_name
                        && !lists.actions.contains_key(&(nonterm_idx, rule_local_id))
                        && !lists.storage.contains_key(&nonterm_idx)
                    {
                        let forwarded = match &rule.reduce_action {
                            Some(ReduceAction::Identity(i)) => Some(*i),
                            Some(ReduceAction::Custom(action)) => {
                                syn::parse2::<syn::Block>(action.body.clone())
                                    .ok()
                                    .and_then(|b| {
                                        let [syn::Stmt::Expr(value, None)] = b.stmts.as_slice()
                                        else {
                                            return None;
                                        };
                                        (0..rule.tokens.len()).find(|&i| {
                                            list::binding(value, &rule.token_binding_ident(i))
                                        })
                                    })
                            }
                            _ => None,
                        };
                        if let Some(pos) = forwarded {
                            if token_to_variant_name(rule.tokens[pos].symbol) == variant_name
                                && (0..rule.tokens.len())
                                    .all(|i| self.rule_token_data_observed(rule, i) == (i == pos))
                            {
                                let len = rule.tokens.len();
                                reduce_action_case_streams.extend(quote!{
                                    #rule_index=>{
                                        if #len > 1 && !<Self as #module_prefix::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                                            location_stack.truncate(location_stack.len()-#len);
                                        }
                                        debug_assert!(push_data);
                                        Ok(())
                                    }
                                });
                                rule_index += 1;
                                continue;
                            }
                        }
                    }
                    // Pure units with identical representations can keep the
                    // payload in place. Never skip an action chain.
                    if self.optimize
                        && !has_chains
                        && variant_name != &empty_variant_name
                        && (matches!(rule.reduce_action, Some(ReduceAction::Identity(0)))
                            || (matches!(rule.reduce_action, Some(ReduceAction::VecInit(0)))
                                && lists
                                    .storage
                                    .get(&nonterm_idx)
                                    .is_some_and(|x| x.forwards_first)))
                        && rule.tokens.len() == 1
                        && (tracked || always_push[nonterm_idx])
                        && token_to_variant_name(rule.tokens[0].symbol) == variant_name
                    {
                        identity_rules.push(rule_index);
                        rule_index += 1;
                        continue;
                    }
                    if tracked
                        && variant_name == &empty_variant_name
                        && rule.reduce_action.is_none()
                        && !has_chains
                    {
                        empty_noop_rules_by_len
                            .entry(rule.tokens.len())
                            .or_default()
                            .push(rule_index);
                        rule_index += 1;
                        continue;
                    }

                    // Generate debug assertions to verify that the variants on the data stack
                    // match the expected token/non-terminal variants in the production rule.
                    let mut debug_tag_check_stream = TokenStream::new();
                    for (token_idx, token) in rule.tokens.iter().enumerate().rev() {
                        let token_index_from_end = rule.tokens.len() - 1 - token_idx;
                        let variant_name = token_to_variant_name(token.symbol);

                        if variant_name == &empty_variant_name {
                            debug_tag_check_stream.extend(quote! {
                                debug_assert!(
                                    matches!(
                                            __data_stack.get(
                                                __data_stack.len()-1-#token_index_from_end
                                        ),
                                        Some(&#data_enum_typename::Empty)
                                    )
                                );
                            });
                        } else if self.rule_token_data_observed(rule, token_idx) {
                            debug_tag_check_stream.extend(quote! {
                                debug_assert!(
                                    matches!(
                                            __data_stack.get(
                                                __data_stack.len()-1-#token_index_from_end
                                        ),
                                        Some(&#data_enum_typename::#variant_name(_))
                                    )
                                );
                            });
                        } else {
                            debug_tag_check_stream.extend(quote! {
                                debug_assert!(
                                    matches!(
                                            __data_stack.get(
                                                __data_stack.len()-1-#token_index_from_end
                                        ),
                                        Some(&#data_enum_typename::#variant_name(_) | &#data_enum_typename::Empty)
                                    )
                                );
                            });
                        }
                    }

                    // Generate code to extract values and locations from the stacks for the reduce action.
                    // Since the data stack is a single unified vector, we pop from it in reverse chronological order (right to left).
                    let mut extract_data_stream = TokenStream::new();

                    let mut location_maptos = Vec::with_capacity(rule.tokens.len());
                    let mut data_maptos = Vec::with_capacity(rule.tokens.len());

                    // Prefer the positional binding when both forms occur. The
                    // named alias is introduced after extracting the location.
                    let parent_location = |idx: usize| {
                        let indexed = format!("__rustylr_location_{idx}");
                        if rule.reduce_action_contains_ident(&indexed) {
                            return Some(indexed);
                        }
                        let binding = rule.tokens[idx].mapto.as_ref()?;
                        let named = utils::location_variable_name(binding.value());
                        rule.reduce_action_contains_ident(&named).then_some(named)
                    };

                    for (token_idx, token) in rule.tokens.iter().enumerate().rev() {
                        let variant_name = token_to_variant_name(token.symbol);

                        // After unit production elimination the enclosing action
                        // may need the location even when no inlined action reads it.
                        let parent = parent_location(token_idx);
                        let location_mapto = if token.reduce_action_chains.is_empty() {
                            parent.map(|name| format_ident!("{}", name))
                        } else if parent.is_some()
                            || token.reduce_action_chains.iter().any(|&idx| {
                                self.custom_reduce_actions[idx].input_location.is_some()
                            })
                        {
                            Some(format_ident!("__rustylr_location_{}", token_idx))
                        } else {
                            None
                        };
                        location_maptos.push(location_mapto);

                        // Determine mapto for data
                        let mapto = if variant_name != &empty_variant_name {
                            if let Some(first_chain) = token.reduce_action_chains.first() {
                                let first_chain = &self.custom_reduce_actions[*first_chain];
                                if first_chain.input_type.is_some() {
                                    Some(format_ident!("__rustylr_data_{}", token_idx))
                                } else {
                                    None
                                }
                            } else {
                                // check if index-based variable __rustylr_data_{token_idx} is used
                                let index_var_used = rule.reduce_action_contains_ident(&format!(
                                    "__rustylr_data_{}",
                                    token_idx
                                ));

                                if let Some(mapto) = &token.mapto {
                                    let mapto_used =
                                        rule.reduce_action_contains_ident(mapto.value().as_str());
                                    if index_var_used {
                                        Some(format_ident!("__rustylr_data_{}", token_idx))
                                    } else if mapto_used {
                                        Some(format_ident!("{}", mapto.value()))
                                    } else {
                                        None
                                    }
                                } else {
                                    if index_var_used {
                                        Some(format_ident!("__rustylr_data_{}", token_idx))
                                    } else {
                                        None
                                    }
                                }
                            }
                        } else {
                            None
                        };

                        if variant_name != &empty_variant_name && mapto.is_some() {
                            let is_boxed = match token.symbol {
                                Symbol::Terminal(_) => self.is_tokentype_boxed,
                                Symbol::NonTerminal(nonterm_idx) => {
                                    self.nonterminals[nonterm_idx].ruletype_boxed
                                }
                            };
                            data_maptos.push(Some((
                                variant_name.clone(),
                                mapto.unwrap(),
                                is_boxed,
                            )));
                        } else {
                            data_maptos.push(None);
                        }
                    }

                    // On a unit reduction the runtime moved the sole child
                    // into location0. Only an owned child binding needs a copy.
                    if let [child] = location_maptos.as_slice() {
                        if let Some(name) = child {
                            extract_data_stream.extend(quote! {
                                let mut #name = ::core::clone::Clone::clone(__rustylr_location0);
                            });
                        }
                    } else {
                        let mut consecutive_unneeded = 0;
                        for loc_mapto in &location_maptos {
                            if let Some(loc_mapto) = loc_mapto {
                                if consecutive_unneeded > 0 {
                                    if consecutive_unneeded == 1 {
                                        extract_data_stream.extend(quote! {
                                            if !<Self as #module_prefix::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                                                __location_stack.pop();
                                            }
                                        });
                                    } else {
                                        let consecutive_unneeded =
                                            syn::Index::from(consecutive_unneeded);
                                        extract_data_stream.extend(quote! {
                                            if !<Self as #module_prefix::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                                                __location_stack.truncate(__location_stack.len() - #consecutive_unneeded);
                                            }
                                        });
                                    }
                                    consecutive_unneeded = 0;
                                }
                                extract_data_stream.extend(quote! {
                                    let mut #loc_mapto = if <Self as #module_prefix::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                                        <#location_typename as #module_prefix::Location>::empty_after(::core::option::Option::None)
                                    } else {
                                        __location_stack.pop().unwrap()
                                    };
                                });
                            } else {
                                consecutive_unneeded += 1;
                            }
                        }
                        if consecutive_unneeded > 0 {
                            if consecutive_unneeded == 1 {
                                extract_data_stream.extend(quote! {
                                    if !<Self as #module_prefix::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                                        __location_stack.pop();
                                    }
                                });
                            } else {
                                let consecutive_unneeded = syn::Index::from(consecutive_unneeded);
                                extract_data_stream.extend(quote! {
                                    if !<Self as #module_prefix::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                                        __location_stack.truncate(__location_stack.len() - #consecutive_unneeded);
                                    }
                                });
                            }
                        }
                    }

                    // An unfused list reduction can append in its existing slot.
                    // Keep the location pops and any user action chains unchanged.
                    let append_in_place = match &rule.reduce_action {
                        Some(ReduceAction::VecPush {
                            vec_idx: 0,
                            elem_idx,
                        }) if self.optimize
                            && (!split || always_push[nonterm_idx])
                            && !nonterm.ruletype_boxed
                            && nonterm.nonterm_type
                                == Some(
                                    rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft,
                                )
                            && rule.tokens[0].symbol == Symbol::NonTerminal(nonterm_idx)
                            && matches!(rule.tokens[*elem_idx].symbol, Symbol::NonTerminal(_))
                            && rule
                                .tokens
                                .iter()
                                .all(|t| t.reduce_action_chains.is_empty())
                            && data_maptos.last().is_some_and(Option::is_some) =>
                        {
                            data_maptos.pop();
                            Some(rule.token_binding_ident(*elem_idx))
                        }
                        _ => None,
                    };
                    // Bindings are in pop order. Keep the leftmost slot for
                    // the result if we move its payload out or know it is Empty.
                    // An ignored value can still own data, so let the usual
                    // pop/truncate logic drop it in the original order.
                    let reuse_slot = self.optimize
                        && !split
                        && append_in_place.is_none()
                        && rule.tokens.first().is_some_and(|first| {
                            data_maptos.last().is_some_and(Option::is_some)
                                || token_to_variant_name(first.symbol) == &empty_variant_name
                        });
                    let first_binding = if reuse_slot {
                        data_maptos.pop().flatten()
                    } else {
                        None
                    };
                    let mut terminal_arg = None;
                    // 2. Generate data stack pops/truncates
                    {
                        let mut consecutive_unneeded = 0;
                        for (pop_index, data_info) in data_maptos.iter().enumerate() {
                            if let Some((variant_name, data_mapto, is_boxed)) = data_info {
                                if consecutive_unneeded > 0 {
                                    if consecutive_unneeded == 1 {
                                        extract_data_stream.extend(discard_one.clone());
                                    } else {
                                        let consecutive_unneeded =
                                            syn::Index::from(consecutive_unneeded);
                                        extract_data_stream.extend(quote! {
                                            __data_stack.truncate(__data_stack.len() - #consecutive_unneeded);
                                        });
                                    }
                                    consecutive_unneeded = 0;
                                }
                                if split {
                                    let idx = syn::Index::from(
                                        variant_names_in_order
                                            .iter()
                                            .position(|(n, _, _)| n == variant_name)
                                            .unwrap()
                                            + 1,
                                    );
                                    let deref = is_boxed.then(|| quote!(*));
                                    let pop_tag = tracked.then(|| {
                                        quote! {
                                            let tag=__data_stack.tags.pop();
                                            debug_assert_eq!(tag,Some(#idx));
                                        }
                                    });
                                    if pop_index == 0
                                        && rule.tokens.len() > 1
                                        && self.use_payload_stack()
                                        && !tracked
                                        && !self.is_tokentype_boxed
                                        && !self.custom_location
                                        && matches!(
                                            rule.tokens.last().unwrap().symbol,
                                            Symbol::Terminal(_)
                                        )
                                        && !has_chains
                                        && variant_names_for_nonterm[nonterm_idx]
                                            != empty_variant_name
                                    {
                                        terminal_arg = Some(variant_name);
                                        extract_data_stream.extend(
                                            quote! {let mut #data_mapto=__rustylr_local_term;},
                                        );
                                    } else {
                                        extract_data_stream.extend(quote!{
                                            #pop_tag
                                            let mut #data_mapto=#deref __data_stack.#variant_name.pop().unwrap();
                                        });
                                    }
                                } else if self.optimize {
                                    let take = take_fn(variant_name);
                                    extract_data_stream.extend(quote! {
                                        let mut #data_mapto=Self::#take::<false>(__data_stack);
                                    });
                                } else {
                                    let val_extracted = if *is_boxed {
                                        quote! { *val }
                                    } else {
                                        quote! { val }
                                    };
                                    extract_data_stream.extend(quote! {
                                    let mut #data_mapto = match __data_stack.pop().unwrap() {
                                        #data_enum_typename::#variant_name(val) => #val_extracted,
                                        _ => unreachable!(),
                                    };
                                });
                                }
                            } else if tracked {
                                consecutive_unneeded += 1;
                            }
                        }
                        if consecutive_unneeded > 0 {
                            if consecutive_unneeded == 1 {
                                extract_data_stream.extend(discard_one.clone());
                            } else {
                                let consecutive_unneeded = syn::Index::from(consecutive_unneeded);
                                extract_data_stream.extend(quote! {
                                    __data_stack.truncate(__data_stack.len() - #consecutive_unneeded);
                                });
                            }
                        }
                    }

                    if let Some((variant, binding, _)) = first_binding {
                        let take = take_fn(&variant);
                        extract_data_stream.extend(quote! {
                            let mut #binding = Self::#take::<true>(__data_stack);
                        });
                    }

                    let mut alias_stream = TokenStream::new();
                    for (token_idx, token) in rule.tokens.iter().enumerate() {
                        if token.reduce_action_chains.is_empty() {
                            if let Some(mapto) = &token.mapto {
                                let mapto_used =
                                    rule.reduce_action_contains_ident(mapto.value().as_str());
                                let index_var_used = rule.reduce_action_contains_ident(&format!(
                                    "__rustylr_data_{}",
                                    token_idx
                                ));
                                if mapto_used && index_var_used {
                                    let mapto_ident = format_ident!("{}", mapto.value());
                                    let data_varname =
                                        format_ident!("__rustylr_data_{}", token_idx);
                                    alias_stream.extend(quote! {
                                        let mut #mapto_ident = #data_varname;
                                    });
                                }

                                let location_varname_str =
                                    utils::location_variable_name(mapto.value());
                                let location_mapto_used =
                                    rule.reduce_action_contains_ident(&location_varname_str);
                                let location_index_varname_str =
                                    format!("__rustylr_location_{}", token_idx);
                                let location_index_var_used =
                                    rule.reduce_action_contains_ident(&location_index_varname_str);
                                if location_mapto_used && location_index_var_used {
                                    let mapto_ident = format_ident!("{}", location_varname_str);
                                    let data_varname =
                                        format_ident!("{}", location_index_varname_str);
                                    alias_stream.extend(quote! {
                                        let mut #mapto_ident = #data_varname;
                                    });
                                }
                            }
                        }
                    }

                    let mut custom_reduce_action_stream = TokenStream::new();
                    for (token_idx, token) in rule.tokens.iter().enumerate() {
                        if token.reduce_action_chains.is_empty() {
                            continue;
                        }
                        let data_varname = format_ident!("__rustylr_data_{}", token_idx);
                        let location_varname = format_ident!("__rustylr_location_{}", token_idx);
                        let location_used_in_this_action = parent_location(token_idx).is_some();

                        for (idx, &chain_idx) in token.reduce_action_chains.iter().enumerate() {
                            let action = &self.custom_reduce_actions[chain_idx];
                            let fn_name = format_ident!("custom_reduce_action_{}", chain_idx);

                            let data_arg = if action.input_type.is_some() {
                                quote! { #data_varname, }
                            } else {
                                quote! {}
                            };

                            // if location is needed for later reduce action, pass by clone
                            // else, pass by move
                            let mut location_used_later = location_used_in_this_action;
                            if !location_used_later {
                                for &chain_idx in token.reduce_action_chains[idx + 1..].iter() {
                                    let action = &self.custom_reduce_actions[chain_idx];
                                    if action.input_location.is_some() {
                                        location_used_later = true;
                                        break;
                                    }
                                }
                            }
                            let location_arg = if action.input_location.is_some() {
                                if location_used_later {
                                    quote! { #location_varname.clone(), }
                                } else {
                                    quote! { #location_varname, }
                                }
                            } else {
                                quote! {}
                            };

                            custom_reduce_action_stream.extend(quote! {
                                let mut #data_varname = Self::#fn_name(
                                    #data_arg
                                    #location_arg
                                    __rustylr_allocator,
                                ).map_err(#module_prefix::parser::Failure::Syntax)?;
                            });
                        }

                        if let Some(mapto) = &token.mapto {
                            let mapto_ident = format_ident!("{}", mapto.value());
                            if rule.reduce_action_contains_ident(mapto.value().as_str()) {
                                custom_reduce_action_stream.extend(quote! {
                                    let mut #mapto_ident = #data_varname;
                                });
                            }
                            let location_mapto_str = utils::location_variable_name(mapto.value());

                            if rule.reduce_action_contains_ident(&location_mapto_str) {
                                let location_mapto_varname =
                                    format_ident!("{}", location_mapto_str);
                                custom_reduce_action_stream.extend(quote! {
                                    let mut #location_mapto_varname = #location_varname;
                                });
                            }
                        }
                    }

                    reduce_action_case_streams.extend(quote! {
                        #rule_index => Self::#reduce_fn_ident( data_stack, location_stack, push_data, location0 ),
                    });

                    if split {
                        debug_tag_check_stream = TokenStream::new();
                    }
                    let list = lists.storage.get(&nonterm_idx);
                    // Bind the public handle before extracting user symbols so
                    // a symbol named allocator shadows only the public binding.
                    let expose_allocator = matches!(&rule.reduce_action, Some(ReduceAction::Custom(action)) if action.contains_ident("allocator"))
                        .then(|| quote!(let allocator = __rustylr_allocator;));
                    let bind_allocator = quote! {
                        let __rustylr_allocator = #handle;
                        #expose_allocator
                    };
                    let reduce_action_body = match &rule.reduce_action {
                        Some(ReduceAction::Custom(custom)) => {
                            let body = lists
                                .actions
                                .get(&(nonterm_idx, rule_local_id))
                                .unwrap_or(&custom.body);
                            let ty = list
                                .map(|acc| &acc.ty)
                                .or(nonterm.ruletype.as_ref())
                                .or(custom.discarded_type.as_ref());
                            let result = action_result(body, ty, reduce_error_typename);
                            quote! { #result.map_err(#module_prefix::parser::Failure::Syntax)? }
                        }
                        Some(ReduceAction::Identity(identity_idx)) => {
                            let ith_ident = rule.token_binding_ident(*identity_idx);
                            quote! { #ith_ident }
                        }
                        Some(ReduceAction::VecConcat) => {
                            let left = rule.token_binding_ident(0);
                            let right = rule.token_binding_ident(1);
                            quote! {{
                                #left.try_reserve(#right.len())?;
                                #left.extend(#right);
                                #left
                            }}
                        }
                        Some(ReduceAction::VecCollect) => {
                            let len = rule.tokens.len();
                            let items = (0..len).map(|i| rule.token_binding_ident(i));
                            quote! {{
                                let mut __items = #module_prefix::__prelude::Vec::new_in(__rustylr_allocator);
                                __items.try_reserve_exact(#len)?;
                                #(__items.push(#items);)*
                                __items
                            }}
                        }
                        Some(ReduceAction::VecInit(elem_idx)) => {
                            let elem_ident = rule.token_binding_ident(*elem_idx);
                            if let Some(acc) = list {
                                acc.append(acc.seed.clone(), quote!(#elem_ident))
                            } else {
                                init_list(quote!(#elem_ident))
                            }
                        }
                        Some(ReduceAction::VecPush { vec_idx, elem_idx }) => {
                            // A unit production may have been eliminated. Require the
                            // same representation as the shifted terminal and no
                            // observable action between the shift and the count.
                            if !split
                                && (self.is_u8 || self.is_char)
                                && !self.is_tokentype_boxed
                                && !nonterm.ruletype_boxed
                                && list.is_some_and(|acc| acc.scalar_count())
                                && *vec_idx == 0
                                && *elem_idx == 1
                                && rule.tokens.len() == 2
                                && rule.tokens[0].symbol == Symbol::NonTerminal(nonterm_idx)
                                && token_to_variant_name(rule.tokens[1].symbol)
                                    == &terminal_variant_name
                                && rule
                                    .tokens
                                    .iter()
                                    .all(|t| t.reduce_action_chains.is_empty())
                            {
                                let variant = &variant_names_for_nonterm[nonterm_idx];
                                count_appends.insert(
                                    rule_index,
                                    quote! {
                                        match values.last_mut().unwrap() {
                                            Self::#variant(count) => *count += __n,
                                            _=> unreachable!(),
                                        }
                                    },
                                );
                            }
                            let vec_ident = rule.token_binding_ident(*vec_idx);
                            let elem_ident = rule.token_binding_ident(*elem_idx);
                            if let Some(acc) = list {
                                acc.append(quote!(#vec_ident), quote!(#elem_ident))
                            } else {
                                quote! {{
                                    #vec_ident.push_value(#elem_ident)?;
                                    #vec_ident
                                }}
                            }
                        }
                        Some(ReduceAction::VecEmpty) => list.map_or_else(
                            || quote!(#module_prefix::__prelude::Vec::new_in(__rustylr_allocator)),
                            |a| a.seed.clone(),
                        ),
                        Some(ReduceAction::OptionSome(elem_idx)) => {
                            let elem_ident = rule.token_binding_ident(*elem_idx);
                            quote! { Some(#elem_ident) }
                        }
                        Some(ReduceAction::OptionNone) => {
                            quote! { None }
                        }
                        Some(ReduceAction::Tuple(indices)) => {
                            let idents = indices.iter().map(|&idx| rule.token_binding_ident(idx));
                            quote! { (#(#idents,)*) }
                        }
                        None => TokenStream::new(),
                    };
                    let variant_name = &variant_names_for_nonterm[nonterm_idx];
                    if variant_name != &empty_variant_name {
                        let res_expr = if reduce_action_body.is_empty() {
                            quote! { () }
                        } else {
                            quote! { #reduce_action_body }
                        };
                        let push_val = if nonterm.ruletype_boxed {
                            quote! { #module_prefix::parser::allocation::try_box_in(__res,__rustylr_allocator)? }
                        } else {
                            quote! { __res }
                        };
                        let commit_value = if let Some(elem) = append_in_place {
                            let append = if let Some(acc) = list {
                                acc.update(quote!(__rustylr_items), quote!(#elem))
                            } else {
                                quote!(__rustylr_items.push_value(#elem)?)
                            };
                            if split {
                                quote! {
                                    debug_assert!(__push_data);
                                    let __rustylr_items=__data_stack.#variant_name.last_mut().unwrap();
                                    #append;
                                }
                            } else {
                                quote! {
                                    let __rustylr_slot = __data_stack.last_mut().unwrap();
                                    match __rustylr_slot {
                                        Self::#variant_name(__rustylr_items) => #append,
                                        _ => unreachable!(),
                                    }
                                    if !__push_data {
                                        *__rustylr_slot = Self::Empty;
                                    }
                                }
                            }
                        } else if always_push[nonterm_idx] {
                            let store = if reuse_slot {
                                quote! { *__data_stack.last_mut().unwrap() = Self::#variant_name(#push_val); }
                            } else if !tracked {
                                quote! {__data_stack.#variant_name.push_value(#push_val)?;}
                            } else {
                                quote! { __data_stack.push_value(Self::#variant_name(#push_val))?; }
                            };
                            quote! {
                                debug_assert!(__push_data);
                                let __res = #res_expr;
                                #store
                            }
                        } else {
                            // A valueless unit bypass can suppress this one
                            // result even when other callers need the value.
                            // Input chains have already run unconditionally.
                            let skip = self.optimize
                                && matches!(
                                    &rule.reduce_action,
                                    Some(ReduceAction::Custom(action)) if action.can_skip_if_unused()
                                );
                            let evaluate = quote!(let __res = #res_expr;);
                            let eager = (!skip).then_some(&evaluate);
                            let on_demand = skip.then_some(&evaluate);
                            let store = if reuse_slot {
                                quote! { *__data_stack.last_mut().unwrap() = Self::#variant_name(#push_val); }
                            } else {
                                quote! { __data_stack.push_value(Self::#variant_name(#push_val))?; }
                            };
                            let empty = (!reuse_slot).then(
                                || quote! { else { __data_stack.push_value(Self::Empty)?; } },
                            );
                            quote! {
                                #eager
                                if __push_data {
                                    #on_demand
                                    #store
                                } #empty
                            }
                        };
                        // Pass the result directly to a proven list reduction.
                        // Evaluate the original action before borrowing the list
                        // or allocating its first buffer.
                        if !has_chains
                            && always_push[nonterm_idx]
                            && !nonterm.ruletype_boxed
                            && list.is_none()
                            && rule.tokens.len() > 1
                            && matches!(rule.reduce_action, Some(ReduceAction::Custom(_)))
                            && append_lists.contains_key(&nonterm_idx)
                            && !nonterm.rules.iter().any(|rr| {
                                rr.tokens
                                    .iter()
                                    .any(|t| t.symbol == Symbol::NonTerminal(nonterm_idx))
                            })
                        {
                            for &(next, parent, elem) in &append_lists[&nonterm_idx] {
                                let field = &variant_names_for_nonterm[parent];
                                if field == &empty_variant_name || field == variant_name {
                                    continue;
                                }
                                let (name, store) = if elem == 0 {
                                    let initial = init_list(quote!(__res));
                                    (
                                        format_ident!("__start_list_{}_{}", rule_index, next),
                                        quote!(__data_stack.#field.push_value(#initial)?;),
                                    )
                                } else {
                                    (
                                        format_ident!("__append_{}_{}", rule_index, next),
                                        quote!(__data_stack.#field.last_mut().unwrap().push_value(__res)?;),
                                    )
                                };
                                let restore=terminal_arg.map(|f| {
                                    quote!(let __rustylr_local_term=__data_stack.#f.pop().unwrap();)
                                });
                                if terminal_arg.is_some() {
                                    let method =
                                        format_ident!("__local_list_{}_{}", rule_index, next);
                                    terminal_lists
                                        .insert((rule_index, next), (parent, method.clone()));
                                    fn_reduce_for_each_rule_stream.extend(quote! {
                                        #[inline(always)]
                                        fn #method(
                                            __rustylr_local_term:#token_typename,
                                            __data_stack:&mut #stack,
                                            __location_stack:&mut Vec<#location_typename,__RustyLRAllocator>,
                                            __rustylr_location0:&#location_typename
                                        )->Result<(),#module_prefix::parser::Failure<#reduce_error_typename>>{
                                            let __push_data=true;
                                            #bind_allocator
                                            #extract_data_stream
                                            #alias_stream
                                            #custom_reduce_action_stream
                                            let __res=#res_expr;
                                            #store
                                            Ok(())
                                        }
                                    });
                                }
                                if elem > 1 {
                                    continue;
                                }
                                appended.insert((rule_index, next), (parent, name.clone()));
                                fn_reduce_for_each_rule_stream.extend(quote! {
                                    #[inline(always)]
                                    fn #name(
                                        __data_stack:&mut #stack,
                                        __location_stack:&mut Vec<#location_typename,__RustyLRAllocator>,
                                        __rustylr_location0:&#location_typename
                                    )->Result<(),#module_prefix::parser::Failure<#reduce_error_typename>>{
                                        let __push_data=true;
                                        #restore
                                        #bind_allocator
                                        #extract_data_stream
                                        #alias_stream
                                        #custom_reduce_action_stream
                                        let __res=#res_expr;
                                        #store
                                        Ok(())
                                    }
                                });
                            }
                        }
                        // A shifted terminal may still be in a local variable.
                        // Use the same body and binding order on both paths.
                        let mut extra_arg = TokenStream::new();
                        // Keep leaf and short call constructors next to their
                        // shifts so owned tokens can remain in locals.
                        let inline_constructor = self.use_payload_stack()
                            && split && !tracked && !has_chains
                            && matches!(rule.tokens.first().map(|t| &t.symbol), Some(Symbol::Terminal(_)))
                            && (rule.tokens.len()==1 ||
                                ((3..=5).contains(&rule.tokens.len()) && rule.tokens.iter().any(|t|{
                                    let Symbol::NonTerminal(n)=t.symbol else{return false};
                                    self.nonterminals[n].nonterm_type==Some(rusty_lr_core::parser::nonterminal::NonTerminalType::Star)
                                })));
                        let inline = if terminal_arg.is_some() || inline_constructor {
                            quote!(#[inline(always)])
                        } else {
                            quote!(#[inline])
                        };
                        let mut method = reduce_fn_ident.clone();
                        if let Some(field) = terminal_arg {
                            method = format_ident!("__from_terminal_{}", rule_index);
                            direct_terms.insert(rule_index, method.clone());
                            extra_arg = quote!(__rustylr_local_term:#token_typename,);
                            fn_reduce_for_each_rule_stream.extend(quote!{
                                #[inline(always)]
                                fn #reduce_fn_ident(data_stack:&mut #stack,loc:&mut Vec<#location_typename,__RustyLRAllocator>,push:bool,l:&#location_typename)->Result<(),#module_prefix::parser::Failure<#reduce_error_typename>>{
                                    let term=data_stack.#field.pop().unwrap();
                                    Self::#method(term,data_stack,loc,push,l)
                                }
                            });
                        }
                        fn_reduce_for_each_rule_stream.extend(quote! {
                            #[doc = #rule_debug_str]
                            #inline
                            fn #method(
                                #extra_arg
                                __data_stack: &mut #stack,
                                __location_stack: &mut Vec<#location_typename,__RustyLRAllocator>,
                                __push_data: bool,
                                __rustylr_location0: &#location_typename,
                            ) -> Result<(),#module_prefix::parser::Failure<#reduce_error_typename>> {
                                #[cfg(debug_assertions)]
                                {
                                    #debug_tag_check_stream
                                }

                                #bind_allocator
                                        #extract_data_stream
                                #alias_stream
                                #custom_reduce_action_stream

                                #commit_value
                                Ok(())
                            }
                        });
                    } else {
                        let push_empty = (!reuse_slot)
                            .then(|| quote! { __data_stack.push_value(Self::Empty)?; });
                        // Keep must_use diagnostics on untyped action tails.
                        // A discarded *typed* result is intentionally unused.
                        let evaluate = rule.reduce_action.as_ref().map(|action| match action {
                            ReduceAction::Custom(a) if a.discarded_type.is_none() => {
                                quote!(#reduce_action_body;)
                            }
                            _ => quote!(let _ = #reduce_action_body;),
                        });
                        fn_reduce_for_each_rule_stream.extend(quote! {
                            #[doc = #rule_debug_str]
                            #[inline]
                            fn #reduce_fn_ident(
                                __data_stack: &mut #stack,
                                __location_stack: &mut Vec<#location_typename,__RustyLRAllocator>,
                                __push_data: bool,
                                __rustylr_location0: &#location_typename,
                            ) -> Result<(),#module_prefix::parser::Failure<#reduce_error_typename>> {
                                #[cfg(debug_assertions)]
                                {
                                    #debug_tag_check_stream
                                }

                                #bind_allocator
                                        #extract_data_stream
                                #alias_stream
                                #custom_reduce_action_stream

                                #evaluate
                                #push_empty

                                Ok(())
                            }
                        });
                    }
                }
                rule_index += 1;
            }
        }

        let clear_slot = if !tracked {
            // Only unconditional, value-preserving identities reach the
            // shared identity arm without explicit tags.
            quote!(unreachable!();)
        } else if split {
            quote!(data_stack.truncate(data_stack.len()-1);data_stack.push_value(Self::Empty)?;)
        } else {
            quote!(*data_stack.last_mut().unwrap()=Self::Empty;)
        };
        if !identity_rules.is_empty() {
            reduce_action_case_streams.extend(quote! {
                #(#identity_rules)|* => {
                    if !push_data {
                        #clear_slot
                    }
                    Ok(())
                }
            });
        }

        for (rhs_len, rule_indices) in empty_noop_rules_by_len {
            let body = if rhs_len == 0 {
                quote! {
                    data_stack.push_value(Self::Empty)?;
                    Ok(())
                }
            } else if rhs_len == 1 {
                quote! {
                    #clear_slot
                    Ok(())
                }
            } else {
                quote! {
                    if !<Self as #module_prefix::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                        location_stack.truncate(location_stack.len() - #rhs_len);
                    }
                    let new_len = data_stack.len() - #rhs_len;
                    data_stack.truncate(new_len + 1);
                    #clear_slot
                    Ok(())
                }
            };
            reduce_action_case_streams.extend(quote! {
                #(#rule_indices)|* => {
                    #body
                }
            });
        }

        let mut start_extracter_impls = TokenStream::new();
        for (branch_idx, start_rule_name) in self.start_rule_names.iter().enumerate() {
            let s_idx = *self
                .nonterminals_index
                .get(start_rule_name.value())
                .unwrap();
            let s_variant_name = &variant_names_for_nonterm[s_idx];
            let s_ruletype = self.nonterminals[s_idx]
                .ruletype
                .as_ref()
                .unwrap_or(&quote! {()})
                .clone();
            let branch_idx_u32 = branch_idx as u32;
            let start_extracter_typename = format_ident!("{}Extracter", start_rule_name.value());

            if s_variant_name != &empty_variant_name {
                let s_val_expr = if self.nonterminals[s_idx].ruletype_boxed {
                    quote! { *val }
                } else {
                    quote! { val }
                };
                start_extracter_impls.extend(quote! {
                    #[doc(hidden)]
                    #[allow(non_camel_case_types, dead_code)]
                    pub struct #start_extracter_typename;

                    impl #generics #module_prefix::parser::semantic_value::StartExtractor<#data_enum_typename> for #start_extracter_typename {
                        type StartType = #s_ruletype;
                        const BRANCH_INDEX: u32 = #branch_idx_u32;

                        fn extract(value: #data_enum_typename) -> Option<Self::StartType> {
                            #[allow(unreachable_patterns, unused_variables)]
                            match value {
                                #data_enum_typename::#s_variant_name(val) => Some(#s_val_expr),
                                _ => None,
                            }
                        }
                    }
                });
            } else {
                start_extracter_impls.extend(quote! {
                    #[doc(hidden)]
                    #[allow(non_camel_case_types, dead_code)]
                    pub struct #start_extracter_typename;

                    impl #generics #module_prefix::parser::semantic_value::StartExtractor<#data_enum_typename> for #start_extracter_typename {
                        type StartType = #s_ruletype;
                        const BRANCH_INDEX: u32 = #branch_idx_u32;

                        fn extract(value: #data_enum_typename) -> Option<Self::StartType> {
                            #[allow(unreachable_patterns, unused_variables)]
                            match value {
                                #data_enum_typename::Empty => Some(()),
                                _ => None,
                            }
                        }
                    }
                });
            }
        }

        let push_terminal_body_stream = if terminal_data_used {
            let push_val = if self.is_tokentype_boxed {
                quote! { #module_prefix::parser::allocation::try_box_in(term,allocator)? }
            } else {
                quote! { term }
            };
            quote! {
                Self::#terminal_variant_name(#push_val)
            }
        } else {
            quote! {
                Self::Empty
            }
        };
        let push_empty_body_stream = quote! {
            Self::Empty
        };

        let tag_type = if variant_names_in_order.len() <= u8::MAX as usize {
            quote!(u8)
        } else {
            quote!(u32)
        };
        let (run_methods, cycles) = if tracked {
            Default::default()
        } else {
            self.reduction_cycles(
                &variant_names_for_nonterm,
                &direct_terms,
                &appended,
                &terminal_lists,
            )
            .unwrap_or_default()
        };
        // A full batch driver has unambiguous incoming tags. Limit
        // extra inline storage to six columns of at most 128 payload
        // bytes each (256 bytes for terminals) plus bookkeeping.
        let batch_tags = implicit.as_deref().filter(|_| !cycles.is_empty());
        let mut columns_left = 6usize;
        // Empty productions can create a live list or option before
        // seeing its first element. Keep ordinary unbounded expression
        // stacks on Vec: they pay the extra checks on every operator.
        let mut empty_kinds = std::collections::BTreeSet::new();
        if batch_tags.is_some() {
            for (nt, name) in self.nonterminals.iter().zip(&variant_names_for_nonterm) {
                if nt.rules.iter().any(|rule| rule.tokens.is_empty()) {
                    empty_kinds.insert(name.to_string());
                }
            }
        }
        let mut fields = TokenStream::new();
        let mut init_fields = TokenStream::new();
        let mut snapshot_arms = TokenStream::new();
        let mut offsets = TokenStream::new();
        let mut field_params = Vec::new();
        let mut field_types = Vec::new();
        let mut stores = TokenStream::new();
        let mut takes = TokenStream::new();
        let inline_prefix = counted.is_some_and(counted::Plan::inline_prefix);
        let data_enum_definition = {
            let mut variants = TokenStream::new();
            let mut debug_arms = TokenStream::new();
            let data_storage_enum_typename = format_ident!("__RustyLRData");
            let mut data_storage_generic_params = Vec::with_capacity(variant_names_in_order.len());
            let mut data_storage_type_args = Vec::with_capacity(variant_names_in_order.len());
            // Even grammars with no lists or boxed values carry the allocator
            // type in their storage. The marker has no inhabited variant.
            data_storage_generic_params.push(format_ident!("__RustyLRAllocator"));
            data_storage_type_args.push(quote!(__RustyLRAllocator));
            variants.extend(quote! {
                __Allocator(::core::convert::Infallible, ::core::marker::PhantomData<__RustyLRAllocator>),
            });
            debug_arms.extend(quote!(Self::__Allocator(never,_)=>match *never {},));
            if inline_prefix {
                // This value is private to the counter below the lower bound.
                // Its storage fits in the space needed by the completed Vec.
                variants.extend(quote!(__Prefix([#token_typename;3]),));
                debug_arms.extend(quote!(Self::__Prefix(..)=>f.write_str("__Prefix"),));
            }
            for (idx, (variant_name, typename, boxed)) in variant_names_in_order.iter().enumerate()
            {
                let storage_type_param = format_ident!("__RustyLRData{}", idx);
                let storage_type_arg = if *boxed {
                    quote! { #module_prefix::__prelude::Box<#typename,__RustyLRAllocator> }
                } else {
                    quote! { #typename }
                };

                variants.extend(quote! {
                    #variant_name(#storage_type_param),
                });
                debug_arms.extend(quote! {
                    Self::#variant_name(..) => f.write_str(stringify!(#variant_name)),
                });
                data_storage_generic_params.push(storage_type_param.clone());
                if split {
                    let tag = syn::Index::from(idx + 1);
                    let offset = format_ident!("__column_{}", idx);
                    offsets.extend(quote!(let mut #offset=0usize;));
                    let prefix = quote!(#module_prefix::parser::allocation);
                    let value = if *boxed {
                        quote!(__item)
                    } else {
                        quote!(__value)
                    };
                    let mut element = match syn::parse2::<syn::Type>(typename.clone()) {
                        Ok(ty) => clone_payload(&prefix, &ty, value),
                        Err(_) => quote!((&#prefix::Leaf(#value)).copy_value()?),
                    };
                    if *boxed {
                        element = quote!(#prefix::copy_box(__value,|__item|Ok(#element))?);
                    }
                    snapshot_arms.extend(quote!(#tag=>{
                        let __value=&self.#variant_name[#offset];
                        #offset+=1;
                        #data_enum_typename::#variant_name(#element)
                    },));
                    // Cap additional inline storage at 16 small fields.
                    // Generic parameters cannot occur in const expressions.
                    // Size is a heuristic only. The liveness bound is unchanged.
                    let global_ty = global_layout_type(storage_type_arg.clone(), module_prefix);
                    let field = if idx < 16
                        && *variant_name != terminal_variant_name
                        && self.singleton_payload(variant_name, &variant_names_for_nonterm)
                    {
                        quote! {<#module_prefix::parser::semantic_value::Slot<{
                            ::core::mem::size_of::<#global_ty>()<=128
                        }> as #module_prefix::parser::semantic_value::PayloadStorage<#storage_type_arg,__RustyLRAllocator>>::Stack}
                    } else if let Some(tags) = batch_tags.filter(|_| columns_left > 0) {
                        // A proven bound permits ArrayVec without a spill
                        // path. Otherwise the capacity is only a heuristic.
                        let storage = if let Some(n) =
                            self.short_payload_bound(tags, (idx + 1) as u16)
                        {
                            Some(quote!(PayloadStorage<#storage_type_arg,__RustyLRAllocator,#n>))
                        } else if *variant_name == terminal_variant_name {
                            // Allow for outer bindings as well as operands
                            // in a nested call before spilling older values.
                            Some(
                                quote!(RecursiveStorage<#storage_type_arg,__RustyLRAllocator,4usize>),
                            )
                        } else if empty_kinds.contains(&variant_name.to_string()) {
                            Some(
                                quote!(RecursiveStorage<#storage_type_arg,__RustyLRAllocator,2usize>),
                            )
                        } else {
                            None
                        };
                        if let Some(storage) = storage {
                            columns_left -= 1;
                            quote! {<#module_prefix::parser::semantic_value::Slot<{
                                ::core::mem::size_of::<#global_ty>()<=64
                            }> as #module_prefix::parser::semantic_value::#storage>::Stack}
                        } else {
                            quote!(Vec<#storage_type_arg,__RustyLRAllocator>)
                        }
                    } else {
                        quote!(Vec<#storage_type_arg,__RustyLRAllocator>)
                    };
                    fields.extend(quote! {#variant_name:#storage_type_param,});
                    init_fields.extend(quote! {#variant_name:#module_prefix::parser::semantic_value::Column::empty_in(allocator),});
                    field_types.push(field);
                    field_params.push(storage_type_param);
                    stores.extend(quote! { #data_enum_typename::#variant_name(x)=>{
                        self.#variant_name.push_value(x)?;#tag
                    },});
                    takes.extend(quote! {#tag=>#data_enum_typename::#variant_name(self.#variant_name.pop().unwrap()),});
                }
                data_storage_type_args.push(storage_type_arg);
            }
            variants.extend(quote! {
                Empty,
            });
            debug_arms.extend(quote! {
                Self::Empty => f.write_str("Empty"),
            });

            let data_storage_generic_params = if data_storage_generic_params.is_empty() {
                quote! {}
            } else {
                quote! { <#(#data_storage_generic_params),*> }
            };
            let data_storage_type_args = if data_storage_type_args.is_empty() {
                quote! {}
            } else {
                quote! { <#(#data_storage_type_args),*> }
            };

            quote! {
                /// enum for each non-terminal and terminal symbol, that actually hold data
                #[rustfmt::skip]
                #[allow(unused_braces, unused_parens, non_snake_case, non_camel_case_types)]
                #[doc(hidden)]
                #[derive(Clone)]
                pub enum #data_storage_enum_typename #data_storage_generic_params {
                    #variants
                }

                #[doc(hidden)]
                pub type __Data<__RustyLRAllocator> = #data_storage_enum_typename #data_storage_type_args;
                pub type Data = __Data<#module_prefix::__prelude::Global>;

                impl #generics ::core::fmt::Debug for #data_enum_typename {
                    fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
                        match self {
                            #debug_arms
                        }
                    }
                }
            }
        };

        // Collect rules referenced by folded pure pattern transitions.
        let mut fold_init_rules = std::collections::BTreeSet::new();
        let mut fold_append_rules = std::collections::BTreeSet::new();
        for state in &self.states {
            for target in state.shift_goto_map_term.iter().map(|(_, t)| t) {
                match target.fold {
                    rusty_lr_core::parser::table::FoldAction::Init { rule } => {
                        fold_init_rules.insert(rule as usize);
                    }
                    rusty_lr_core::parser::table::FoldAction::AppendLoop { rule, .. } => {
                        fold_append_rules.insert(rule as usize);
                    }
                    rusty_lr_core::parser::table::FoldAction::None
                    | rusty_lr_core::parser::table::FoldAction::InitEmpty { .. }
                    | rusty_lr_core::parser::table::FoldAction::AppendEmptyLoop { .. } => {}
                }
            }
        }

        let planned_fold_method = if planned_folds.is_empty() {
            TokenStream::new()
        } else {
            use rusty_lr_core::parser::table::FoldAction;
            let arms = planned_folds.into_iter().map(|fold| {
                let index = fold.rule().unwrap() as usize;
                match fold {
                    FoldAction::Init { .. } => { fold_init_rules.insert(index); }
                    FoldAction::AppendLoop { .. } => { fold_append_rules.insert(index); }
                    _ => {}
                }
                let packed = fold.to_packed();
                quote! { #index => #module_prefix::parser::table::FoldAction::from_packed(#packed), }
            });
            quote! {
                const HAS_LIST_FOLDS: bool = true;

                #[inline(always)]
                fn planned_list_fold(rule_index: usize) -> #module_prefix::parser::table::FoldAction {
                    match rule_index {
                        #(#arms)*
                        _ => #module_prefix::parser::table::FoldAction::None,
                    }
                }
            }
        };

        let fold_init_method = if fold_init_rules.is_empty() {
            TokenStream::new()
        } else {
            let mut arms = TokenStream::new();
            for rule_index in fold_init_rules {
                let (nonterm_idx, local_rule_id) = self.rule_id_to_indices(rule_index).unwrap();
                let nonterm = &self.nonterminals[nonterm_idx];
                let rule = &nonterm.rules[local_rule_id];
                let lhs_variant = &variant_names_for_nonterm[nonterm_idx];
                let elem_symbol = rule.tokens[0].symbol;
                let elem_variant = token_to_variant_name(elem_symbol);
                let elem_is_boxed = match elem_symbol {
                    Symbol::Terminal(_) => self.is_tokentype_boxed,
                    Symbol::NonTerminal(nt) => self.nonterminals[nt].ruletype_boxed,
                };
                let elem_extracted = if elem_is_boxed {
                    quote! { *val }
                } else {
                    quote! { val }
                };
                let res_expr = match &rule.reduce_action {
                    Some(crate::nonterminal_info::ReduceAction::VecInit(0)) => {
                        if let Some(acc) = lists.storage.get(&nonterm_idx) {
                            acc.append(acc.seed.clone(), quote!(__elem))
                        } else {
                            init_list(quote!(__elem))
                        }
                    }
                    Some(crate::nonterminal_info::ReduceAction::OptionSome(0)) => {
                        quote! { Some(__elem) }
                    }
                    _ => unreachable!("unexpected fold_init reduce action"),
                };
                let lhs_val = if nonterm.ruletype_boxed {
                    quote! { #module_prefix::parser::allocation::try_box_in(__res,__rustylr_allocator)? }
                } else {
                    quote! { __res }
                };
                arms.extend(quote! {
                    #rule_index => {
                        let slot = data_stack.last_mut().unwrap();
                        let __elem = match ::core::mem::replace(slot, Self::Empty) {
                            Self::#elem_variant(val) => #elem_extracted,
                            _ => unreachable!(),
                        };
                        let __res = #res_expr;
                        *slot = Self::#lhs_variant(#lhs_val);
                    }
                });
            }
            quote! {
                #[inline]
                fn fold_init(data_stack: &mut Vec<Self,__RustyLRAllocator>, rule_index: usize) -> #module_prefix::parser::allocation::AllocResult<()> {
                    let __rustylr_allocator=*data_stack.allocator();
                    match rule_index {
                        #arms
                        _ => unreachable!("Invalid fold_init rule: {}", rule_index),
                    }
                    Ok(())
                }
            }
        };

        let mut direct_appends = std::collections::BTreeMap::new();
        let mut run_appends = std::collections::BTreeMap::new();
        let fold_append_method = if fold_append_rules.is_empty() {
            TokenStream::new()
        } else {
            let mut arms = TokenStream::new();
            for rule_index in fold_append_rules {
                let (nonterm_idx, local_rule_id) = self.rule_id_to_indices(rule_index).unwrap();
                let nonterm = &self.nonterminals[nonterm_idx];
                let rule = &nonterm.rules[local_rule_id];
                let lhs_variant = &variant_names_for_nonterm[nonterm_idx];
                let elem_idx = match &rule.reduce_action {
                    Some(crate::nonterminal_info::ReduceAction::VecPush {
                        vec_idx: 0,
                        elem_idx,
                    }) => *elem_idx,
                    _ => unreachable!("unexpected fold_append reduce action"),
                };
                let elem_symbol = rule.tokens[elem_idx].symbol;
                let elem_variant = token_to_variant_name(elem_symbol);
                let elem_is_boxed = match elem_symbol {
                    Symbol::Terminal(_) => self.is_tokentype_boxed,
                    Symbol::NonTerminal(nt) => self.nonterminals[nt].ruletype_boxed,
                };
                let elem_extracted = if elem_is_boxed {
                    quote! { *val }
                } else {
                    quote! { val }
                };
                let append = if let Some(acc) = lists.storage.get(&nonterm_idx) {
                    acc.update(quote!(__vec), quote!(__elem))
                } else {
                    quote!(__vec.push_value(__elem)?)
                };
                // Batch only generated list updates. Replay the same push
                // or accumulator update, preserving order and Vec growth.
                if (self.is_u8 || self.is_char)
                    && matches!(elem_symbol, Symbol::Terminal(_))
                    && !elem_is_boxed
                    && !nonterm.ruletype_boxed
                {
                    run_appends.insert(
                        rule_index,
                        quote! {
                            match values.last_mut().unwrap() {
                                Self::#lhs_variant(__vec) => {
                                    for __elem in __iter { #append }
                                }
                                _ => unreachable!(),
                            }
                        },
                    );
                }
                // A terminal append already owns the element. Avoid
                // pushing an enum just to destructure it immediately.
                if (self.optimization == crate::Optimization::Speed
                    || (!self.is_char && !self.is_u8)
                    || run_appends.contains_key(&rule_index))
                    && matches!(elem_symbol, Symbol::Terminal(_))
                    && !elem_is_boxed
                {
                    direct_appends.insert(
                        rule_index,
                        quote! {
                            let __elem=t;
                            match values.last_mut().unwrap(){
                                Self::#lhs_variant(__vec)=>#append,
                                _=>unreachable!(),
                            }
                        },
                    );
                }
                arms.extend(quote! {
                    #rule_index => {
                        let __elem = match data_stack.pop().unwrap() {
                            Self::#elem_variant(val) => #elem_extracted,
                            _ => unreachable!(),
                        };
                        if pop_extra > 0 {
                            let new_len = data_stack.len() - pop_extra;
                            data_stack.truncate(new_len);
                        }
                        match data_stack.last_mut().unwrap() {
                            Self::#lhs_variant(__vec) => #append,
                            _ => unreachable!(),
                        }
                    }
                });
            }
            quote! {
                #[inline]
                fn fold_append(data_stack: &mut Vec<Self,__RustyLRAllocator>, rule_index: usize, pop_extra: usize) -> #module_prefix::parser::allocation::AllocResult<()> {
                    let __rustylr_allocator=*data_stack.allocator();
                    match rule_index {
                        #arms
                        _ => unreachable!("Invalid fold_append rule: {}", rule_index),
                    }
                    Ok(())
                }
            }
        };

        // Make the dispatcher available to the downstream parser loop.
        // Let the compiler decide whether a large match is worth duplicating.
        let byte_runs = self.emit_byte_runs(&run_appends);
        let compiled_batch = if let Some(plan) = counted {
            plan.driver(
                &self.terminal_lut(),
                module_prefix,
                &variant_names_for_nonterm,
                &terminal_variant_name,
            )
        } else {
            self.emit_compiled_batch(&direct_appends, &count_appends, !byte_runs.is_empty())
        };
        let spare = (!compiled_batch.is_empty()).then(|| {
            quote! {
                #module_prefix::__rusty_lr_spare_stack!(
                    Data, <Parser as #module_prefix::parser::Parser>::StateIndex
                );
            }
        });
        let inline_dispatch = if !compiled_batch.is_empty()
            || (self.optimize
                && self.states.len() <= 64
                && super::input::is_integer_range(&self.location_typename))
            || ((self.optimization == crate::Optimization::Speed)
                && (self.error_used || self.states.len() > 256))
        {
            Some(quote!(#[inline(always)]))
        } else {
            self.optimize.then(|| quote!(#[inline]))
        };
        if split {
            let labels = variant_names_in_order.iter().map(|(name, _, _)| name);
            let (tag_field, helpers, access) = if let Some(kinds) = implicit {
                // Only the surviving stack needs dynamic reconstruction.
                // No folded terminal shift may call load_rhs in this mode.
                (
                    quote! {},
                    quote! {
                        #[inline(always)]
                        fn __tag<I:#module_prefix::parser::table::Index>(&self,states:&[I],i:usize)->usize {
                            let kinds:&[u16]=&[#(#kinds),*];
                            let state=states[i].into_usize();
                            let kind=kinds[state];
                            if kind>255 && i>0 && states[i-1].into_usize()==state {
                                ((kind>>8)-1) as usize
                            }else{(kind&255) as usize}
                        }
                    },
                    quote! {
                        fn take(&mut self)->Option<#data_enum_typename>{
                            unreachable!("implicit payloads require the state stack")
                        }
                        fn restore<I:#module_prefix::parser::table::Index>(&mut self,states:&[I],values:&mut Vec<#data_enum_typename,__RustyLRAllocator>)->#module_prefix::parser::allocation::AllocResult<()>{
                            values.try_reserve(states.len())?;
                            for i in (0..states.len()).rev(){
                                let tag=self.__tag(states,i);
                                values.push(match tag{#takes 0=>#data_enum_typename::Empty,_=>unreachable!()});
                            }
                            values.reverse();Ok(())
                        }
                    },
                )
            } else {
                (
                    quote!(tags:Vec<#tag_type,__RustyLRAllocator>,),
                    quote! {
                        fn __tag<I:#module_prefix::parser::table::Index>(&self,_states:&[I],i:usize)->usize {
                            self.tags[i] as usize
                        }
                        fn len(&self)->usize{self.tags.len()}
                        #[inline(always)]
                        fn truncate(&mut self,n:usize){
                            while self.len()>n {
                                if self.tags.last()==Some(&0){self.tags.pop();}else{self.discard();}
                            }
                        }
                        // Keep enum drop glue out of punctuation pops.
                        #[inline(never)]
                        fn discard(&mut self){#module_prefix::parser::semantic_value::PayloadStack::take(self);}
                    },
                    quote! {
                        fn reserve_tags(&mut self)->#module_prefix::parser::allocation::AllocResult<()>{self.tags.try_reserve(32)?;Ok(())}
                        #[inline(always)]
                        fn take(&mut self)->Option<#data_enum_typename>{
                            Some(match self.tags.pop()? {#takes 0=>#data_enum_typename::Empty,_=>unreachable!()})
                        }
                    },
                )
            };
            let init_tags = tracked.then(|| quote!(tags:Vec::new_in(allocator),));
            let record = if tracked {
                quote!(self.tags.push_value(tag)?;)
            } else {
                quote!(let _=tag;)
            };
            let record_terminal = tracked.then(|| quote!(self.tags.push_value(1)?;));
            let record_empty = tracked.then(|| quote!(self.tags.push_value(0)?;));
            let shift = if terminal_data_used {
                let value = if self.is_tokentype_boxed {
                    quote!(#module_prefix::parser::allocation::try_box_in(term,allocator)?)
                } else {
                    quote!(term)
                };
                quote! {
                    // The terminal is always the first nonempty variant.
                    if push {
                        self.#terminal_variant_name.push_value(#value)?;
                        #record_terminal
                    }else {#record_empty}
                }
            } else {
                quote!(let _=(term,push);#record_empty)
            };
            stream.extend(quote!{
                // Derive Clone conditionally on the concrete field types.
                // Generating a parser alone must not require cloneable values.
                #[allow(non_snake_case)]
                #[doc(hidden)]
                #[derive(Clone)]
                pub struct __Columns<__RustyLRAllocator:#module_prefix::__prelude::Allocator,#(#field_params),*>{allocator:__RustyLRAllocator,#tag_field #fields}
                #[doc(hidden)]
                pub type __Payloads<__RustyLRAllocator> = __Columns<__RustyLRAllocator,#(#field_types),*>;
                impl #generics __Payloads<__RustyLRAllocator> {
                    #[inline(always)]
                    fn push_value(&mut self,value:#data_enum_typename)->#module_prefix::parser::allocation::AllocResult<()>{
                        let tag=match value {#stores #data_enum_typename::Empty=>0,#data_enum_typename::__Allocator(never,_)=>match never {}};
                        #record
                        Ok(())
                    }
                    #helpers
                }
                impl #generics #module_prefix::parser::semantic_value::PayloadStack<#data_enum_typename> for __Payloads<__RustyLRAllocator> {
                    fn snapshot<I:#module_prefix::parser::table::Index>(&self,states:&[I],dst:&mut Vec<#data_enum_typename,__RustyLRAllocator>)->#module_prefix::parser::allocation::AllocResult<()>{
                        #[allow(unused_imports)] use #module_prefix::parser::allocation::Ordinary as _;
                        #offsets
                        dst.try_reserve(states.len())?;
                        for i in 0..states.len(){
                            let value=match self.__tag(states,i){0=>#data_enum_typename::Empty,#snapshot_arms _=>unreachable!()};
                            dst.push(value);
                        }
                        Ok(())
                    }
                    fn debug_name<I:#module_prefix::parser::table::Index>(&self,states:&[I],i:usize)->&'static str{
                        ["Empty",#(stringify!(#labels)),*][self.__tag(states,i)]
                    }
                    #[inline(always)]
                    fn store(&mut self,v:#data_enum_typename)->#module_prefix::parser::allocation::AllocResult<()>{self.push_value(v)}
                    fn new_in(allocator:__RustyLRAllocator)->Self{Self{allocator,#init_tags #init_fields}}
                    #[inline(always)]
                    fn shift(&mut self,term:#token_typename,push:bool,allocator:__RustyLRAllocator)->#module_prefix::parser::allocation::AllocResult<()>{#shift Ok(())}
                    #access
                    #cycles
                    #[inline(always)]
                    fn reduce(&mut self,loc:&mut Vec<#location_typename,__RustyLRAllocator>,push:bool,id:usize,l:&#location_typename)->Result<(),#module_prefix::parser::Failure<#reduce_error_typename>>{
                        #data_enum_typename::__dispatch(self,loc,push,id,l)
                    }
                }
                #[allow(unused_braces,unused_parens,unused_variables,unused_mut,non_snake_case,unreachable_patterns)]
                impl #generics #data_enum_typename {
                    #run_methods
                    #fn_reduce_for_each_rule_stream
                    #[inline(always)]
                    fn __dispatch(data_stack:&mut __Payloads<__RustyLRAllocator>, location_stack:&mut Vec<#location_typename,__RustyLRAllocator>,push_data:bool,rule_index:usize,location0:&#location_typename)->Result<(),#module_prefix::parser::Failure<#reduce_error_typename>>{
                        match rule_index {#reduce_action_case_streams _=>unreachable!()}
                    }
                }
            });
            return;
        }
        let typed_stack = (self.use_payload_stack() && self.optimize).then(|| {
            quote! {
                const TYPED_STACK:bool=true;
                #[inline(always)]
                fn payloads(allocator:Self::Allocator)->impl #module_prefix::parser::semantic_value::PayloadStack<Self> {
                    <__Payloads<__RustyLRAllocator> as #module_prefix::parser::semantic_value::PayloadStack<Self>>::new_in(allocator)
                }
            }
        });
        let allocation = quote!(#module_prefix::parser::allocation);
        let copy_prefix = inline_prefix.then(|| quote!(Self::__Prefix(xs)=>Self::__Prefix(*xs),));
        let copies = variant_names_in_order.iter().map(|(variant, ty, boxed)| {
            let v = if *boxed {
                quote!(__item)
            } else {
                quote!(__value)
            };
            let mut expr = match syn::parse2::<syn::Type>(ty.clone()) {
                Ok(t) => clone_payload(&allocation, &t, v),
                Err(_) => quote!((&#allocation::Leaf(#v)).copy_value()?),
            };
            if *boxed {
                expr = quote!(#allocation::copy_box(__value,|__item|Ok(#expr))?);
            }
            quote!(Self::#variant(__value)=>Self::#variant(#expr),)
        });
        let merge_methods = self.emit_merges(&variant_names_for_nonterm);
        stream.extend(quote! {

        #data_enum_definition

        #start_extracter_impls

        #[rustfmt::skip]
        #[allow(unused_braces, unused_parens, unused_variables, non_snake_case, unused_mut, dead_code, unreachable_patterns)]
        impl #generics #data_enum_typename {
            #fn_reduce_for_each_rule_stream
        }


        #[rustfmt::skip]
        #[allow(unused_braces, unused_parens, non_snake_case, non_camel_case_types, unused_variables)]
        impl #generics #module_prefix::parser::semantic_value::SemanticValue for #data_enum_typename {
            type Allocator=__RustyLRAllocator;
            #[inline]
            fn copy_branch(&self,_:fn(&Self)->Self)->#allocation::AllocResult<Self>{
                #[allow(unused_imports)]
                use #allocation::Ordinary as _;
                Ok(match self {#(#copies)* #copy_prefix Self::Empty=>Self::Empty, Self::__Allocator(never,_)=>match *never {}})
            }
            type Term = #token_typename;
            type NonTerm = #nonterminals_enum_name;
            type ReduceActionError = #reduce_error_typename;
            #typed_stack
            #spare
            #byte_runs
            #compiled_batch
            #merge_methods
            type Location = #location_typename;
            const ELIDE_NOOP_LOCATION_STACK: bool = <#location_typename as #module_prefix::Location>::IS_NOOP;
            const MOVE_UNIT_LOCATION: bool = true;
            const HAS_SHARED_REDUCTIONS: bool = #has_shared_reductions;

            fn new_empty() -> Self {
                #push_empty_body_stream
            }
            fn new_terminal(term: Self::Term,allocator:Self::Allocator) -> #module_prefix::parser::allocation::AllocResult<Self> {
                Ok(#push_terminal_body_stream)
            }

            #inline_dispatch
            fn reduce_action(
                data_stack: &mut Vec<Self,__RustyLRAllocator>,
                location_stack: &mut Vec<#location_typename,__RustyLRAllocator>,
                push_data: bool,
                rule_index: usize,
                location0: &Self::Location,
            ) -> Result<(),#module_prefix::parser::Failure<Self::ReduceActionError>> {
                match rule_index {
                    #reduce_action_case_streams
                    _ => {
                        unreachable!( "Invalid Rule: {}", rule_index );
                    }
                }
            }

            #planned_fold_method
            #fold_init_method
            #fold_append_method
        }

        });
        stream.extend(self.emit_value_sizes(
            &variant_names_in_order,
            &variant_names_for_nonterm,
            &terminal_variant_name,
        ));
    }

    pub fn emit_compiletime(&self) -> TokenStream {
        let stream = self.emit_code();
        #[cfg(all(test, feature = "verification-tests"))]
        self.verify_emission()
            .unwrap_or_else(|e| panic!("emission validation failed: {e}"));
        stream
    }

    // Fixtures with hand-edited states or artificial terminal classes have
    // no valid translation history. Check the encoder on its own input.
    #[cfg(test)]
    pub(super) fn emit_fixture(&self) -> TokenStream {
        let stream = self.emit_code();
        #[cfg(feature = "verification-tests")]
        if !self.states.is_empty() {
            self.verify_fixture();
        }
        stream
    }

    fn emit_code(&self) -> TokenStream {
        let mut stream = TokenStream::new();
        // Repetition types also appear in synthesized productions. A glob lets
        // explicit imports in the grammar take precedence over the prelude.
        let module_prefix = &self.module_prefix;
        stream.extend(quote! {
            #[allow(unused_imports)]
            use #module_prefix::__prelude::*;
        });
        self.emit_type_aliases(&mut stream);
        self.emit_termclass_enum(&mut stream);
        self.emit_nonterm_enum(&mut stream);
        let counted = self.counted_plan();
        self.emit_data_stack(&mut stream, counted.as_ref());
        #[cfg(feature = "verification")]
        self.clear_encoding();
        self.emit_parser(&mut stream, counted.as_ref());
        stream
    }
}
/// Copy container shapes introduced by patterns and box modifiers.
/// User-defined leaves retain their normal Clone contract unless they
/// explicitly provide a fallible branch copy.
fn clone_payload(prefix: &TokenStream, ty: &syn::Type, value: TokenStream) -> TokenStream {
    match ty {
        syn::Type::Path(t) if t.qself.is_none() => {
            let seg = t.path.segments.last().unwrap();
            if let syn::PathArguments::AngleBracketed(args) = &seg.arguments {
                if let Some(syn::GenericArgument::Type(item)) = args.args.first() {
                    let elem = clone_payload(prefix, item, quote!(__item));
                    if seg.ident == "Vec" {
                        return quote!(#prefix::copy_list(#value,|__item|Ok(#elem))?);
                    }
                    if seg.ident == "Box" {
                        return quote!(#prefix::copy_box(#value,|__item|Ok(#elem))?);
                    }
                    if seg.ident == "Option" {
                        return quote!(match #value {Some(__item)=>Some(#elem),None=>None});
                    }
                }
            }
        }
        syn::Type::Tuple(t) => {
            let fields = t.elems.iter().enumerate().map(|(i, t)| {
                let i = syn::Index::from(i);
                clone_payload(prefix, t, quote!(&(#value).#i))
            });
            return quote!((#(#fields,)*));
        }
        _ => {}
    }
    quote!((&#prefix::Leaf(#value)).copy_value()?)
}

// Only replace the reserved allocator parameter, never a user type alias.
fn global_layout_type(stream: TokenStream, module: &TokenStream) -> TokenStream {
    use proc_macro2::{Group, TokenTree};
    let mut out = TokenStream::new();
    for tt in stream {
        match tt {
            TokenTree::Ident(id) if id == "__RustyLRAllocator" => {
                out.extend(quote!(#module::__prelude::Global))
            }
            TokenTree::Group(g) => {
                let mut next = Group::new(g.delimiter(), global_layout_type(g.stream(), module));
                next.set_span(g.span());
                out.extend([TokenTree::Group(next)]);
            }
            t => out.extend([t]),
        }
    }
    out
}
