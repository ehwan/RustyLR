//! Replay structural inference only after the two inference phases stall.

use super::*;
use crate::grammar::{DiagnosticLabel, DiagnosticLevel, RenderedDiagnostic};

enum Evidence {
    Known(TokenStream),
    Literal(expression::LiteralKind),
    Never,
    None,
    Dependency(usize),
    Valueless,
    Limit,
    Opaque,
    Unknown,
}

impl Grammar {
    #[cold]
    pub(super) fn inference_failure(
        &self,
        unresolved: &HashSet<String>,
        resolved: &HashMap<String, Option<TokenStream>>,
    ) -> RenderedDiagnostic {
        // A helper can contain the same placeholder as the user declaration.
        // Start in declaration order and follow only values used by the result.
        let mut index = self
            .nonterminals
            .iter()
            .position(|nt| {
                !nt.is_auto_generated()
                    && nt
                        .ruletype
                        .as_ref()
                        .is_some_and(|ty| unresolved.contains(&ty.to_string()))
            })
            // A hand-written type may also use the reserved placeholder prefix.
            .or_else(|| {
                self.nonterminals.iter().position(|nt| {
                    get_placeholder_name(&nt.ruletype)
                        .is_some_and(|name| unresolved.contains(&name))
                })
            })
            .expect("unresolved names were collected from nonterminal types");
        let mut path = Vec::new();
        let mut labels = Vec::new();
        let mut helps = Vec::new();
        let reason = loop {
            let nt = &self.nonterminals[index];
            path.push(index);
            let mut alternatives: Vec<_> = nt
                .rules
                .iter()
                .map(|rule| self.evidence(rule, resolved, None))
                .collect();
            // Replay direct recurrences with the same starting
            // type as inference. A tuple returned by the recursive step,
            // for example, is a mismatch rather than a missing seed.
            if let Some(seed) = alternatives
                .iter()
                .find_map(|(_, evidence)| match evidence {
                    Evidence::Known(ty) => Some(ty.clone()),
                    _ => None,
                })
            {
                for (rule, entry) in nt.rules.iter().zip(&mut alternatives) {
                    if rule.tokens.len() > 1
                        && matches!(entry.1, Evidence::Dependency(target) if target == index)
                    {
                        *entry = self.evidence(rule, resolved, Some((index, &seed)));
                    }
                }
            }
            let mut known = alternatives
                .iter()
                .filter_map(|(_, evidence)| match evidence {
                    Evidence::Known(ty) => Some(ResultType::Value(ty.clone(), false)),
                    Evidence::Literal(kind) => Some(ResultType::Literal(*kind)),
                    _ => None,
                })
                .peekable();
            let mismatch = known.peek().is_some() && ResultType::common(known.map(Some)).is_none();
            let dependency = alternatives
                .iter()
                .find_map(|(_, evidence)| match evidence {
                    Evidence::Dependency(target) => Some(*target),
                    _ => None,
                });
            // Formatting usually omits a tuple's final comma. Keep the
            // original spelling if formatting would hide the disagreement.
            let mut displays = alternatives
                .iter()
                .filter_map(|(_, evidence)| match evidence {
                    Evidence::Known(ty) => Some(display_type(ty)),
                    _ => None,
                });
            let show_spelling = mismatch
                && displays
                    .next()
                    .is_some_and(|first| displays.all(|ty| ty == first));
            let reason = if mismatch {
                if let Some(help) = self.discard_hint(&nt.rules) {
                    helps.push(help);
                } else {
                    helps.push("Return the same type from each alternative. If only the spelling differs, declare the result type explicitly.".into());
                }
                "the alternatives disagree on the result type"
            } else if alternatives
                .iter()
                .any(|(_, e)| matches!(e, Evidence::Valueless))
            {
                helps.push(
                    "Give the referenced symbol a result type or remove it from the action.".into(),
                );
                "a result uses a symbol that carries no value"
            } else if alternatives
                .iter()
                .any(|(_, e)| matches!(e, Evidence::Limit))
            {
                helps.push(format!(
                    "Declare the result type of `{}` explicitly to bound the expansion.",
                    nt.name
                ));
                "the expression or type exceeds the inference limit"
            } else if alternatives
                .iter()
                .any(|(_, e)| matches!(e, Evidence::Opaque))
            {
                helps.push(format!(
                    "Declare the result type of `{}` explicitly so Rust can check the action.",
                    nt.name
                ));
                "RustyLR cannot infer this Rust expression"
            } else if let Some(next) = dependency {
                // Keep known results along the path and cite the first
                // reference to the dependency we are about to explain.
                let mut cited = false;
                for (i, (location, evidence)) in alternatives.iter().enumerate() {
                    let message = match evidence {
                        Evidence::Dependency(target) if *target == next && !cited => {
                            cited = true;
                            format!(
                                "`{}` needs the result type of `{}`",
                                nt.name, self.nonterminals[next].name
                            )
                        }
                        Evidence::Known(ty) => format!(
                            "`{}` alternative {} returns `{}`",
                            nt.name,
                            i + 1,
                            display_type(ty)
                        ),
                        _ => continue,
                    };
                    labels.push(DiagnosticLabel {
                        location: *location,
                        is_primary: false,
                        message,
                    });
                }
                if let Some(start) = path.iter().position(|&id| id == next) {
                    index = next;
                    let cycle = path[start..]
                        .iter()
                        .chain([&next])
                        .map(|&id| self.nonterminals[id].name.to_string())
                        .collect::<Vec<_>>()
                        .join(" -> ");
                    helps.push(format!(
                        "Declare an explicit result type to break the inference cycle `{cycle}`."
                    ));
                    break "the recursive result types need an explicit starting type";
                }
                index = next;
                continue;
            } else if alternatives
                .iter()
                .any(|(_, e)| matches!(e, Evidence::None))
            {
                helps.push("Declare the result type explicitly or supply the element type with `::core::option::Option::Some(value)`.".into());
                "`None` has no matching typed `Some` alternative"
            } else if alternatives
                .iter()
                .any(|(_, e)| matches!(e, Evidence::Literal(_)))
            {
                helps.push(
                    "Give one literal a numeric suffix or declare the result type explicitly."
                        .into(),
                );
                "unsuffixed numbers need a known numeric type"
            } else if alternatives
                .iter()
                .all(|(_, e)| matches!(e, Evidence::Never))
            {
                helps.push(
                    "Declare the result type explicitly so Rust can check the returns.".into(),
                );
                "every alternative exits the action with `return`"
            } else {
                "an alternative has no known result type"
            };
            for (i, (location, evidence)) in alternatives.into_iter().enumerate() {
                let message = match evidence {
                    Evidence::Known(ty) if show_spelling => {
                        format!("returns `{}`", crate::grammar::emit::type_name(&ty))
                    }
                    Evidence::Known(ty) => format!("returns `{}`", display_type(&ty)),
                    Evidence::Literal(expression::LiteralKind::Integer) => {
                        "uses an unsuffixed integer".into()
                    }
                    Evidence::Literal(expression::LiteralKind::SignedInteger) => {
                        "uses a negated unsuffixed integer".into()
                    }
                    Evidence::Literal(expression::LiteralKind::Float) => {
                        "uses an unsuffixed float".into()
                    }
                    Evidence::Never => "exits the action with `return`".into(),
                    Evidence::None => "returns `None` without specifying its element type".into(),
                    Evidence::Dependency(target) => {
                        format!("depends on `{}`", self.nonterminals[target].name)
                    }
                    Evidence::Valueless => "uses a symbol that carries no value".into(),
                    Evidence::Limit => "requires too many nested or repeated substitutions".into(),
                    Evidence::Unknown => "has no known result type".into(),
                    Evidence::Opaque => {
                        "uses a Rust action whose result RustyLR cannot determine".into()
                    }
                };
                labels.push(DiagnosticLabel {
                    location,
                    is_primary: false,
                    message: format!("alternative {} {message}", i + 1),
                });
            }
            break reason;
        };
        let name = &self.nonterminals[index].name;
        // The lexer stores the parenthesized result type as one group.
        let location = match name.location() {
            Location::Range(_, end)
                if !self.nonterminals[index].is_auto_generated()
                    && self.span_manager.spans.get(end).is_some_and(|span| {
                        span.source_text().is_none_or(|text| text.starts_with('('))
                    }) =>
            {
                Location::Range(end, end + 1)
            }
            loc => loc,
        };
        labels.insert(
            0,
            DiagnosticLabel {
                location,
                is_primary: true,
                message: "result type needed here".into(),
            },
        );
        RenderedDiagnostic {
            level: DiagnosticLevel::Error,
            code: Some("type_inference"),
            title: format!("Cannot infer a common result type for `{name}(_)`: {reason}"),
            labels,
            helps,
            notes: Vec::new(),
            allow_suggestion: None,
            backtrace_notes: Vec::new(),
        }
    }

    fn evidence(
        &self,
        rule: &Rule,
        resolved: &HashMap<String, Option<TokenStream>>,
        assumed: Option<(usize, &TokenStream)>,
    ) -> (Location, Evidence) {
        // The recognizer stops at its first unknown operand. Only bindings
        // it actually requests can introduce a dependency.
        let mut missing = None;
        let mut budget = Budget::new();
        let result = production_type(self, rule, &mut budget, |i| {
            let token = rule.tokens.get(i)?;
            if let Some((target, ty)) = assumed
                && token.symbol == Symbol::NonTerminal(target)
            {
                return Some(ty.clone());
            }
            let Some(ty) = self.value_type(rule, i, resolved) else {
                missing = Some((token.location, Evidence::Valueless));
                return None;
            };
            if let Some(name) = get_placeholder_name(&Some(ty.clone())) {
                if let Some(&target) = self
                    .nonterminals_index
                    .get(name.strip_prefix("__rustylr_placeholder_")?)
                    && !self.nonterminals[target].is_auto_generated()
                    && self.nonterminals[target]
                        .ruletype
                        .as_ref()
                        .is_some_and(|ty| ty.to_string() == name)
                {
                    missing = Some((token.location, Evidence::Dependency(target)));
                } else {
                    missing = Some((token.location, Evidence::Unknown));
                }
                return None;
            }
            Some(ty)
        });
        if let Some(reason) = missing {
            return reason;
        }
        if budget.exhausted() {
            return (self.result_location(rule), Evidence::Limit);
        }
        let evidence = match result {
            Some(ResultType::Value(ty, _)) => Evidence::Known(ty),
            Some(ResultType::None) => Evidence::None,
            Some(ResultType::Never) => Evidence::Never,
            Some(ResultType::Literal(kind)) => Evidence::Literal(kind),
            None if matches!(rule.reduce_action, Some(ReduceAction::Custom(_))) => Evidence::Opaque,
            None => Evidence::Unknown,
        };
        (self.result_location(rule), evidence)
    }

    fn result_location(&self, rule: &Rule) -> Location {
        match &rule.reduce_action {
            Some(ReduceAction::Identity(i)) => rule.tokens[*i].location,
            Some(ReduceAction::Tuple(indices)) => rule.tokens[indices[0]]
                .location
                .merge(&rule.tokens[*indices.last().unwrap()].location),
            _ => {
                // A brace group occupies one span after the patterns and any
                // %prec / %dprec clauses. Macro input may lack source text.
                if let Location::Range(_, end) = rule.location() {
                    for (i, span) in self.span_manager.spans.iter().enumerate().skip(end) {
                        match span.source_text().as_deref() {
                            Some("|" | ";") | None => break,
                            Some(text) if text.starts_with('{') => {
                                return Location::Range(i, i + 1);
                            }
                            _ => continue,
                        }
                    }
                }
                rule.location()
            }
        }
    }

    // Require a bare forwarded symbol and the very same symbol enclosed
    // in paired literal delimiters, with just one delimiter already discarded.
    fn discard_hint(&self, rules: &[Rule]) -> Option<String> {
        let [a, b] = rules else { return None };
        let (pair, bare) = if a.tokens.len() == 3 { (a, b) } else { (b, a) };
        let [left, inner, right] = pair.tokens.as_slice() else {
            return None;
        };
        let [single] = bare.tokens.as_slice() else {
            return None;
        };
        let Some(ReduceAction::Tuple(values)) = &pair.reduce_action else {
            return None;
        };
        if inner.symbol != single.symbol
            || !matches!(bare.reduce_action, Some(ReduceAction::Identity(0)))
        {
            return None;
        }
        let literal = |token: &crate::symbol::MappedSymbol| {
            let Symbol::Terminal(rusty_lr_core::TerminalSymbol::Terminal(id)) = token.symbol else {
                return None;
            };
            let crate::terminal_info::TerminalName::CharRange(first, last) =
                self.terminals[id].name
            else {
                return None;
            };
            (first == last).then_some((first, id))
        };
        let (open, l) = literal(left)?;
        let (close, r) = literal(right)?;
        if !matches!((open, close), ('(', ')') | ('[', ']') | ('{', '}')) {
            return None;
        }
        let delimiter = match values.as_slice() {
            [0, 1] if left.mapto.is_none() => l,
            [1, 2] if right.mapto.is_none() => r,
            _ => return None,
        };
        let delimiter = self.term_pretty_name(delimiter);
        Some(format!(
            "If `{delimiter}` is only punctuation, write `{delimiter}!` to discard its value."
        ))
    }
}

fn display_type(ty: &TokenStream) -> String {
    let mut display = crate::grammar::emit::type_name(ty);
    // Inferred tuples carry a trailing comma even with multiple elements.
    if display.ends_with(",)")
        && let Ok(syn::Type::Tuple(tuple)) = syn::parse2(ty.clone())
        && tuple.elems.len() > 1
    {
        display.remove(display.len() - 2);
    }
    display
}
