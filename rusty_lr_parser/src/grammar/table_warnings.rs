//! Follow source declarations through the comparisons and suppressions
//! made by the final LR builder. Diagnostic sampling is independent.
use rusty_lr_core::hash::HashSet;
use rusty_lr_core::production::Precedence;
use rusty_lr_core::{Symbol, TerminalSymbol};

use super::Grammar;
use crate::error::{ParseError, Warning};
use crate::symbol::MappedSymbol;
use crate::{IdentOrLiteral, Located, Location, utils};

pub(super) struct PrecedenceSource {
    // Declaration of the actual member, including aliases such as %prec op.
    member: Location,
    // A written override has a site distinct from its declaration.
    explicit: Option<Location>,
}

pub(super) struct ConflictException {
    pub diagnostic: Located<String>,
    pub location: Location,
    pub index: usize,
}

impl Grammar {
    fn terminal_level(&self, token: &MappedSymbol) -> Option<Located<usize>> {
        match token.symbol {
            Symbol::Terminal(TerminalSymbol::Terminal(t)) => self.terminals[t].precedence,
            Symbol::Terminal(TerminalSymbol::Error) => self
                .precedence_levels
                .get(&IdentOrLiteral::Ident(Located::new(
                    utils::ERROR_NAME.to_owned(),
                    Location::CallSite,
                )))
                .copied(),
            _ => None,
        }
    }

    pub(super) fn production_precedence(
        &mut self,
        tokens: &[MappedSymbol],
        explicit: Option<&IdentOrLiteral>,
        separator: Location,
    ) -> Result<Option<Located<Precedence>>, ParseError> {
        let (level, location) = if let Some(prec) = explicit {
            // A name bound by this alternative takes priority over a level name.
            let bound = match prec {
                IdentOrLiteral::Ident(name) => {
                    tokens.iter().find(|t| t.mapto.as_ref() == Some(name))
                }
                _ => None,
            };
            if let Some(t) = bound {
                let level = self
                    .terminal_level(t)
                    .ok_or_else(|| ParseError::PrecedenceNotDefined(prec.clone()))?;
                (level, t.location)
            } else {
                let level = *self
                    .precedence_levels
                    .get(prec)
                    .ok_or_else(|| ParseError::PrecedenceNotDefined(prec.clone()))?;
                (level, level.location())
            }
        } else if let Some(pair) = tokens
            .iter()
            .rev()
            .find_map(|t| self.terminal_level(t).map(|level| (level, t.location)))
        {
            pair
        } else {
            return Ok(None);
        };
        self.precedence_sources.insert(
            separator,
            PrecedenceSource {
                member: level.location(),
                explicit: explicit.map(IdentOrLiteral::location),
            },
        );
        Ok(Some(Located::new(
            Precedence::Fixed(level.into_value()),
            location,
        )))
    }

    pub(super) fn warn_table_usage(&mut self) {
        // Rebuilding to inspect a state must not duplicate warnings.
        self.warnings.retain(|w| {
            !matches!(
                w,
                Warning::UnusedPrecedence { .. }
                    | Warning::UnusedPrecedenceSymbol { .. }
                    | Warning::UnusedAssociativity { .. }
                    | Warning::UnusedPrecOverride { .. }
                    | Warning::UnusedConflictAllow { .. }
            )
        });
        let Some(usage) = self.builder.diagnostic_usage.as_deref() else {
            return;
        };
        for exception in &self.conflict_exceptions {
            let name = exception.diagnostic.value();
            let Some(scope @ Some(_)) = self
                .allowed_diagnostics
                .get(name)
                .and_then(|scopes| scopes.get(exception.index))
            else {
                continue;
            };
            let matched = if name == "shift_reduce_conflict" {
                &usage.suppressed_shifts
            } else {
                &usage.suppressed_reductions
            };
            if !matched
                .iter()
                .any(|term| self.is_symbol_allowed(term, std::slice::from_ref(scope)))
            {
                self.warnings.push(Warning::UnusedConflictAllow {
                    diagnostic: exception.diagnostic.clone(),
                    location: exception.location,
                });
            }
        }
        let levels = &usage.compared_levels;
        if self.precedence_levels.is_empty() {
            return;
        }
        let mut members = HashSet::default();
        // A shifted class represents all of its input terminals.
        for term in &usage.compared_shifts {
            match term {
                TerminalSymbol::Terminal(class) => {
                    for &t in &self.terminal_classes[*class].terminals {
                        if let Some(decl) = self.terminals[t].precedence {
                            members.insert(decl.location());
                        }
                    }
                }
                TerminalSymbol::Error => {
                    for symbol in self.precedence_levels.keys() {
                        if matches!(symbol, IdentOrLiteral::Ident(id) if id.value() == utils::ERROR_NAME)
                        {
                            members.insert(symbol.location());
                        }
                    }
                }
                _ => {}
            }
        }
        // Multiple variants of an expanded production share one separator.
        // One comparison is sufficient to mark the source override as used.
        let mut surviving = HashSet::default();
        let mut compared = HashSet::default();
        let mut overrides = Vec::new();
        for (id, (owner, rule)) in self
            .nonterminals
            .iter()
            .flat_map(|nt| nt.rules.iter().map(move |r| (&nt.name, r)))
            .enumerate()
        {
            let site = rule.separator_location;
            let Some(source) = self.precedence_sources.get(&site) else {
                continue;
            };
            if surviving.insert(site)
                && let Some(loc) = source.explicit
            {
                overrides.push((owner, site, loc, source.member));
            }
            if usage.compared_reductions.contains(&id) {
                compared.insert(site);
                members.insert(source.member);
            }
        }
        // An eliminated alternative may share the surviving reduction of
        // a merged terminal class. Its absence alone proves neither use
        // nor redundancy. Avoid using this uncertainty to flag overrides.
        let uncertain: HashSet<_> = self
            .precedence_sources
            .iter()
            .filter(|(site, _)| !surviving.contains(*site))
            .map(|(_, source)| source.member)
            .collect();

        let mut ordered: Vec<_> = self.precedence_levels.iter().collect();
        ordered.sort_by_key(|(symbol, level)| {
            (
                *level.value(),
                match symbol.location() {
                    Location::Range(i, _) => i,
                    Location::CallSite => usize::MAX,
                },
            )
        });
        for group in ordered.chunk_by(|(_, a), (_, b)| a == b) {
            let (first, decl) = group[0];
            let level = *decl.value();
            let directive = &self.precedence_types[level];
            if !levels.contains(&level) {
                self.warnings.push(Warning::UnusedPrecedence {
                    level,
                    representative: first.to_string_repr(),
                    location: directive.location(),
                });
                continue;
            }
            if directive.value().is_some() && !usage.tied_levels.contains(&level) {
                self.warnings.push(Warning::UnusedAssociativity {
                    level,
                    representative: first.to_string_repr(),
                    location: directive.location(),
                });
            }
            for &(symbol, _) in group {
                if group.len() > 1
                    && !members.contains(&symbol.location())
                    && !uncertain.contains(&symbol.location())
                {
                    self.warnings.push(Warning::UnusedPrecedenceSymbol {
                        symbol: symbol.clone(),
                    });
                }
            }
        }
        for (owner, site, location, member) in overrides {
            // Prefer one declaration warning when the whole member is unused.
            if !compared.contains(&site) && members.contains(&member) {
                self.warnings.push(Warning::UnusedPrecOverride {
                    nonterm_name: owner.clone(),
                    location,
                });
            }
        }
    }
}
