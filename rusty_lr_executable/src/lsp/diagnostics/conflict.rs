use super::Source;
use lsp_types::{
    Diagnostic, DiagnosticRelatedInformation, DiagnosticSeverity, Location, Range, Uri,
};
use rusty_lr_parser::{SpanManager, grammar::DiagnosticLabel};
use std::collections::{HashMap, HashSet};

#[derive(Default)]
pub(super) struct Hints {
    pub(super) diagnostics: Vec<Diagnostic>,
    indices: HashMap<(Range, String), usize>,
    targets: HashMap<(usize, Range), usize>,
}

impl Hints {
    pub(super) fn push_conflict(
        &mut self,
        diagnostics: &mut Vec<Diagnostic>,
        source: &Source,
        uri: &Uri,
        spans: &SpanManager,
        labels: &[DiagnosticLabel],
        diagnostic: Diagnostic,
    ) {
        // Several generated productions can share the same source pattern.
        // Resolve primary labels first so a duplicate never replaces a primary.
        let mut seen = HashSet::new();
        let mut sites = Vec::new();
        let has_primary = labels.iter().any(|label| label.is_primary);
        let mut collect = |primary| {
            for label in labels {
                if (label.is_primary || !has_primary) != primary
                    || label.location == rusty_lr_parser::Location::CallSite
                {
                    continue;
                }
                let Some(bytes) = spans.get_byterange(&label.location) else {
                    continue;
                };
                // Grammar tokens always follow %% so byte zero is synthetic.
                // An empty production can point just after a real token.
                if bytes.start == 0 || source.text().get(bytes.clone()).is_none() {
                    continue;
                }
                let range = source.range(bytes);
                if seen.insert(range) {
                    sites.push((range, label.message.as_str()));
                }
            }
            sites.len()
        };
        let primary_count = collect(true);
        if primary_count == 0 {
            diagnostics.push(diagnostic);
            return;
        }
        collect(false);
        let (primary, secondary) = sites.split_at(primary_count);
        let link = |&(range, message): &(Range, &str)| DiagnosticRelatedInformation {
            location: Location::new(uri.clone(), range),
            message: message.to_owned(),
        };

        // Connect the first site on each side to every site opposite it.
        // This keeps the number of links linear even for grouped conflicts.
        for (i, &(range, _)) in primary.iter().enumerate() {
            let targets = if secondary.is_empty() {
                if i == 0 { &primary[1..] } else { &primary[..1] }
            } else if i == 0 {
                secondary
            } else {
                &secondary[..1]
            };
            diagnostics.push(Diagnostic {
                range,
                related_information: (!targets.is_empty())
                    .then(|| targets.iter().map(link).collect()),
                ..diagnostic.clone()
            });
        }
        for (i, &(range, role)) in secondary.iter().enumerate() {
            let targets = if i == 0 { primary } else { &primary[..1] };
            // Different lookaheads can produce separate reports for the same
            // alternatives (contexts.rustylr). Keep one hint per source role.
            let index = *self
                .indices
                .entry((range, role.to_owned()))
                .or_insert_with(|| {
                    self.diagnostics.push(Diagnostic {
                        range,
                        severity: Some(DiagnosticSeverity::HINT),
                        source: diagnostic.source.clone(),
                        message: role.to_owned(),
                        ..Default::default()
                    });
                    self.diagnostics.len() - 1
                });
            let links = self.diagnostics[index]
                .related_information
                .get_or_insert_default();
            for target @ &(range, role) in targets {
                // The same rule can shift different lookaheads. Keep each
                // distinct role on one link to that rule.
                let slot = *self.targets.entry((index, range)).or_insert(links.len());
                if let Some(existing) = links.get_mut(slot) {
                    if !existing.message.lines().any(|line| line == role) {
                        existing.message.push('\n');
                        existing.message.push_str(role);
                    }
                } else {
                    links.push(link(target));
                }
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use proc_macro2::TokenStream;
    use rusty_lr_parser::Location;

    #[test]
    fn conflict_links_use_distinct_document_ranges_and_skip_missing_spans() {
        let uri = "untitled:grammar".parse().unwrap();
        let source = Source::new(" a b");
        let mut spans = SpanManager::new();
        for token in source.text().parse::<TokenStream>().unwrap() {
            spans.add_span(token.span());
            spans.add_span(token.span());
        }
        let label = |location, is_primary, role: &str| DiagnosticLabel {
            location,
            is_primary,
            message: role.into(),
        };
        let labels = [
            label(Location::Range(1, 2), false, "same span"),
            label(Location::Range(0, 1), true, "primary"),
            label(Location::Range(0, 1), true, "primary"),
            label(Location::CallSite, false, "synthetic"),
            label(Location::Range(4, 5), false, "missing"),
            label(Location::Range(2, 3), false, "other"),
            label(Location::Range(2, 3), false, "other"),
        ];
        let mut missing = Vec::new();
        let fallback = Diagnostic {
            range: source.range(1..2),
            ..Default::default()
        };
        Hints::default().push_conflict(
            &mut missing,
            &source,
            &uri,
            &spans,
            &[
                label(Location::CallSite, true, "missing"),
                labels[5].clone(),
            ],
            fallback.clone(),
        );
        assert_eq!(missing, [fallback]);

        let mut out = Vec::new();
        let mut hints = Hints::default();
        hints.push_conflict(
            &mut out,
            &source,
            &uri,
            &spans,
            &labels,
            Diagnostic::default(),
        );
        out.extend(hints.diagnostics);
        assert_eq!(out.len(), 2);
        for (d, range, role) in [(&out[0], 3..4, "other"), (&out[1], 1..2, "primary")] {
            let links = d.related_information.as_ref().unwrap();
            assert_eq!(links.len(), 1);
            assert_eq!(links[0].location.range, source.range(range));
            assert_eq!(links[0].message, role);
        }
    }

    #[test]
    fn shared_actions_link_the_primary_ranges_to_each_other() {
        let uri = "untitled:grammar".parse().unwrap();
        let source = Source::new(" a b");
        let mut spans = SpanManager::new();
        for token in source.text().parse::<TokenStream>().unwrap() {
            spans.add_span(token.span());
        }
        let labels =
            [Location::Range(0, 1), Location::Range(1, 1)].map(|location| DiagnosticLabel {
                location,
                is_primary: true,
                message: "Read or finish".into(),
            });
        let mut out = Vec::new();
        let mut hints = Hints::default();
        hints.push_conflict(
            &mut out,
            &source,
            &uri,
            &spans,
            &labels,
            Diagnostic::default(),
        );
        assert!(hints.diagnostics.is_empty());
        assert_eq!(out.len(), 2);
        for (d, range) in [(&out[0], 2..2), (&out[1], 1..2)] {
            let links = d.related_information.as_ref().unwrap();
            assert_eq!(links.len(), 1);
            assert_eq!(links[0].location.range, source.range(range));
        }
    }

    #[test]
    fn a_shared_hint_keeps_distinct_roles_and_destinations() {
        let source = Source::new(" a b c");
        let uri = "untitled:grammar".parse().unwrap();
        let mut spans = SpanManager::new();
        for token in source.text().parse::<TokenStream>().unwrap() {
            spans.add_span(token.span());
        }
        let mut out = Vec::new();
        let mut hints = Hints::default();
        for (i, role) in [
            (0, "Read 'b'"),
            (0, "Read 'c'"),
            (0, "Read 'b'"),
            (1, "Read 'c'"),
        ] {
            let labels = [
                DiagnosticLabel {
                    location: Location::Range(i, i + 1),
                    is_primary: true,
                    message: role.into(),
                },
                DiagnosticLabel {
                    location: Location::Range(2, 3),
                    is_primary: false,
                    message: "Finish here".into(),
                },
            ];
            hints.push_conflict(
                &mut out,
                &source,
                &uri,
                &spans,
                &labels,
                Diagnostic::default(),
            );
        }
        assert_eq!(hints.diagnostics.len(), 1);
        assert_eq!(hints.diagnostics[0].range, source.range(5..6));
        assert_eq!(hints.diagnostics[0].message, "Finish here");
        let links = hints.diagnostics[0].related_information.as_ref().unwrap();
        assert_eq!(links.len(), 2);
        assert_eq!(links[0].location.range, source.range(1..2));
        assert_eq!(links[0].message, "Read 'b'\nRead 'c'");
        assert_eq!(links[1].location.range, source.range(3..4));
        assert_eq!(links[1].message, "Read 'c'");
    }

    #[test]
    fn grouped_conflicts_do_not_link_every_pair() {
        let uri = "file:///many.rustylr".parse().unwrap();
        let source = Source::new(" x".repeat(512));
        let mut spans = SpanManager::new();
        let labels = source
            .text()
            .parse::<TokenStream>()
            .unwrap()
            .into_iter()
            .map(|t| {
                let i = spans.add_span(t.span());
                DiagnosticLabel {
                    location: Location::Range(i, i + 1),
                    is_primary: i % 2 == 0,
                    message: format!("rule {i}"),
                }
            })
            .collect::<Vec<_>>();
        let mut out = Vec::new();
        let mut hints = Hints::default();
        hints.push_conflict(
            &mut out,
            &source,
            &uri,
            &spans,
            &labels,
            Diagnostic::default(),
        );
        out.extend(hints.diagnostics);
        assert_eq!(out.len(), labels.len());
        let links: usize = out
            .iter()
            .map(|d| d.related_information.as_ref().unwrap().len())
            .sum();
        assert_eq!(links, 2 * (labels.len() - 1));
        let edges: HashSet<_> = out
            .iter()
            .flat_map(|d| {
                d.related_information
                    .as_ref()
                    .unwrap()
                    .iter()
                    .map(move |link| (d.range, link.location.range))
            })
            .collect();
        assert_eq!(edges.len(), links);
        for &(from, to) in &edges {
            assert_ne!(from, to);
            assert!(edges.contains(&(to, from)));
        }
    }
}
