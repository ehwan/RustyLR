//! A presentation of the unoptimized syntax walk. Only confirmed list
//! operands form a single repetition. Never flatten user recursion or
//! guess at item boundaries from terminals, text or the generated name.
use super::Project;
use super::timeline::{Action, Event, Trace};
use rusty_lr_parser::grammar::ListOperand;
use serde::Serialize;
use std::fmt;

#[derive(Debug, Serialize)]
pub struct MatchedList {
    pub label: String,
    pub from: usize,
    pub to: usize,
    pub items: Vec<Item>,
    /// Input spans of the top-level items, in the same order as items.
    pub spans: Vec<[usize; 2]>,
}

/// A terminal spelling, a nested array or a missing optional item. An
/// item deriving epsilon is a present empty string, distinct from null.
#[derive(Debug, Serialize)]
#[serde(untagged)]
pub enum Item {
    Text(String),
    List(Vec<Item>),
    Omitted,
}

fn array(f: &mut fmt::Formatter<'_>, items: &[Item]) -> fmt::Result {
    f.write_str("[")?;
    for (i, item) in items.iter().enumerate() {
        if i > 0 {
            f.write_str(", ")?;
        }
        match item {
            Item::Text(s) => f.write_str(&serde_json::to_string(s).map_err(|_| fmt::Error)?)?,
            Item::List(items) => array(f, items)?,
            Item::Omitted => f.write_str("null")?,
        }
    }
    f.write_str("]")
}

impl fmt::Display for MatchedList {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{} ", self.label)?;
        array(f, &self.items)
    }
}

struct Block {
    lhs: usize,
    parts: Vec<ListOperand>,
}

/// One mapping per reduction, shared by the CLI tree and the profile.
/// The normal parser and raw timeline retain their original nodes.
pub struct Lists<'a> {
    pub trace: &'a Trace,
    rules: Vec<Option<Block>>,
}

impl<'a> Lists<'a> {
    pub fn new(project: &Project, trace: &'a Trace) -> Self {
        let g = &project.grammar;
        let mut rules = Vec::with_capacity(g.builder.rules.len());
        // Rule numbers follow nonterminal order. Validate the correspondence
        // with the actual table, including optional expansion.
        for (lhs, nt) in g.nonterminals.iter().enumerate() {
            for (local, rule) in nt.rules.iter().enumerate() {
                let block = g.builder.rules.get(rules.len()).and_then(|prod| {
                    if prod.rule.lhs != lhs
                        || !rule
                            .tokens
                            .iter()
                            .map(|t| t.symbol)
                            .eq(prod.rule.rhs.iter().copied())
                    {
                        return None;
                    }
                    Some(Block {
                        lhs,
                        parts: g.list_operands(lhs, local)?,
                    })
                });
                rules.push(block);
            }
        }
        Self { trace, rules }
    }

    fn block(&self, node: usize) -> Option<&Block> {
        let Event::Reduce { rule } = self.trace.steps[self.trace.nodes[node].step].event else {
            return None;
        };
        self.rules.get(rule)?.as_ref()
    }

    fn items(&self, id: usize, out: &mut Vec<Item>, spans: &mut Vec<[usize; 2]>) -> Option<()> {
        let children = self.trace.nodes[id].children.as_ref()?;
        for part in &self.block(id)?.parts {
            match *part {
                ListOperand::List(i) => self.items(*children.get(i)?, out, spans)?,
                ListOperand::Item(i) => {
                    let child = *children.get(i)?;
                    let n = &self.trace.nodes[child];
                    spans.push([n.from, n.to]);
                    if self.block(child).is_some() {
                        let mut nested = vec![];
                        self.items(child, &mut nested, &mut vec![])?;
                        out.push(Item::List(nested));
                    } else {
                        let separator = if self.trace.mode == "char" { "" } else { " " };
                        out.push(Item::Text(self.trace.chars[n.from..n.to].join(separator)));
                    }
                }
                ListOperand::Empty(i) => {
                    let at = children.get(i).map_or(self.trace.nodes[id].to, |&child| {
                        self.trace.nodes[child].from
                    });
                    spans.push([at, at]);
                    out.push(Item::Omitted);
                }
            }
        }
        Some(())
    }

    pub fn is_list(&self, id: usize) -> bool {
        self.block(id).is_some()
    }

    pub fn matched(&self, id: usize) -> Option<MatchedList> {
        let mut items = vec![];
        let mut spans = vec![];
        self.items(id, &mut items, &mut spans)?;
        let node = &self.trace.nodes[id];
        Some(MatchedList {
            label: node.label.clone(),
            from: node.from,
            to: node.to,
            items,
            spans,
        })
    }

    // The tree still includes literal separators and individual item
    // subtrees. Only the edges to blocks of the same repetition disappear.
    fn is_block_child(&self, id: usize, i: usize) -> bool {
        self.block(id)
            .is_some_and(|b| b.parts.contains(&ListOperand::List(i)))
    }

    pub fn children(&self, id: usize) -> Vec<usize> {
        let mut out = vec![];
        for (i, &child) in self.trace.nodes[id].children.iter().flatten().enumerate() {
            if self.is_block_child(id, i) && self.block(child).is_some() {
                out.extend(self.children(child));
            } else {
                out.push(child);
            }
        }
        out
    }

    /// Identify a neighboring list by production and operand, even if
    /// both operands have the same label (for example, Spec+ Spec+).
    pub fn neighbor(&self, parent: usize, left: usize) -> Option<((usize, usize), usize)> {
        let node = &self.trace.nodes[parent];
        let Event::Reduce { rule } = self.trace.steps[node.step].event else {
            return None;
        };
        let children = node.children.as_ref()?;
        let index = children.iter().position(|&id| id == left)? + 1;
        let right = *children.get(index)?;
        self.block(right)?;
        Some(((rule, index), right))
    }

    /// Follow the actual stack prefix of the competing reduction through
    /// each accepted tree. Two adjacent uses of the same pattern can have
    /// the same label. The saved node identities distinguish those uses.
    pub fn at_fork(&self, roots: &[usize], fork: usize) -> Option<usize> {
        let step = &self.trace.steps[fork];
        let Event::Fork { actions, .. } = &step.event else {
            return None;
        };
        let mut targets = actions.iter().filter_map(|a| {
            let Action::Reduce { id } = *a else {
                return None;
            };
            let block = self.rules.get(id)?.as_ref()?;
            let width = self.trace.rules[id].rhs.len();
            Some((
                block,
                step.stack.get(step.stack.len().checked_sub(width)?..)?,
            ))
        });
        let (target, prefix) = targets.next()?;
        // A typed repetition can finish by wrapping an already reduced
        // list. Shifting extends that block before the wrapper runs, so
        // the saved node is then an operand of the inner list rule.
        let wraps_list = prefix.len() == 1 && target.parts == [ListOperand::List(0)];
        if targets.next().is_some() {
            return None;
        }
        let mut found = None;
        let mut todo: Vec<_> = roots.iter().map(|&root| (root, root)).collect();
        while let Some((id, outer)) = todo.pop() {
            let node = &self.trace.nodes[id];
            let Some(children) = &node.children else {
                continue;
            };
            if node.step <= fork || node.to < step.pos || node.from > step.pos {
                continue;
            }
            if self.block(id).is_some_and(|b| {
                b.lhs == target.lhs || (wraps_list && b.parts.contains(&ListOperand::List(0)))
            }) && children.starts_with(prefix)
                && (!prefix.is_empty() || node.from == step.pos)
            {
                // An empty reduction may have several candidate owners.
                // Show only proven lists instead of choosing by proximity.
                if found.is_some_and(|other| other != outer) {
                    return None;
                }
                found = Some(outer);
            }
            for (i, &child) in children.iter().enumerate() {
                todo.push((
                    child,
                    if self.is_block_child(id, i) {
                        outer
                    } else {
                        child
                    },
                ));
            }
        }
        found
    }
}
