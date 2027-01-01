//! Opt-in observations of generated parsers. Enable the `profile` feature
//! for a diagnostic build. Ordinary builds compile out all observation sites.
//!
//! Wrap a single parse in [measure]. Consume a lazy iterator inside the
//! closure to include the corresponding DFS work. Only the calling thread
//! contributes. Nested measurements get independent counters. The profiler
//! uses the global allocator and never clones tokens or semantic values.

use crate::parser::{Parser, nonterminal::NonTerminal, table::ParserTables};
use core::{any::type_name, cell::RefCell, fmt};
use std::collections::BTreeMap;

/// A checkpoint location in one generated table. Indices start at zero.
/// Different inputs may put different tokens at the same index.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Ord, PartialOrd)]
pub struct Site {
    pub parser: &'static str,
    pub state: usize,
    pub input_index: usize,
}

/// A production in the parser's current table.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Ord, PartialOrd)]
pub struct Reduction {
    /// Zero-based production ID.
    pub rule: usize,
    /// Nonterminal on the left-hand side of the production.
    pub lhs: &'static str,
}

impl Reduction {
    fn of<P: Parser>(rule: usize) -> Self {
        Self {
            rule,
            lhs: P::get_tables().rule(rule).lhs.as_str(),
        }
    }
}

/// One location may be visited repeatedly on different paths.
#[derive(Default, Clone, Debug, PartialEq, Eq)]
pub struct Work {
    /// Surviving forks, including local trials that immediately reject.
    pub forks: usize,
    /// One observed competing reduction. A cell may have several.
    pub example: Option<Reduction>,
    /// Includes recovery checkpoints and alternatives at EOF.
    pub resumes: usize,
    /// Attempts to process buffered real tokens, including failed attempts.
    pub replayed: usize,
}

/// Observed work, including branches that failed before the returned result.
/// A resume can succeed, and a busy checkpoint may replay no tokens.
/// Failure counts are separate from the choices that preceded them.
#[derive(Default, Clone, Debug, PartialEq, Eq)]
pub struct Profile {
    /// Locations at the time a fork was tried or a checkpoint resumed.
    /// Merging may advance a checkpoint before it is resumed.
    pub sites: BTreeMap<Site, Work>,
    /// Missing syntax paths by parser and LR state, before recovery.
    pub no_action: BTreeMap<(&'static str, usize), usize>,
    /// Rejected Rust reductions by parser and (rule ID, left-hand side).
    /// A compiled batch may expose a rejection without its rule ID.
    pub rejected: BTreeMap<(&'static str, Option<Reduction>), usize>,
}

impl Profile {
    /// Active sites with the highest replay counts first. Ties prefer more resumes.
    pub fn hotspots(&self) -> std::vec::Vec<(&Site, &Work)> {
        let mut sites: std::vec::Vec<_> = self.sites.iter().collect();
        sites.sort_by_key(|(_, work)| core::cmp::Reverse((work.replayed, work.resumes)));
        sites
    }
}

impl fmt::Display for Profile {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        writeln!(f, "DFS profile · zero-based token positions")?;
        for (site, work) in self.hotspots() {
            write!(
                f,
                "{} state {} at token {} · {} forks, {} resumes, {} buffered token attempts",
                site.parser, site.state, site.input_index, work.forks, work.resumes, work.replayed
            )?;
            if let Some(Reduction { rule: id, lhs }) = work.example {
                write!(f, " · competing reduction #{id} {lhs}")?;
            }
            writeln!(f)?;
        }
        for ((parser, state), count) in &self.no_action {
            writeln!(f, "{parser} state {state} · no syntax action × {count}")?;
        }
        for ((parser, rule), count) in &self.rejected {
            write!(f, "{parser} · Rust action rejected × {count}")?;
            if let Some(Reduction { rule: id, lhs }) = rule {
                write!(f, " · reduction #{id} {lhs}")?;
            }
            writeln!(f)?;
        }
        Ok(())
    }
}

#[derive(Default)]
struct Recording {
    profile: Profile,
    origin: Option<Site>,
}

std::thread_local! {
    static ACTIVE: RefCell<Option<Recording>> = const { RefCell::new(None) };
}

/// Return the unchanged result of `run` together with its work counters.
/// An inner measurement suspends the outer recording, even across unwinding.
pub fn measure<T>(run: impl FnOnce() -> T) -> (T, Profile) {
    struct Restore(Option<Recording>);
    impl Drop for Restore {
        fn drop(&mut self) {
            ACTIVE.with(|slot| slot.replace(self.0.take()));
        }
    }
    let _restore = Restore(ACTIVE.with(|slot| slot.replace(Some(Recording::default()))));
    let value = run();
    let recording = ACTIVE.with(|slot| slot.take().unwrap());
    (value, recording.profile)
}

fn record(f: impl FnOnce(&mut Recording)) {
    ACTIVE.with(|slot| {
        if let Some(recording) = slot.borrow_mut().as_mut() {
            f(recording);
        }
    });
}

pub(crate) fn fork<P: Parser>(state: usize, input_index: usize, rule: usize) {
    record(|r| {
        let work = r
            .profile
            .sites
            .entry(Site {
                parser: type_name::<P>(),
                state,
                input_index,
            })
            .or_default();
        work.forks += 1;
        work.example.get_or_insert_with(|| Reduction::of::<P>(rule));
    });
}

// Scope the origin to one resume, including its suffix. A nested parser in
// a user action must not steal attribution for the outer suffix.
pub(crate) struct Resume(Option<Site>);

impl Drop for Resume {
    fn drop(&mut self) {
        record(|r| r.origin = self.0);
    }
}

pub(crate) fn resume<P: Parser>(state: usize, input_index: usize) -> Resume {
    let mut previous = None;
    record(|r| {
        let site = Site {
            parser: type_name::<P>(),
            state,
            input_index,
        };
        r.profile.sites.entry(site).or_default().resumes += 1;
        previous = r.origin.replace(site);
    });
    Resume(previous)
}

pub(crate) fn replay() {
    record(|r| {
        if let Some(origin) = r.origin {
            r.profile.sites.entry(origin).or_default().replayed += 1;
        }
    });
}

pub(crate) fn miss<P: Parser>(state: usize) {
    record(|r| {
        *r.profile
            .no_action
            .entry((type_name::<P>(), state))
            .or_default() += 1
    });
}

pub(crate) fn reject<P: Parser>(rule: Option<usize>) {
    record(|r| {
        let rule = rule.map(Reduction::of::<P>);
        *r.profile
            .rejected
            .entry((type_name::<P>(), rule))
            .or_default() += 1;
    });
}
