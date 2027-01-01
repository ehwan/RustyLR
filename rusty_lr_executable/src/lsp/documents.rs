use lsp_server::Notification;
use lsp_types::{
    Diagnostic, PublishDiagnosticsParams, TextDocumentItem, Uri, VersionedTextDocumentIdentifier,
    notification::{Notification as _, PublishDiagnostics},
};
use std::collections::HashMap;
use std::sync::Arc;
use std::time::{Duration, Instant};

use super::position::Source;

const DEBOUNCE: Duration = Duration::from_millis(120);
const MAX_DELAY: Duration = Duration::from_secs(1);

#[derive(Default)]
pub(super) struct Documents {
    grammar_sets: bool,
    open: HashMap<Uri, Document>,
    // Client versions can repeat after close/open, even for the same URI.
    revision: u64,
    // Only the event loop starts jobs and consumes results, one at a time.
    running: Option<(Uri, u64)>,
}

pub(super) struct Document {
    pub source: Arc<Source>,
    pub version: i32,
    pub revision: u64,
    // Only pending work has a deadline. Save cannot restart a running or
    // completed analysis, and replacing the document cancels pending work.
    due: Option<Instant>,
    pending_since: Instant,
    published: Vec<Diagnostic>,
}

pub(super) enum NextAnalysis {
    Idle,
    WaitUntil(Instant),
    Start(Arc<Source>),
}

fn clear(uri: Uri, version: Option<i32>) -> Notification {
    Notification::new(
        PublishDiagnostics::METHOD.into(),
        PublishDiagnosticsParams::new(uri, Vec::new(), version),
    )
}

impl Documents {
    pub fn new(grammar_sets: bool) -> Self {
        Self {
            grammar_sets,
            ..Self::default()
        }
    }

    pub fn get(&self, uri: &Uri) -> Option<&Document> {
        self.open.get(uri)
    }

    pub fn source(&self, uri: &Uri) -> Option<&Source> {
        self.get(uri).map(|doc| doc.source.as_ref())
    }

    pub fn open(&mut self, item: TextDocumentItem, now: Instant) -> Option<Notification> {
        self.revision += 1;
        let previous = self.open.insert(
            item.uri.clone(),
            Document {
                source: Arc::new(
                    Source::document(item.uri.clone(), item.text)
                        .with_grammar_sets(self.grammar_sets),
                ),
                version: item.version,
                revision: self.revision,
                due: Some(now),
                pending_since: now,
                published: Vec::new(),
            },
        );
        previous
            .filter(|doc| !doc.published.is_empty())
            .map(|_| clear(item.uri, Some(item.version)))
    }

    pub fn change(
        &mut self,
        id: VersionedTextDocumentIdentifier,
        text: String,
        now: Instant,
    ) -> Option<Notification> {
        let doc = self.open.get_mut(&id.uri)?;
        if id.version <= doc.version {
            return None;
        }
        self.revision += 1;
        doc.version = id.version;
        doc.revision = self.revision;
        doc.source =
            Arc::new(Source::document(id.uri.clone(), text).with_grammar_sets(self.grammar_sets));
        if doc.due.is_none() {
            doc.pending_since = now;
        }
        // Continuous edits must not postpone a pending job indefinitely.
        doc.due = Some((now + DEBOUNCE).min(doc.pending_since + MAX_DELAY));
        // Some clients ignore diagnostic versions. Remove visible stale
        // diagnostics once, even if editing continues past the deadline.
        let visible = !doc.published.is_empty();
        doc.published.clear();
        visible.then(|| clear(id.uri, Some(id.version)))
    }

    pub fn save(&mut self, uri: &Uri, now: Instant) {
        if let Some(doc) = self.open.get_mut(uri)
            && let Some(due) = &mut doc.due
        {
            *due = (*due).min(now);
        }
    }

    pub fn close(&mut self, uri: Uri) -> Option<Notification> {
        self.open.remove(&uri)?;
        Some(clear(uri, None))
    }

    pub fn next_analysis(&mut self, now: Instant) -> NextAnalysis {
        if self.running.is_some() {
            return NextAnalysis::Idle;
        }
        let Some((due, uri, doc)) = self
            .open
            .iter_mut()
            .filter_map(|(uri, doc)| Some((doc.due?, uri, doc)))
            .min_by_key(|(due, _, doc)| (*due, doc.revision))
        else {
            return NextAnalysis::Idle;
        };
        if due > now {
            return NextAnalysis::WaitUntil(due);
        }
        doc.due = None;
        self.running = Some((uri.clone(), doc.revision));
        NextAnalysis::Start(doc.source.clone())
    }

    pub fn running_uri(&self) -> Option<Uri> {
        self.running.as_ref().map(|(uri, _)| uri.clone())
    }

    // The grammar check publishes first. Appending preserves the indices used
    // to authenticate grammar quick fixes for this revision.
    pub fn add_rust_diagnostics(
        &mut self,
        uri: Uri,
        diagnostics: Vec<Diagnostic>,
    ) -> Option<Notification> {
        let doc = self.open.get_mut(&uri)?;
        doc.published.extend(diagnostics);
        Some(Notification::new(
            PublishDiagnostics::METHOD.into(),
            PublishDiagnosticsParams::new(uri, doc.published.clone(), Some(doc.version)),
        ))
    }

    pub fn finish(&mut self, result: Option<Vec<Diagnostic>>) -> Option<Notification> {
        let (uri, revision) = self.running.take()?;
        let mut diagnostics = result?;
        // An edit can still arrive after the worker's last check.
        let doc = self.open.get_mut(&uri)?;
        if doc.revision != revision {
            return None;
        }

        // Clients echo diagnostic data in codeAction. A previous revision can
        // have exactly the same warning and range, including after reopen.
        for (index, diagnostic) in diagnostics.iter_mut().enumerate() {
            if let Some(serde_json::Value::Object(data)) = &mut diagnostic.data {
                data.insert("rustylr_revision".into(), revision.into());
                data.insert("rustylr_index".into(), index.into());
            }
        }
        let params = PublishDiagnosticsParams::new(uri, diagnostics, Some(doc.version));
        let notification = Notification::new(PublishDiagnostics::METHOD.into(), &params);
        doc.published = params.diagnostics;
        Some(notification)
    }
}

impl Document {
    pub fn current_diagnostics(&self, requested: Vec<Diagnostic>) -> Vec<Diagnostic> {
        requested
            .into_iter()
            .filter_map(|echo| {
                let data = echo.data.as_ref()?;
                let index = data.get("rustylr_index")?.as_u64()?;
                let original = self.published.get(usize::try_from(index).ok()?)?;
                // Only the server's copy supplies edit text. Clients may
                // reformat messages, but a correction must identify our warning.
                if echo.range != original.range || echo.data != original.data {
                    return None;
                }
                let mut current = original.clone();
                if (echo.code != original.code || echo.source != original.source)
                    && let Some(serde_json::Value::Object(data)) = &mut current.data
                {
                    // Preserve suppression for clients that omit optional fields.
                    data.remove("rustylr_substitution");
                }
                Some(current)
            })
            .collect()
    }
}

#[cfg(test)]
mod tests {
    use super::NextAnalysis::*;
    use super::*;

    fn item(uri: &Uri, text: &str) -> TextDocumentItem {
        TextDocumentItem::new(uri.clone(), "rustylr".into(), 1, text.into())
    }

    fn start_job(docs: &mut Documents, now: Instant) -> Arc<Source> {
        let Start(source) = docs.next_analysis(now) else {
            panic!("expected a ready analysis");
        };
        source
    }

    #[test]
    fn line_index_belongs_to_one_open_document_revision() {
        let mut docs = Documents::default();
        let uri: Uri = "file:///positions.rustylr".parse().unwrap();
        let now = Instant::now();
        docs.open(item(&uri, "a\r\n😀"), now);
        let job = start_job(&mut docs, now);
        assert!(!job.is_indexed());
        assert_eq!(job.line(1), Some(3..7));
        // Neither saving nor receiving a duplicate version replaces the index.
        docs.save(&uri, now);
        docs.change(
            VersionedTextDocumentIdentifier::new(uri.clone(), 1),
            "ignored".into(),
            now,
        );
        assert!(Arc::ptr_eq(&job, &docs.get(&uri).unwrap().source));
        assert!(docs.source(&uri).unwrap().is_indexed());

        // Same byte length, different line starts. The running job keeps its
        // original text even when the new index is built first on the server.
        docs.change(
            VersionedTextDocumentIdentifier::new(uri.clone(), 2),
            "😀\ra\n".into(),
            now,
        );
        let edited = docs.source(&uri).unwrap();
        assert!(!edited.is_indexed());
        assert_eq!(edited.line(1), Some(5..6));
        assert_eq!(job.line(1), Some(3..7));
        assert!(docs.finish(Some(Vec::new())).is_none());
        docs.save(&uri, now);
        let current = start_job(&mut docs, now);
        assert!(current.is_indexed());

        let weak = Arc::downgrade(&current);
        docs.close(uri.clone()).unwrap();
        docs.open(item(&uri, job.text()), now);
        assert!(!docs.source(&uri).unwrap().is_indexed());
        assert!(docs.finish(Some(Vec::new())).is_none());
        drop(current);
        assert!(weak.upgrade().is_none());
    }

    #[test]
    fn debounce_is_per_document_and_save_only_accelerates_pending_work() {
        let mut docs = Documents::default();
        let a: Uri = "file:///a.rustylr".parse().unwrap();
        let b: Uri = "file:///b.rustylr".parse().unwrap();
        let start = Instant::now();
        for uri in [&a, &b] {
            docs.open(item(uri, "old"), start);
            docs.change(
                VersionedTextDocumentIdentifier::new(uri.clone(), 2),
                "edited".into(),
                start,
            );
        }
        let later = start + DEBOUNCE / 2;
        docs.change(
            VersionedTextDocumentIdentifier::new(a.clone(), 4),
            "latest".into(),
            later,
        );
        let now = start + DEBOUNCE;
        assert!(matches!(docs.next_analysis(later), WaitUntil(due) if due == now));
        assert_eq!(start_job(&mut docs, now).text(), "edited");
        docs.finish(Some(Vec::new())).unwrap();
        assert!(matches!(docs.next_analysis(now), WaitUntil(due) if due == later + DEBOUNCE));
        docs.save(&a, now);
        assert_eq!(start_job(&mut docs, now).text(), "latest");
        docs.save(&a, now);
        docs.finish(Some(Vec::new())).unwrap();
        assert!(matches!(docs.next_analysis(now), Idle));
        docs.save(&a, now);
        assert!(matches!(docs.next_analysis(now), Idle));
    }

    #[test]
    fn cancelled_check_releases_the_worker_without_bypassing_debounce() {
        let mut docs = Documents::default();
        let a: Uri = "file:///a.rustylr".parse().unwrap();
        let b: Uri = "file:///b.rustylr".parse().unwrap();
        let now = Instant::now();
        docs.open(item(&a, "old"), now);
        let running = start_job(&mut docs, now);
        docs.open(item(&b, "other"), now);
        docs.change(
            VersionedTextDocumentIdentifier::new(a, 2),
            "edited".into(),
            now,
        );
        assert_eq!(Arc::strong_count(&running), 1);
        assert!(matches!(docs.next_analysis(now), Idle));
        assert!(docs.finish(None).is_none());
        assert_eq!(start_job(&mut docs, now).text(), "other");
        docs.finish(Some(Vec::new())).unwrap();
        assert!(matches!(docs.next_analysis(now), WaitUntil(due) if due == now + DEBOUNCE));
        assert_eq!(start_job(&mut docs, now + DEBOUNCE).text(), "edited");
    }

    #[test]
    fn continuous_edits_are_bounded_and_close_discards_pending_or_running_work() {
        let mut docs = Documents::default();
        let uri: Uri = "file:///edit.rustylr".parse().unwrap();
        let start = Instant::now();
        docs.open(item(&uri, "open"), start);
        assert_eq!(start_job(&mut docs, start).text(), "open");
        docs.finish(Some(Vec::new())).unwrap();
        let mut now = start;
        let mut version = 1;
        while now < start + MAX_DELAY {
            version += 1;
            docs.change(
                VersionedTextDocumentIdentifier::new(uri.clone(), version),
                "edit".into(),
                now,
            );
            now += DEBOUNCE / 2;
        }
        assert_eq!(start_job(&mut docs, start + MAX_DELAY).text(), "edit");
        docs.close(uri.clone()).unwrap();
        assert!(docs.finish(Some(Vec::new())).is_none());
        docs.open(item(&uri, "new"), now);
        docs.close(uri).unwrap();
        assert!(matches!(docs.next_analysis(now), Idle));
    }
}
