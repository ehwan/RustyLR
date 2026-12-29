use lsp_server::Notification;
use lsp_types::{
    Diagnostic, PublishDiagnosticsParams, TextDocumentItem, Uri, VersionedTextDocumentIdentifier,
    notification::{Notification as _, PublishDiagnostics},
};
use std::collections::HashMap;
use std::sync::Arc;
use std::time::{Duration, Instant};

const DEBOUNCE: Duration = Duration::from_millis(120);
const MAX_DELAY: Duration = Duration::from_secs(1);

#[derive(Default)]
pub(super) struct Documents {
    open: HashMap<Uri, Document>,
    // Client versions can repeat after close/open, even for the same URI.
    revision: u64,
    // Only the event loop starts jobs and consumes results, one at a time.
    running: Option<(Uri, u64)>,
}

pub(super) struct Document {
    pub text: Arc<str>,
    pub version: i32,
    revision: u64,
    // Only pending work has a deadline. Save cannot restart a running or
    // completed analysis, and replacing the document cancels pending work.
    due: Option<Instant>,
    pending_since: Instant,
    published: Vec<Diagnostic>,
}

#[derive(Debug, PartialEq)]
pub(super) enum NextAnalysis {
    Idle,
    WaitUntil(Instant),
    Start(Arc<str>),
}

fn clear(uri: Uri, version: Option<i32>) -> Notification {
    Notification::new(
        PublishDiagnostics::METHOD.into(),
        PublishDiagnosticsParams::new(uri, Vec::new(), version),
    )
}

impl Documents {
    pub fn get(&self, uri: &Uri) -> Option<&Document> {
        self.open.get(uri)
    }

    pub fn text(&self, uri: &Uri) -> Option<&str> {
        self.get(uri).map(|doc| doc.text.as_ref())
    }

    pub fn open(&mut self, item: TextDocumentItem, now: Instant) -> Option<Notification> {
        self.revision += 1;
        let previous = self.open.insert(
            item.uri.clone(),
            Document {
                text: item.text.into(),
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
        doc.text = text.into();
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
        NextAnalysis::Start(doc.text.clone())
    }

    pub fn finish(&mut self, mut diagnostics: Vec<Diagnostic>) -> Option<Notification> {
        let (uri, revision) = self.running.take()?;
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
                let index = echo.data.as_ref()?.get("rustylr_index")?.as_u64()?;
                let original = self.published.get(usize::try_from(index).ok()?)?;
                // Match the server's data and range rather than client-rendered
                // messages. Only the server's own suppression text is used.
                (echo.range == original.range && echo.data == original.data)
                    .then(|| original.clone())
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
        assert_eq!(docs.next_analysis(later), WaitUntil(now));
        assert_eq!(docs.next_analysis(now), Start("edited".into()));
        docs.finish(Vec::new()).unwrap();
        assert_eq!(docs.next_analysis(now), WaitUntil(later + DEBOUNCE));
        docs.save(&a, now);
        assert_eq!(docs.next_analysis(now), Start("latest".into()));
        docs.save(&a, now);
        docs.finish(Vec::new()).unwrap();
        assert_eq!(docs.next_analysis(now), Idle);
        docs.save(&a, now);
        assert_eq!(docs.next_analysis(now), Idle);
    }

    #[test]
    fn continuous_edits_are_bounded_and_close_discards_pending_or_running_work() {
        let mut docs = Documents::default();
        let uri: Uri = "file:///edit.rustylr".parse().unwrap();
        let start = Instant::now();
        docs.open(item(&uri, "open"), start);
        assert_eq!(docs.next_analysis(start), Start("open".into()));
        docs.finish(Vec::new()).unwrap();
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
        assert_eq!(docs.next_analysis(start + MAX_DELAY), Start("edit".into()));
        docs.close(uri.clone()).unwrap();
        assert!(docs.finish(Vec::new()).is_none());
        docs.open(item(&uri, "new"), now);
        docs.close(uri).unwrap();
        assert_eq!(docs.next_analysis(now), Idle);
    }
}
