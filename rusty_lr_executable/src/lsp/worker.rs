use crossbeam_channel::{Receiver, Sender, at, bounded, never, select};
use lsp_server::{Connection, Message};
use lsp_types::Diagnostic;
use std::sync::Arc;
use std::thread;
use std::time::Instant;

use super::documents::{Documents, NextAnalysis};
use super::position::Source;
use super::{ServerError, compile_diagnostics, publish_diagnostics};

pub(super) struct Worker {
    pub rust: super::rust_analyzer::Bridge,
    jobs: Sender<Arc<Source>>,
    results: Receiver<Option<Vec<Diagnostic>>>,
}

impl Worker {
    pub fn new(jobs: Sender<Arc<Source>>, results: Receiver<Option<Vec<Diagnostic>>>) -> Self {
        Self {
            jobs,
            results,
            rust: Default::default(),
        }
    }

    pub fn spawn(conflict_links: bool) -> std::io::Result<Self> {
        let (jobs, input) = bounded::<Arc<Source>>(1);
        let (output, results) = bounded(1);
        // The worker owns neither the connection nor its writer. Dropping
        // both channels stops it without delaying shutdown on a long grammar.
        thread::Builder::new()
            .name("RustyLR diagnostics".into())
            // Leave room for recursive grammar processing on a spawned thread.
            .stack_size(8 * 1024 * 1024)
            .spawn(move || {
                for source in input {
                    // proc_macro2 spans and parser state stay on this thread.
                    // Documents owns a strong reference for as long as this
                    // revision is current. Extra owners can only delay stopping.
                    // Even a cancelled job must release the single running slot.
                    let result = compile_diagnostics(&source, conflict_links, || {
                        Arc::strong_count(&source) > 1
                    });
                    if output.send(result).is_err() {
                        break;
                    }
                }
            })?;
        Ok(Self::new(jobs, results))
    }

    pub fn next_message(
        &self,
        connection: &Connection,
        documents: &mut Documents,
    ) -> Result<Option<Message>, ServerError> {
        loop {
            // There is only one job in flight. Unsent edits stay coalesced in
            // Documents, so another URI can become ready while typing.
            let timer = match documents.next_analysis(Instant::now()) {
                NextAnalysis::Idle => never(),
                NextAnalysis::WaitUntil(deadline) => at(deadline),
                NextAnalysis::Start(source) => {
                    self.jobs
                        .send(source)
                        .map_err(|_| "diagnostics worker stopped")?;
                    never()
                }
            };
            select! {
                recv(connection.receiver) -> msg => return Ok(msg.ok()),
                recv(self.results) -> result => {
                    let diagnostics = result.map_err(|_| "diagnostics worker stopped")?;
                    let uri = documents.running_uri();
                    let notification = documents.finish(diagnostics);
                    if notification.is_some() && let Some(doc) = uri.as_ref().and_then(|uri|documents.get(uri)) {
                        self.rust.diagnose(doc);
                    }
                    publish_diagnostics(connection, notification)?;
                }
                recv(self.rust.results) -> result => {
                    if let Some(msg) = result.map_err(|_| "Rust worker stopped")?.finish(documents) {
                        connection.sender.send(msg)?;
                    }
                }
                recv(timer) -> _ => {}
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::time::Duration;

    #[test]
    fn worker_distinguishes_a_retired_revision_from_a_clean_check() {
        let worker = Worker::spawn(true).unwrap();
        let timeout = Duration::from_secs(10);
        // Transfer the only strong reference, as if the document had already
        // closed before the worker received it.
        worker.jobs.send(Arc::new(Source::new("broken"))).unwrap();
        assert!(worker.results.recv_timeout(timeout).unwrap().is_none());

        let current = Arc::new(Source::new("%%\n%tokentype char; %start S; S: 'x';"));
        worker.jobs.send(current.clone()).unwrap();
        let result = worker.results.recv_timeout(timeout).unwrap().unwrap();
        assert!(result.is_empty());
        assert_eq!(current.grammar_start(), Some(2));
    }
}
