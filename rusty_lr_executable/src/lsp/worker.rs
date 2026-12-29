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
    jobs: Sender<Arc<Source>>,
    results: Receiver<Vec<Diagnostic>>,
}

impl Worker {
    pub fn new(jobs: Sender<Arc<Source>>, results: Receiver<Vec<Diagnostic>>) -> Self {
        Self { jobs, results }
    }

    pub fn spawn() -> std::io::Result<Self> {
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
                    if output.send(compile_diagnostics(&source)).is_err() {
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
                    publish_diagnostics(connection, documents.finish(diagnostics))?;
                }
                recv(timer) -> _ => {}
            }
        }
    }
}
