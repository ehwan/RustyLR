//! Private stdio connection. Never relay server-initiated requests or
//! notifications to the editor (including publishDiagnostics).
use super::{Config, file_uri};
use crossbeam_channel::{Receiver, bounded};
use lsp_server::{Message, Notification, Request, Response};
use serde_json::{Value, json};
use std::{
    io::{self, BufReader},
    path::{Path, PathBuf},
    process::{Child, ChildStdin, Command, Stdio},
    sync::{
        Arc, Mutex,
        atomic::{AtomicBool, Ordering},
    },
    thread,
    time::{Duration, Instant},
};

// The event loop must be able to interrupt even a blocked stdin write.
// Registration and shutdown take the same lock so a racing spawn cannot
// leave a child behind.
#[derive(Default)]
pub(super) struct Process {
    pub stopped: AtomicBool,
    child: Mutex<Option<Child>>,
}

impl Process {
    pub fn shutdown(&self) {
        self.stopped.store(true, Ordering::Release);
        self.terminate();
    }

    fn terminate(&self) {
        if let Some(mut child) = self.child.lock().unwrap().take() {
            let _ = child.kill();
            let _ = child.wait();
        }
    }
}

pub(super) struct Client {
    process: Arc<Process>,
    pub version: i32,
    pub dirty: bool,
    input: ChildStdin,
    output: Receiver<Message>,
    id: i32,
    ready: bool,
    pub pull: bool,
    pub manifest: Option<PathBuf>,
    pub active: Option<String>,
}

impl Drop for Client {
    fn drop(&mut self) {
        self.process.terminate();
    }
}

impl Client {
    pub fn start(
        config: &Config,
        manifest: Option<&Path>,
        process: Arc<Process>,
    ) -> io::Result<Self> {
        // A detached file only needs a VFS identity. Do not create a crate,
        // a scratch directory or a persistent Cargo target for the editor.
        let root = manifest.and_then(Path::parent);
        let root_uri = root.map(file_uri).transpose()?;
        let folders = root_uri
            .iter()
            .map(|uri| json!({"uri":uri,"name":"RustyLR"}))
            .collect::<Vec<_>>();
        let detached = if root.is_none() {
            vec![config.detached_file()]
        } else {
            Vec::new()
        };
        let mut child = Command::new(&config.command)
            .current_dir(root.unwrap_or(&config.root))
            // Even metadata queries can invoke configured compiler wrappers.
            .env("RUSTC_WRAPPER", "")
            .env("RUSTC_WORKSPACE_WRAPPER", "")
            .env("RUSTUP_AUTO_INSTALL", "0")
            .env("CARGO_NET_OFFLINE", "true")
            .env("CARGO_CACHE_RUSTC_INFO", "0")
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .spawn()?;
        let input = child.stdin.take().unwrap();
        let mut reader = BufReader::new(child.stdout.take().unwrap());
        let (tx, output) = bounded(64);
        {
            let mut running = process.child.lock().unwrap();
            if process.stopped.load(Ordering::Acquire) {
                let _ = child.kill();
                let _ = child.wait();
                return Err(io::Error::other("shutting down"));
            }
            *running = Some(child);
        }
        let mut client = Self {
            process,
            version: 0,
            dirty: false,
            input,
            output,
            id: 0,
            ready: false,
            pull: false,
            manifest: manifest.map(Path::to_owned),
            active: None,
        };
        thread::Builder::new()
            .name("rust-analyzer reader".into())
            .spawn(move || {
                while let Ok(Some(msg)) = Message::read(&mut reader) {
                    if matches!(&msg, Message::Notification(n) if n.method != "experimental/serverStatus") {
                        continue;
                    }
                    if tx.send(msg).is_err() {
                        break;
                    }
                }
            })?;
        let init = client.request(
            "initialize",
            json!({
                "processId":std::process::id(), "rootUri":root_uri,
                "workspaceFolders":folders,
                "capabilities":{
                    "experimental":{"serverStatusNotification":true},
                    "general":{"positionEncodings":["utf-16"]},
                    "textDocument":{"diagnostic":{"dynamicRegistration":false},
                        "definition":{"linkSupport":true},"hover":{"contentFormat":["markdown"]}}
                },
                "initializationOptions":{
                    "detachedFiles":detached,
                    "checkOnSave":false, "cachePriming":{"enable":false},
                    "cargo":{"buildScripts":{"enable":false},"metadataExtraArgs":["--locked","--offline"]},
                    "procMacro":{"enable":false},
                    "diagnostics":{"enable":true,"experimental":{"enable":true}}
                }
            }),
        )?;
        if init["capabilities"]["positionEncoding"]
            .as_str()
            .is_some_and(|e| e != "utf-16")
        {
            return Err(io::Error::other("rust-analyzer did not negotiate UTF-16"));
        }
        client.pull = init["capabilities"]["diagnosticProvider"].is_object();
        client.notify("initialized", json!({}))?;
        Ok(client)
    }

    // Opening the buffer first lets rust-analyzer see an unsaved detached
    // file while loading its sysroot, including for the very first hover.
    pub fn wait_ready(&mut self) -> io::Result<()> {
        let deadline = Instant::now() + Duration::from_secs(30);
        while !self.ready {
            self.read(deadline)?;
        }
        Ok(())
    }

    pub fn notify(&mut self, method: &str, params: Value) -> io::Result<()> {
        Message::from(Notification::new(method.into(), params)).write(&mut self.input)
    }

    fn read(&mut self, deadline: Instant) -> io::Result<Option<Response>> {
        if Instant::now() >= deadline {
            return Err(io::ErrorKind::TimedOut.into());
        }
        let msg = self.output.recv_deadline(deadline).map_err(|e| {
            if e.is_timeout() {
                io::ErrorKind::TimedOut
            } else {
                io::ErrorKind::BrokenPipe
            }
        })?;
        match msg {
            Message::Response(r) => return Ok(Some(r)),
            Message::Request(r) => {
                Message::from(Response::new_err(
                    r.id,
                    -32601,
                    "Unsupported client request".into(),
                ))
                .write(&mut self.input)?;
            }
            Message::Notification(n) if n.method == "experimental/serverStatus" => {
                self.ready = n.params["quiescent"] == true;
            }
            _ => {}
        }
        Ok(None)
    }

    pub fn request(&mut self, method: &str, params: Value) -> io::Result<Value> {
        // Closing the preceding overlay can invalidate the first query in
        // the new module. Only retry cancellation within this serial request.
        for retry in 0..=2 {
            self.id += 1;
            let id = self.id.into();
            Message::from(Request::new(id, method.into(), &params)).write(&mut self.input)?;
            let deadline = Instant::now() + Duration::from_secs(8);
            loop {
                let reply = match self.read(deadline) {
                    Err(e) if method != "initialize" && e.kind() == io::ErrorKind::TimedOut => {
                        self.notify("$/cancelRequest", json!({"id": self.id}))?;
                        return Ok(Value::Null);
                    }
                    other => other?,
                };
                if let Some(r) = reply
                    && r.id == self.id.into()
                {
                    if let Some(e) = r.error {
                        if retry < 2 && matches!(e.code, -32802..=-32800) {
                            break;
                        }
                        if method == "initialize" {
                            return Err(io::Error::other(e.message));
                        }
                        return Ok(Value::Null);
                    }
                    return Ok(r.result.unwrap_or_default());
                }
            }
        }
        Ok(Value::Null)
    }
}
