use std::fs::File;
use std::io::{self, BufReader, Read, Seek};
use std::path::Path;
use std::process::{ChildStdin, Stdio};
use std::sync::mpsc::{self, Receiver, RecvTimeoutError};
use std::thread;
use std::time::{Duration, Instant};

use lsp_server::{Message, Notification, Request, RequestId};
use serde_json::Value;

use super::super::{ChildProcess, Suite, TestResult};

pub const RESPONSE_TIMEOUT: Duration = Duration::from_secs(30);

pub struct Client {
    child: ChildProcess,
    stdin: ChildStdin,
    stderr: File,
    messages: Receiver<io::Result<Message>>,
    next_id: i32,
}

impl Client {
    pub fn start(suite: &Suite, cwd: &Path) -> TestResult<Self> {
        let stderr = tempfile::tempfile()?;
        let mut child = ChildProcess(
            suite
                .command(&suite.lsp, cwd)
                .stdin(Stdio::piped())
                .stdout(Stdio::piped())
                .stderr(stderr.try_clone()?)
                .spawn()?,
        );
        let stdin = child.0.stdin.take().expect("server stdin is piped");
        let mut stdout = BufReader::new(child.0.stdout.take().expect("server stdout is piped"));
        let (sender, messages) = mpsc::channel();
        thread::spawn(move || {
            loop {
                match Message::read(&mut stdout) {
                    Ok(Some(message)) => {
                        if sender.send(Ok(message)).is_err() {
                            break;
                        }
                    }
                    Ok(None) => break,
                    Err(error) => {
                        let _ = sender.send(Err(error));
                        break;
                    }
                }
            }
        });
        Ok(Self {
            child,
            stdin,
            stderr,
            messages,
            next_id: 1,
        })
    }

    pub fn request(&mut self, method: &str, params: Value) -> TestResult<Value> {
        let id = RequestId::from(self.next_id);
        self.next_id += 1;
        self.send(Request::new(id.clone(), method.to_owned(), params).into())?;
        let response = self
            .await_message(RESPONSE_TIMEOUT, |message| match message {
                Message::Response(response) if response.id == id => Some(response),
                _ => None,
            })?
            .ok_or_else(|| format!("Timed out waiting for {method}"))?;
        if let Some(error) = response.error {
            return Err(format!("{method} returned an error: {error:?}").into());
        }
        Ok(response.result.unwrap_or(Value::Null))
    }

    pub fn notify(&mut self, method: &str, params: Value) -> TestResult {
        self.send(Notification::new(method.to_owned(), params).into())
    }

    fn send(&mut self, message: Message) -> TestResult {
        message.write(&mut self.stdin)?;
        Ok(())
    }

    pub fn diagnostics(&mut self, uri: &str, timeout: Duration) -> TestResult<Option<Vec<Value>>> {
        self.await_message(timeout, |message| {
            let Message::Notification(notification) = message else {
                return None;
            };
            if notification.method != "textDocument/publishDiagnostics"
                || notification.params["uri"] != uri
            {
                return None;
            }
            notification.params["diagnostics"].as_array().cloned()
        })
    }

    fn await_message<T>(
        &mut self,
        timeout: Duration,
        mut select: impl FnMut(Message) -> Option<T>,
    ) -> TestResult<Option<T>> {
        let deadline = Instant::now() + timeout;
        loop {
            let remaining = deadline.saturating_duration_since(Instant::now());
            if remaining.is_zero() {
                return Ok(None);
            }
            match self.messages.recv_timeout(remaining) {
                Ok(message) => {
                    if let Some(value) = select(message?) {
                        return Ok(Some(value));
                    }
                }
                Err(RecvTimeoutError::Timeout) => return Ok(None),
                Err(RecvTimeoutError::Disconnected) => {
                    return Err(format!(
                        "Language server closed stdout: {}",
                        read_stderr(&mut self.stderr)?
                    )
                    .into());
                }
            }
        }
    }

    pub fn finish(mut self) -> TestResult {
        self.request("shutdown", Value::Null)?;
        self.notify("exit", Value::Null)?;
        drop(self.stdin);
        let status = self.child.wait(RESPONSE_TIMEOUT)?;
        if !status.success() {
            return Err(format!(
                "Language server exited with {status}: {}",
                read_stderr(&mut self.stderr)?
            )
            .into());
        }
        Ok(())
    }
}

fn read_stderr(stream: &mut File) -> io::Result<String> {
    stream.rewind()?;
    let mut content = String::new();
    stream.read_to_string(&mut content)?;
    Ok(content)
}
