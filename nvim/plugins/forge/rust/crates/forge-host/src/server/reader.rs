use {
  crate::{error::Result, router::IncomingRequest},
  std::io::{self, Cursor, Read},
  tokio::{
    io::{AsyncBufRead, AsyncBufReadExt, Split},
    sync::mpsc,
  },
  tokio_util::io::StreamReader,
};

/// Read editor requests across arbitrary input chunks and cancelled reads.
pub(super) struct RequestReader {
  messages: Split<Box<dyn AsyncBufRead + Unpin + Send>>,
}

impl RequestReader {
  // A blocked stdin read must outlive Tokio shutdown without holding up process exit.
  pub(super) fn stdin() -> io::Result<Self> {
    let (sender, mut receiver) = mpsc::channel(2);
    std::thread::Builder::new()
      .name("forge-input".into())
      .spawn(move || read_stdin(sender))?;
    let chunks = futures_util::stream::poll_fn(move |cx| receiver.poll_recv(cx));
    Ok(Self::new(StreamReader::new(chunks)))
  }

  pub(super) fn new(input: impl AsyncBufRead + Unpin + Send + 'static) -> Self {
    let input: Box<dyn AsyncBufRead + Unpin + Send> = Box::new(input);
    Self { messages: input.split(b'\n') }
  }

  /// A malformed message consumes only its own segment. An I/O error ends the connection.
  pub(super) async fn next_request(&mut self) -> Result<Option<IncomingRequest>> {
    let Some(bytes) = self.messages.next_segment().await? else {
      return Ok(None);
    };
    let request: IncomingRequest = forge_protocol::codec::from_slice(&bytes)?;
    if request.request.method != "host.transport.consumed" {
      request.log(bytes.len());
    }
    Ok(Some(request))
  }
}

fn read_stdin(sender: mpsc::Sender<io::Result<Cursor<Vec<u8>>>>) {
  let mut input = io::stdin();
  loop {
    let mut bytes = vec![0; 64 * 1024];
    match input.read(&mut bytes) {
      Ok(0) => break,
      Ok(count) => {
        bytes.truncate(count);
        if sender.blocking_send(Ok(Cursor::new(bytes))).is_err() {
          break;
        }
      },
      Err(error) if error.kind() == io::ErrorKind::Interrupted => continue,
      Err(error) => {
        let _ = sender.blocking_send(Err(error));
        break;
      },
    }
  }
}
