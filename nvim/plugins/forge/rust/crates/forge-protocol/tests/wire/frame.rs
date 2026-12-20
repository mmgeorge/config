use tokio::io::{AsyncWriteExt, BufReader};

use forge_protocol::frame::JsonLineReader;

#[tokio::test]
async fn separates_coalesced_frames_and_preserves_utf8_bytes() {
    let encoded = "{\"text\":\"🙂\"}\n{}\nlast".as_bytes();
    let mut reader = JsonLineReader::new(BufReader::with_capacity(1, encoded));
    assert_eq!(
        reader.next_frame().await.unwrap().unwrap(),
        "{\"text\":\"🙂\"}".as_bytes()
    );
    assert_eq!(reader.next_frame().await.unwrap().unwrap(), b"{}");
    assert_eq!(reader.next_frame().await.unwrap().unwrap(), b"last");
    assert!(reader.next_frame().await.unwrap().is_none());
}

#[tokio::test]
async fn cancelled_read_retains_partial_frame() {
    let (mut writer, stream) = tokio::io::duplex(64);
    let mut reader = JsonLineReader::new(BufReader::with_capacity(2, stream));
    writer.write_all(b"part").await.unwrap();
    tokio::select! {
        biased;
        result = reader.next_frame() => panic!("partial frame completed: {result:?}"),
        _ = tokio::task::yield_now() => {}
    }
    writer.write_all(b"ial\n").await.unwrap();
    assert_eq!(reader.next_frame().await.unwrap().unwrap(), b"partial");
}
