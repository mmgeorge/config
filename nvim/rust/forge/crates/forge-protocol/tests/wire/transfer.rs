use forge_protocol::{MAX_SNAPSHOT_PART_BYTES, transfer::JsonTransfer};

/// Preserve exact chunk boundaries and multibyte content beyond one wire frame.
#[test]
fn oversized_json_uses_full_chunks_and_preserves_utf8() {
    let source = "\u{03bb}\u{1f642}".repeat(forge_protocol::MAX_FRAME_BYTES / 4);
    let transfer = JsonTransfer::new(&source).unwrap();
    assert!(transfer.total_bytes() > forge_protocol::MAX_FRAME_BYTES);
    let expected_count = transfer.part_count();
    let mut encoded = String::new();
    let mut actual_count = 0;
    for part in transfer {
        assert_eq!(part.sequence, actual_count);
        assert!(part.payload.len() <= MAX_SNAPSHOT_PART_BYTES);
        if actual_count + 1 < expected_count {
            assert!(part.payload.len() >= MAX_SNAPSHOT_PART_BYTES - 3);
        }
        assert!(forge_protocol::outbound::encode(&part, forge_protocol::MAX_FRAME_BYTES).is_ok());
        encoded.push_str(&part.payload);
        actual_count += 1;
    }
    assert_eq!(actual_count, expected_count);
    assert_eq!(serde_json::from_str::<String>(&encoded).unwrap(), source);
}
