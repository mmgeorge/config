use forge_output::ToolOutputText;
use sha2_stream::{Digest, Sha256};

#[test]
fn retained_prefixes_leave_each_new_append_contiguous() {
    let mut output = ToolOutputText::default();
    for _ in 0..32_768 {
        let previous = output.clone();
        output.push_str("λ");
        assert_eq!(output.tail_from(previous.len()), Some("λ"));
    }
    let previous = output.clone();
    let fruit = "🍐".repeat(8193);
    output.push_str(&fruit);
    assert_eq!(output.tail_from(previous.len()), Some(fruit.as_str()));
    assert_eq!(output.tail_from(previous.len() + 1), None);
    assert_eq!(previous.len(), 65_536);
}

#[test]
fn multichunk_utf8_snapshot_survives_replacement_and_append() {
    let prefix = "a".repeat(16_383);
    let mut output = ToolOutputText::from(prefix.as_str());
    let suffix = "é".repeat(16_384);
    output.push_str(&suffix);
    let snapshot = output.clone();
    let expected = prefix + &suffix;
    assert_eq!(snapshot.chunks().collect::<String>(), expected);
    assert_eq!(snapshot.len(), expected.len());
    assert_eq!(
        snapshot.digest(),
        hex::encode(Sha256::digest(expected.as_bytes()))
    );

    output.replace("λ");
    output.push_str("β");
    assert_eq!(output, "λβ");
    assert_eq!(
        output.digest(),
        hex::encode(Sha256::digest("λβ".as_bytes()))
    );
    assert_eq!(snapshot.as_ref(), expected);
    assert_eq!(
        snapshot.digest(),
        hex::encode(Sha256::digest(expected.as_bytes()))
    );
}
