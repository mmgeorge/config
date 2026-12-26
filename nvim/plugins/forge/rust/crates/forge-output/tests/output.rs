use forge_output::ToolOutputText;
use sha2_stream::{Digest, Sha256};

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
