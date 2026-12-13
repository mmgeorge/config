use forge_stream::ToolOutputText;
use sha2_stream::{Digest, Sha256};

#[test]
fn rollback_cannot_cross_streams_or_replacements() {
    let mut original = ToolOutputText::from("α");
    let checkpoint = original.stage_append();
    let mut snapshot = original.clone();
    snapshot.push_str("β");
    assert!(!snapshot.restore_append(checkpoint));
    let checkpoint = original.stage_append();
    original.replace("γ");
    assert!(!original.restore_append(checkpoint));
    assert_eq!(original, "γ");
    assert_eq!(serde_json::to_string(&snapshot).unwrap(), "\"αβ\"");
    assert_eq!(
        serde_json::from_str::<ToolOutputText>("\"αβ\"").unwrap(),
        snapshot
    );
}

/// Recover both a partial UTF-8 tail and the hash state after crossing several chunks.
#[test]
fn rejected_append_restores_output_across_sealed_chunks() {
    let prefix = "a".repeat(16_383);
    let mut output = ToolOutputText::from(prefix.as_str());
    let previous = output.stage_append();
    let suffix = "é".repeat(16_384);
    output.push_str(&suffix);
    let snapshot = output.clone();
    assert!(snapshot.chunks().count() > 1);
    let digest = snapshot.digest().to_owned();

    assert!(output.restore_append(previous));
    assert_eq!(output, prefix);
    assert_eq!(output.characters(), prefix.len());
    output.push_str("λ");
    let expected = prefix.clone() + "λ";
    assert_eq!(
        output.digest(),
        hex::encode(Sha256::digest(expected.as_bytes()))
    );
    assert_eq!(snapshot.digest(), digest);
    assert_eq!(snapshot.as_ref(), prefix + &suffix);
}
