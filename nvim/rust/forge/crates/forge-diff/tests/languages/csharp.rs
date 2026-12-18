use forge_diff::comparison::Span;
use forge_diff::test_support::{fixture, standalone};

#[tokio::test]
async fn obsolete_method() {
    let input = fixture("csharp/obsolete_method");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    // A swap can retain either block. The attribute and method must travel together.
    let block = concat!(
        "    /// Forward older clients to the radio channel.\n",
        "    [Obsolete(\"Use Radio\")]\n",
        "    public string Legacy() => Radio();"
    );
    let mut before = false;
    let mut after = false;
    for span in diff.spans() {
        match span {
            Span::Retained(a, b) => {
                before |= input.before[a.bytes.clone()].contains(block);
                after |= input.after[b.bytes.clone()].contains(block);
            }
            Span::Removed(a, _) => before |= input.before[a.bytes.clone()].contains(block),
            Span::Added(b) => after |= input.after[b.bytes.clone()].contains(block),
        }
    }
    assert!(before && after);
}
