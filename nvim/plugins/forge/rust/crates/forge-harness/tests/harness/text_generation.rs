use forge_harness::error::Result;
use forge_harness::session::provider::TextGeneration;

/// Reject model output that could select a different namespace or filesystem path.
#[test]
fn worktree_branch_generation_accepts_only_two_words() -> Result<()> {
    let purpose = TextGeneration::WorktreeBranch;
    assert_eq!(purpose.validate(" Garden-Watering\n")?, "garden-watering");
    for invalid in [
        "../orchard",
        "team/pear-crop",
        "fruit",
        "a-b-c",
        "a-b\nc-d",
        "-b",
        "a-1",
    ] {
        assert!(purpose.validate(invalid).is_err(), "{invalid:?}");
    }
    Ok(())
}
