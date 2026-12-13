use forge_diff::raw::{PatchError, RawDiff, compute_hunks, patch_body};
use forge_syntax::source::{Representation, SourcePair, SourceVersion};

fn pair(old: &[u8], new: &[u8], representation: Representation) -> SourcePair {
    SourcePair {
        old: SourceVersion::new(old.to_vec(), representation).unwrap(),
        new: SourceVersion::new(new.to_vec(), representation).unwrap(),
    }
}

fn reconstruct(diff: &RawDiff, reverse: bool) -> Vec<u8> {
    let source = if reverse {
        &diff.source().new
    } else {
        &diff.source().old
    };
    let target = if reverse {
        &diff.source().old
    } else {
        &diff.source().new
    };
    let mut output = source.bytes().to_vec();
    for hunk in diff.hunks().iter().rev() {
        let (removed, inserted) = if reverse {
            (&hunk.new_bytes, &hunk.old_bytes)
        } else {
            (&hunk.old_bytes, &hunk.new_bytes)
        };
        output.splice(
            removed.clone(),
            target.bytes()[inserted.clone()].iter().copied(),
        );
    }
    output
}

#[test]
fn applying_and_reversing_raw_hunks_reconstruct_exact_canonical_bytes() {
    let mut fixture = vec![Vec::new()];
    for first in [b"a\n".as_slice(), b"a\r\n", "🙂\n".as_bytes(), b"\n"] {
        for last in [b"".as_slice(), b"a", b"b\r", b"b\n", b"b\r\n"] {
            fixture.push([first, last].concat());
        }
    }
    for old in &fixture {
        for new in &fixture {
            let diff = compute_hunks(pair(old, new, Representation::GitCanonical));
            assert_eq!(
                forge_diff::raw::compute_counts(diff.source()),
                diff.line_counts()
            );
            assert_eq!(reconstruct(&diff, false), *new);
            assert_eq!(reconstruct(&diff, true), *old);
            for adjacent in diff.hunks().windows(2) {
                assert!(adjacent[0].old_bytes.end <= adjacent[1].old_bytes.start);
                assert!(adjacent[0].new_bytes.end <= adjacent[1].new_bytes.start);
            }
        }
    }
}

#[test]
fn patch_bodies_preserve_crlf_and_missing_final_newline_markers() {
    let diff = compute_hunks(pair(
        b"before\r\nlast",
        b"after\r\nfinal",
        Representation::GitCanonical,
    ));
    assert_eq!(diff.hunks().len(), 1);
    assert_eq!(patch_body(&diff, diff.hunks()[0].id).unwrap().bytes,
        b"-before\r\n-last\n\\ No newline at end of file\n+after\r\n+final\n\\ No newline at end of file\n");
    let newline_only = compute_hunks(pair(b"same", b"same\n", Representation::GitCanonical));
    assert_eq!(newline_only.hunks().len(), 1);
    assert_eq!(reconstruct(&newline_only, false), b"same\n");
}

#[test]
fn patch_body_rejects_foreign_hunks_and_noncanonical_sources() {
    let first = compute_hunks(pair(b"old", b"new", Representation::GitCanonical));
    let other = compute_hunks(pair(b"old", b"different", Representation::GitCanonical));
    assert_eq!(
        patch_body(&other, first.hunks()[0].id),
        Err(PatchError::UnknownHunk)
    );
    for representation in [Representation::Raw, Representation::DisplayOnly] {
        let diff = compute_hunks(pair(b"old", b"new", representation));
        assert_eq!(
            patch_body(&diff, diff.hunks()[0].id),
            Err(PatchError::NonCanonicalSource)
        );
        assert_ne!(diff.hunks()[0].id, first.hunks()[0].id);
    }
    let repeated = compute_hunks(pair(b"old", b"new", Representation::GitCanonical));
    assert_eq!(first.hunks(), repeated.hunks());
}

#[test]
fn identical_bytes_across_representations_have_no_hunks() {
    let raw = SourceVersion::new(b"same\n".to_vec(), Representation::Raw).unwrap();
    for representation in [Representation::GitCanonical, Representation::DisplayOnly] {
        let converted = SourceVersion::new(b"same\n".to_vec(), representation).unwrap();
        let comparison = compute_hunks(SourcePair {
            old: raw.clone(),
            new: converted,
        });
        assert!(comparison.hunks().is_empty());
    }
}
