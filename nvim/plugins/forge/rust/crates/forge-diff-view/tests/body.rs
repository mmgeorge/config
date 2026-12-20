use forge_diff_view::cursor::{DisplayCursor};
use forge_diff::source::DocumentPair;
use forge_diff::test_support::retain;

use forge_diff::body::BodyKind;
use forge_diff::{ChunkLimits, DisplayState};
use forge_syntax::source::{Representation, SourceVersion};

#[test]
fn full_file_preview_delivers_every_line_beyond_former_cutoff_without_losing_raw_actions() {
    for kind in [BodyKind::Added, BodyKind::Deleted] {
        for line_count in [0, 1000, 1001] {
            for final_newline in [false, true] {
                let mut content = b"line\n".repeat(line_count);
                if !final_newline && !content.is_empty() {
                    content.pop();
                }
                let (old, new) = if kind == BodyKind::Added {
                    (Vec::new(), content)
                } else {
                    (content, Vec::new())
                };
                let raw = retain(DocumentPair::Both(
                    SourceVersion::new(old, Representation::GitCanonical).unwrap(),
                    SourceVersion::new(new, Representation::GitCanonical).unwrap(),
                ).exact());
                let original = raw.hunks().to_vec();
                let mut cursor = DisplayCursor::new(raw.clone(), 3);
                {
                    let mut delivered = 0;
                    for iteration in 0..10 {
                        let chunk = cursor.next_rows(ChunkLimits::default());
                        delivered += chunk.rows.len();
                        if chunk.state == DisplayState::Complete {
                            break;
                        }
                        if line_count > 0 {
                            assert!(
                                !raw.patch(&[raw.hunks()[0].id])
                                    .unwrap()
                                    .bytes
                                    .is_empty()
                            );
                        }
                        assert_eq!(chunk.state, DisplayState::More);
                        assert!(iteration < 9);
                    }
                    assert_eq!(delivered, line_count);
                }
                assert_eq!(raw.hunks(), original);
            }
        }
    }
}
