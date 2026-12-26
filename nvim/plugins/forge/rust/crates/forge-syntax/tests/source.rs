use forge_syntax::source::{Representation, SourceVersion};

#[test]
fn identical_bytes_in_distinct_representations_have_distinct_analysis_identities() {
    let raw = SourceVersion::new(b"same\n".to_vec(), Representation::Raw).unwrap();
    for representation in [Representation::GitCanonical, Representation::DisplayOnly] {
        let converted = SourceVersion::new(b"same\n".to_vec(), representation).unwrap();
        assert_eq!(
            raw.identity().content_hash,
            converted.identity().content_hash
        );
        assert_ne!(raw.identity(), converted.identity());
    }
}
