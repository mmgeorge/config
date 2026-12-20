use forge_syntax::source::{Representation, SourceError, SourceVersion};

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

#[test]
fn acquisition_claims_must_match_exact_content_and_newline_state() {
    let source = SourceVersion::new(b"a\r\n".to_vec(), Representation::GitCanonical).unwrap();
    SourceVersion::from_declared(source.bytes().to_vec(), source.identity(), source.newline())
        .unwrap();
    let mut wrong_identity = source.identity();
    wrong_identity.content_hash[0] ^= 1;
    assert!(matches!(
        SourceVersion::from_declared(source.bytes().to_vec(), wrong_identity, source.newline()),
        Err(SourceError::InconsistentIdentity)
    ));
    let mut wrong_newline = source.newline();
    wrong_newline.has_final_newline = false;
    assert!(matches!(
        SourceVersion::from_declared(source.bytes().to_vec(), source.identity(), wrong_newline),
        Err(SourceError::InconsistentMetadata)
    ));
}

#[test]
fn invalid_utf8_retains_the_decoder_error_as_its_source() {
    let error = SourceVersion::new(vec![0xff], Representation::Raw).unwrap_err();
    assert!(matches!(error, SourceError::UnsupportedEncoding(_)));
    assert!(std::error::Error::source(&error).is_some());
}
