use forge_spelling::{
    TextCorrectionService,
    contract::{
        ByteRange, CorrectRequest, CorrectionDecision, InitializeRequest, OccurrenceId, ProfileId,
    },
};

#[tokio::test]
async fn bundled_profile_preserves_unicode_and_recognized_words_while_correcting_english() {
    let service = TextCorrectionService::new();
    let profile = service
        .initialize(InitializeRequest {
            profile: ProfileId::try_from("test".to_owned()).unwrap(),
            terminology: vec!["TesstReader".into(), "Wriiter".into(), "ByteGarden".into()],
            assets: None,
        })
        .await
        .unwrap();
    for (context, target, expected) in [
        ("東京 café Ω", "Ω", "Ω"),
        ("東京 café Ω", "東", "東"),
        ("Please café here.", "café", "café"),
        ("Please cafe\u{301} here.", "cafe\u{301}", "cafe\u{301}"),
        ("Please cаfe here.", "cаfe", "cаfe"),
        ("Please don’t here.", "don’t", "don’t"),
        (
            "東京 café Ω Please recieve the package.",
            "recieve",
            "receive",
        ),
        ("Please RECIEVE the package near Ω.", "RECIEVE", "RECEIVE"),
        ("oh ", "oh", "Oh"),
        ("well oh ", "oh", "oh"),
        ("Open bytegardenn ", "bytegardenn", "bytegarden"),
        ("Open bytegardennn ", "bytegardennn", "bytegardennn"),
        ("Please say ah ", "ah", "ah"),
        (
            "Please keep microframeworks ",
            "microframeworks",
            "microframeworks",
        ),
        (
            "Please keep rearchitected ",
            "rearchitected",
            "rearchitected",
        ),
        ("Please dont ", "dont", "don't"),
        ("Since ive ", "ive", "I've"),
        ("ive ", "ive", "I've"),
        ("Please i ", "i", "I"),
        ("testWriter ", "testWriter", "testWriter"),
        ("Check tesstWriter ", "tesstWriter", "testWriter"),
        ("testWrtier ", "testWrtier", "testWriter"),
        ("newTesstWriter.", "newTesstWriter", "newTestWriter"),
        ("teztWriter ", "teztWriter", "teztWriter"),
        ("teztWrtier ", "teztWrtier", "teztWrtier"),
        ("tesstReader ", "tesstReader", "tesstReader"),
        ("testWriiter ", "testWriiter", "testWriiter"),
        ("iWriter ", "iWriter", "iWriter"),
        ("getURL ", "getURL", "getURL"),
    ] {
        let start = context.find(target).unwrap();
        let decision = service
            .correct(CorrectRequest {
                profile: profile.profile.clone(),
                profile_revision: profile.profile_revision.clone(),
                occurrence: OccurrenceId::try_from("occurrence".to_owned()).unwrap(),
                context: context.into(),
                target: ByteRange {
                    start,
                    end: start + target.len(),
                },
                protected: Vec::new(),
            })
            .await
            .unwrap();
        match decision {
            CorrectionDecision::Unchanged { .. } => assert_eq!(target, expected, "{context}"),
            CorrectionDecision::Replace {
                original,
                replacement,
                ..
            } => {
                assert_ne!(target, expected, "{context}");
                assert_eq!(original, target, "{context}");
                assert_eq!(replacement, expected, "{context}")
            }
        }
    }
}
