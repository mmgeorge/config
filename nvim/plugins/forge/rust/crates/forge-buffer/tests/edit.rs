use forge_buffer::edit::{EditBudget, EditError, EditLimits, EditStore, RegionEdit, SaveOutcome};
use forge_buffer::identity::{DocumentId, EditSequence, RegionId, RegionRevision};

fn store(budget: &EditBudget) -> EditStore {
    let mut store = EditStore::new(
        DocumentId("review".into()),
        EditLimits::default(),
        budget.clone(),
    )
    .unwrap();
    store
        .insert(region(), RegionRevision(0), "old".into())
        .unwrap();
    store
}

fn region() -> RegionId {
    RegionId("body".into())
}

fn change(store: &mut EditStore, text: &str) {
    let snapshot = store.snapshot(&region()).unwrap();
    let edit = RegionEdit {
        document: DocumentId("review".into()),
        region: region(),
        base: snapshot.revision,
        sequence: snapshot.sequence.next().unwrap(),
        text: text.into(),
    };
    store.prepare_capture(vec![edit], &[]).unwrap().commit();
}

#[test]
fn older_save_preserves_newer_local_text() {
    let budget = EditBudget::default();
    let mut store = store(&budget);
    change(&mut store, "submitted");
    let save = store.begin_save(&region()).unwrap().unwrap();
    change(&mut store, "newer");
    store.complete_save(&save, SaveOutcome::Confirmed).unwrap();
    let snapshot = store.snapshot(&region()).unwrap();
    assert!(snapshot.dirty);
    assert_eq!(snapshot.sequence, EditSequence(2));
    assert_eq!((snapshot.text, snapshot.baseline), ("newer", "submitted"));
    assert_eq!(save.text(), "submitted");
    assert_eq!(save.revision(), RegionRevision(1));
    assert_eq!(save.sequence(), EditSequence(1));
    assert_eq!(save.region(), &region());
    assert_eq!(
        store.complete_save(&save, SaveOutcome::Confirmed),
        Err(EditError::UnknownSave)
    );
}

#[test]
fn refresh_invalidates_old_region_revision_and_refuses_dirty_text() {
    let mut store = store(&EditBudget::default());
    assert_eq!(
        store
            .refresh(&region(), RegionRevision(0), "remote".into())
            .unwrap(),
        RegionRevision(1)
    );
    let stale = RegionEdit {
        document: DocumentId("review".into()),
        region: region(),
        base: RegionRevision(0),
        sequence: EditSequence(1),
        text: "stale".into(),
    };
    assert!(matches!(
        store.prepare_capture(vec![stale], &[]),
        Err(EditError::Conflict { .. })
    ));
    change(&mut store, "local");
    assert!(matches!(
        store.refresh(&region(), RegionRevision(2), "remote".into()),
        Err(EditError::Conflict { .. })
    ));
    assert_eq!(store.snapshot(&region()).unwrap().text, "local");
}

#[test]
fn conflicts_and_stale_sequences_never_change_a_field() {
    let mut store = store(&EditBudget::default());
    let edit = |region: &str, base, sequence, text: &str| RegionEdit {
        document: DocumentId("review".into()),
        region: RegionId(region.into()),
        base: RegionRevision(base),
        sequence: EditSequence(sequence),
        text: text.into(),
    };
    store
        .prepare_capture(vec![edit("body", 0, 4, "accepted")], &[])
        .unwrap()
        .commit();
    let stale = || EditError::StaleSequence {
        current: EditSequence(4),
    };
    for (rejected, expected) in [
        (
            edit("body", 0, 5, "conflicting"),
            EditError::Conflict {
                current: RegionRevision(1),
            },
        ),
        (edit("body", 1, 4, "replayed"), stale()),
        (edit("body", 1, 3, "older"), stale()),
        (edit("missing", 1, 5, "unknown"), EditError::UnknownRegion),
        (
            edit("body", 1, 0, "invalid"),
            EditError::Invalid("local edit sequence must be positive"),
        ),
    ] {
        assert_eq!(
            store.prepare_capture(vec![rejected], &[]).err(),
            Some(expected)
        );
    }
    let snapshot = store.snapshot(&region()).unwrap();
    assert_eq!((snapshot.text, snapshot.baseline), ("accepted", "old"));
    assert_eq!(snapshot.revision, RegionRevision(1));
    assert_eq!(snapshot.sequence, EditSequence(4));
}
