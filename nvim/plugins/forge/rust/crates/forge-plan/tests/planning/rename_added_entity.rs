use forge_plan::{EntityReference, PlanError, edit::rename_added_entity, test_fixture};

#[test]
fn rename_updates_owned_entities_flow_references_and_complete_names()
-> forge_plan::error::Result<()> {
    let document = test_fixture("ledger", "Pass PlanDocument to PlanDocumentReader.");

    let renamed = rename_added_entity(&document, "PlanDocument", "Ledger")?;

    assert_eq!(renamed.version, document.version + 1);
    assert_eq!(renamed.entity_changes[0].name, "Ledger");
    assert_eq!(renamed.overview, "Pass Ledger to PlanDocumentReader.");
    assert_eq!(
        renamed.flows[0].source,
        EntityReference::PlannedEntity {
            entity: "Ledger".into()
        }
    );
    assert_eq!(
        renamed.stages[0].tasks[0].files[0].subtasks[0].owned_entities(),
        ["Ledger"]
    );
    Ok(())
}

#[test]
fn rename_rejects_an_existing_destination() {
    let mut document = test_fixture("ledger", "Record the receipt.");
    let mut existing = document.entity_changes[0].clone();
    existing.name = "Receipt".into();
    document.entity_changes.push(existing);

    let error = rename_added_entity(&document, "PlanDocument", "Receipt").unwrap_err();

    assert!(error.to_string().contains("`Receipt` already exists"));
}

#[test]
fn rename_validates_the_resulting_document() {
    let document = test_fixture("ledger", "Record the receipt.");

    let error = rename_added_entity(&document, "PlanDocument", " ").unwrap_err();

    assert!(matches!(error, PlanError::Contract(_)));
}
