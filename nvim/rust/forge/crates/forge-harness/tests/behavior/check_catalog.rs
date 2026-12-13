use anyhow::Result;
use forge_checks::{
    ChangeInventory,
    explicit::{Invocation, Operation, Selector},
};
use forge_harness::{
    Harness,
    checks::{Builtin, CheckSelection, Definition, RunRequest},
};

#[test]
fn exclusions_change_selection_without_changing_the_authored_digest() -> Result<()> {
    let web = Definition::for_builtin("web", Builtin::Vitest)?;
    let core = Definition::for_builtin("core", Builtin::RustNextest)?;
    let catalog = || Harness::in_memory().check(web.clone()).check(core.clone());
    let invocation = Invocation {
        check: "web".into(),
        operation: Operation::Run,
        select: Selector::File {
            path: "src/app.test.ts".into(),
        },
    };
    let request = RunRequest::from(invocation.clone());
    let enabled = catalog().build()?;
    let checks = enabled.checks();
    let selected = request.selections(&checks.config, &ChangeInventory::Untracked)?;
    assert_eq!(selected["web"], CheckSelection::Explicit { invocation });

    let ignored = catalog().ignore_check("web").build()?;
    let filtered = ignored.checks();
    assert_eq!(checks.digest, filtered.digest);
    assert!(filtered.config.test_target("web").is_err());
    assert!(
        request
            .selections(&filtered.config, &ChangeInventory::Untracked)
            .is_err()
    );
    assert!(filtered.config.test_target("core").is_ok());
    Ok(())
}

#[test]
fn exclusions_cannot_hide_an_ambiguous_check_definition() -> Result<()> {
    let result = Harness::in_memory()
        .check(Definition::for_builtin("test", Builtin::Vitest)?)
        .check(Definition::for_builtin("test", Builtin::RustNextest)?)
        .ignore_check("test")
        .build();
    assert!(result.is_err_and(|error| error.to_string().contains("duplicate check name")));
    Ok(())
}
