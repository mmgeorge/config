use forge_checks::{
    ChangeInventory,
    explicit::{Invocation, Operation, Selector},
};
use forge_harness::Harness;
use forge_harness::error::Result;
use forge_harness::session::checks::{Builtin, CheckSelection, Definition, RunRequest};

#[test]
fn cargo_checks_admit_package_scope_without_widening_file_requests() -> Result<()> {
    let mut harness = Harness::in_memory();
    for (name, builtin) in [("types", Builtin::RustCheck), ("lint", Builtin::RustClippy)] {
        harness = harness.check(Definition::for_builtin(name, builtin)?);
    }
    let host = harness.build()?;
    let checks = host.checks();
    for definition in checks.explicit.as_ref().unwrap() {
        let name = definition.name();
        let select = |select| -> Result<_> {
            let invocation = Invocation {
                check: name.into(),
                operation: Operation::Check,
                select,
            };
            definition.validate_invocation(&invocation)?;
            RunRequest::from(invocation)
                .selections(&checks.config, &ChangeInventory::Untracked)
                .map_err(Into::into)
        };
        let package = Selector::Package {
            package: "forge-checks".into(),
        };
        assert!(matches!(
            &select(package.clone())?[name],
            CheckSelection::Explicit { invocation } if invocation.select == package
        ));
        assert!(
            select(Selector::File(
                forge_checks::explicit::FileSelection::Single {
                    path: "src/lib.rs".into()
                }
            ))
            .is_err()
        );
    }
    Ok(())
}

#[test]
fn exclusions_change_selection_without_changing_the_authored_digest() -> Result<()> {
    let web = Definition::for_builtin("web", Builtin::Vitest)?;
    let core = Definition::for_builtin("core", Builtin::RustNextest)?;
    let catalog = || Harness::in_memory().check(web.clone()).check(core.clone());
    let invocation = Invocation {
        check: "web".into(),
        operation: Operation::Run,
        select: Selector::File(forge_checks::explicit::FileSelection::Single {
            path: "src/app.test.ts".into(),
        }),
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
