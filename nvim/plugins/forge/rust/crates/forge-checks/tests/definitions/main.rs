mod configuration;
mod discovery;

use forge_checks::error::Result;
use forge_checks::explicit::{
    BoundInvocation, Builtin, CaseAddress, Command, Definition, Invocation, Mapping, Mappings, Operation, Selector,
    SelectorType,
};
use forge_checks::{
    CheckCategory,
    adapter::{AdapterConfig, CargoOptions, CargoTarget},
};
use std::path::Path;

use serde::Serialize;

#[derive(Serialize)]
struct SetupStep {
    directory: Option<&'static str>,
    argv: Vec<&'static str>,
}

/// Reject setup commands that could escape the workspace or fail at process creation.
#[test]
fn before_commands_reject_invalid_executables_and_directories() {
    #[derive(Serialize)]
    struct ProjectCheck {
        name: &'static str,
        builtin: Builtin,
        before: [SetupStep; 1],
    }
    for step in [
        SetupStep {
            directory: None,
            argv: vec![],
        },
        SetupStep {
            directory: Some("../outside"),
            argv: vec!["pnpm"],
        },
        SetupStep {
            directory: None,
            argv: vec!["pnpm", "\0"],
        },
    ] {
        let check = ProjectCheck {
            name: "core-vitest",
            builtin: Builtin::Vitest,
            before: [step],
        };
        let error = configuration::read_definition(check).unwrap_err();
        assert!(error.to_string().contains("core-vitest: before step 1"));
    }
}

/// An explicit group overrides the default Cargo serialization group.
#[test]
fn serial_group_overrides_the_builtin_default() -> Result<()> {
    #[derive(Serialize)]
    struct Grouped {
        #[serde(flatten)]
        check: Definition,
        serial_group: &'static str,
    }
    for (check, default_group) in [
        (
            configuration::builtin_check("tests", Builtin::RustNextest)?,
            Some("cargo"),
        ),
        (
            configuration::builtin_check("tests", Builtin::Vitest)?,
            None,
        ),
        (
            configuration::builtin_check("format", Builtin::RustFormat)?,
            None,
        ),
        (
            configuration::builtin_check("build", Builtin::RustBuild)?,
            Some("cargo"),
        ),
        (
            Definition::build("build", vec!["cargo".into(), "build".into()])?,
            None,
        ),
    ] {
        assert_eq!(check.serial_group(), default_group);
        let grouped = |serial_group| -> Result<Definition> {
            configuration::read_definition(Grouped {
                check: check.clone(),
                serial_group,
            })
        };
        assert_eq!(grouped("custom")?.serial_group(), Some("custom"));
        assert!(!grouped("cargo")?.shares_test_workers());
        assert_eq!(
            check.shares_test_workers(),
            check.builtin() == Some(Builtin::RustNextest)
        );
        assert!(grouped(" ").is_err());
    }
    Ok(())
}

/// Bind one package without passing --workspace or changing the authored check.
#[test]
fn cargo_checks_narrow_the_workspace_only_for_package_selection() -> Result<()> {
    for (builtin, category) in [
        (Builtin::RustCheck, CheckCategory::TypeCheck),
        (Builtin::RustClippy, CheckCategory::Lint),
    ] {
        let definition = configuration::builtin_check("analysis", builtin)?;
        assert_eq!(definition.category(), category);
        assert_eq!(definition.serial_group(), Some("cargo"));
        let capabilities = definition.capabilities();
        assert_eq!(
            capabilities.contains_key(&Operation::Fix),
            builtin == Builtin::RustClippy
        );
        let selectors = capabilities[&Operation::Check]
            .iter()
            .map(|item| item.selector)
            .collect::<Vec<_>>();
        assert_eq!(selectors, [SelectorType::All, SelectorType::Package]);
        let mut invocation = Invocation {
            check: "analysis".into(),
            operation: Operation::Check,
            select: Selector::Package {
                package: "forge-checks".into(),
            },
        };
        let preview = definition.template(&invocation)?;
        assert!(preview.contains("--package forge-checks"));
        assert!(!preview.contains("--workspace"));
        invocation.select = Selector::All;
        assert!(definition.template(&invocation)?.contains("--workspace"));
        invocation.operation = Operation::Fix;
        if builtin == Builtin::RustClippy {
            assert!(
                definition
                    .template(&invocation)?
                    .contains("--workspace --fix")
            );
        } else {
            assert!(definition.validate_invocation(&invocation).is_err());
        }
        invocation.operation = Operation::Check;
        invocation.select = Selector::File(forge_checks::explicit::FileSelection::Single {
            path: "src/lib.rs".into(),
        });
        assert!(definition.validate_invocation(&invocation).is_err());
        invocation.select = Selector::Package {
            package: "forge-*".into(),
        };
        assert!(definition.validate_invocation(&invocation).is_err());
    }
    Ok(())
}

#[derive(Serialize)]
struct CargoCheck<T = CargoOptions> {
    name: &'static str,
    builtin: Builtin,
    cargo: T,
}

/// Keep the saved exclusion and target groups in both Clippy operations.
#[test]
fn scoped_clippy_never_replaces_exclusions_with_a_package() -> Result<()> {
    let definition = configuration::read_definition(CargoCheck {
        name: "lint",
        builtin: Builtin::RustClippy,
        cargo: CargoOptions {
            workspace: true,
            exclude: vec!["vendor-parser".into()],
            targets: Some(vec![CargoTarget::Lib, CargoTarget::Bins]),
            ..Default::default()
        },
    })?;
    for operation in [Operation::Check, Operation::Fix] {
        let request = Invocation {
            check: "lint".into(),
            operation,
            select: Selector::All,
        };
        assert!(
            definition
                .template(&request)?
                .contains("--workspace --exclude vendor-parser --lib --bins")
        );
        assert_eq!(definition.capabilities()[&operation].len(), 1);
    }
    assert!(
        definition
            .cargo_config(&Selector::Package {
                package: "vendor-parser".into()
            })
            .is_err()
    );
    Ok(())
}

/// Reject configuration mistakes that could cause Cargo to expand the intended scope.
#[test]
fn scoped_clippy_requires_unambiguous_targets_and_packages() {
    for cargo in [
        CargoOptions {
            exclude: vec!["vendor".into()],
            ..Default::default()
        },
        CargoOptions {
            packages: Some(vec![]),
            ..Default::default()
        },
        CargoOptions {
            targets: Some(vec![]),
            ..Default::default()
        },
        CargoOptions {
            targets: Some(vec![CargoTarget::Lib]),
            all_targets: true,
            ..Default::default()
        },
        CargoOptions {
            workspace: true,
            exclude: vec!["vendor*".into()],
            ..Default::default()
        },
    ] {
        assert!(
            configuration::read_definition(CargoCheck {
                name: "lint",
                builtin: Builtin::RustClippy,
                cargo,
            })
            .is_err()
        );
    }
}

/// Keep package scope in the default operation and offer single-file checks and fixes.
#[test]
fn scoped_formatter_supports_only_all_and_file() -> Result<()> {
    #[derive(Serialize)]
    struct FormatScope {
        packages: Vec<&'static str>,
    }
    let definition = configuration::read_definition(CargoCheck {
        name: "fmt",
        builtin: Builtin::RustFormat,
        cargo: FormatScope {
            packages: vec!["notes-core", "notes-cli"],
        },
    })?;
    for operation in [Operation::Check, Operation::Fix] {
        let mut request = Invocation {
            check: "fmt".into(),
            operation,
            select: Selector::All,
        };
        assert_eq!(
            definition.template(&request)?,
            "cargo fmt --package notes-core --package notes-cli"
        );
        request.select = Selector::File(forge_checks::explicit::FileSelection::Single {
            path: "notes-core/src/lib.rs".into(),
        });
        assert_eq!(
            definition.template(&request)?,
            "rustfmt --skip-children notes-core/src/lib.rs"
        );
        request.select = Selector::Package {
            package: "vendor-parser".into(),
        };
        assert!(definition.validate_invocation(&request).is_err());
    }
    Ok(())
}

#[test]
fn workspace_build_can_target_one_package() -> Result<()> {
    let definition = configuration::read_definition(CargoCheck {
        name: "build",
        builtin: Builtin::RustBuild,
        cargo: CargoOptions {
            workspace: true,
            ..Default::default()
        },
    })?;
    let invocation = Invocation {
        check: "build".into(),
        operation: Operation::Run,
        select: Selector::Package {
            package: "forge-checks".into(),
        },
    };
    assert_eq!(
        definition.template(&invocation)?,
        "cargo build --profile dev --locked --package forge-checks"
    );
    Ok(())
}

/// Keep the authored binary and release profile through serialization and admission.
#[test]
fn cargo_build_retains_its_fixed_target() -> Result<()> {
    let definition = configuration::read_definition(CargoCheck {
        name: "release",
        builtin: Builtin::RustBuild,
        cargo: CargoOptions {
            cargo_profile: "release".into(),
            bin: Some("forge".into()),
            ..Default::default()
        },
    })?;
    let definition = configuration::read_definition(definition)?;
    assert_eq!(definition.category(), CheckCategory::Build);
    assert_eq!(definition.capabilities()[&Operation::Run].len(), 1);
    let mut invocation = Invocation {
        check: "release".into(),
        operation: Operation::Run,
        select: Selector::All,
    };
    assert_eq!(
        definition.template(&invocation)?,
        "cargo build --profile release --locked --bin forge"
    );
    invocation.select = Selector::Package {
        package: "another".into(),
    };
    assert!(definition.validate_invocation(&invocation).is_err());
    Ok(())
}

/// Prevent saved options from silently widening or changing a check.
#[test]
fn cargo_options_must_match_the_builtin_and_target() -> Result<()> {
    let check = |builtin, cargo| {
        configuration::read_definition(CargoCheck {
            name: "verify",
            builtin,
            cargo,
        })
    };
    assert!(check(Builtin::Vitest, CargoOptions::default()).is_err());
    let fixed = CargoOptions {
        package: Some("forge".into()),
        ..Default::default()
    };
    let definition = check(Builtin::RustCheck, fixed.clone())?;
    assert_eq!(definition.capabilities()[&Operation::Check].len(), 1);
    assert!(
        definition
            .cargo_config(&Selector::Package {
                package: "another".into()
            })
            .is_err()
    );
    assert!(
        check(
            Builtin::RustCheck,
            CargoOptions {
                workspace: true,
                ..fixed
            }
        )
        .is_err()
    );
    let lint = CargoOptions {
        all_targets: true,
        deny_warnings: true,
        workspace: true,
        ..Default::default()
    };
    assert!(check(Builtin::RustCheck, lint.clone()).is_err());
    let definition = check(Builtin::RustClippy, lint.clone())?;
    assert_eq!(
        definition.cargo_config(&Selector::All)?,
        AdapterConfig::RustClippy(lint)
    );
    let mut request = Invocation {
        check: "verify".into(),
        operation: Operation::Check,
        select: Selector::Package {
            package: "forge-checks".into(),
        },
    };
    assert!(definition.template(&request)?.ends_with("-- -D warnings"));
    request.operation = Operation::Fix;
    assert_eq!(
        definition.template(&request)?,
        "cargo clippy --profile dev --locked --all-targets --package forge-checks --fix --allow-staged --allow-dirty"
    );
    request.select = Selector::File(forge_checks::explicit::FileSelection::Single {
        path: "src/lib.rs".into(),
    });
    assert!(definition.validate_invocation(&request).is_err());
    Ok(())
}

/// Advertise only selectors the Vitest builtin will admit.
#[test]
fn vitest_accepts_all_files_filters_and_exact_case_runs() -> Result<()> {
    let definition = configuration::builtin_check("core-vitest", Builtin::Vitest)?;
    let mut request = Invocation {
        check: "core-vitest".into(),
        operation: Operation::Run,
        select: Selector::All,
    };
    assert!(definition.validate_invocation(&request).is_ok());
    request.select = Selector::File(forge_checks::explicit::FileSelection::Single {
        path: "packages/core/two words.spec.ts".into(),
    });
    assert!(definition.validate_invocation(&request).is_ok());
    request.select = Selector::Filter(forge_checks::explicit::FilterSelection::Single {
        filter: "case name".into(),
    });
    assert!(definition.validate_invocation(&request).is_ok());
    request.select = Selector::Filter(forge_checks::explicit::FilterSelection::Multiple {
        filters: vec!["case name".into(), "  ".into()],
    });
    assert!(definition.validate_invocation(&request).is_err());
    request.select = Selector::Case(CaseAddress::Ids {
        ids: vec!["case:one".into(), "case:two".into()],
    });
    assert!(definition.validate_invocation(&request).is_ok());
    let capabilities = definition.capabilities();
    assert_eq!(
        capabilities[&Operation::Run]
            .iter()
            .map(|option| (option.selector, option.fields.as_slice()))
            .collect::<Vec<_>>(),
        [
            (SelectorType::All, &[][..]),
            (SelectorType::File, &["path"][..]),
            (SelectorType::File, &["paths"][..]),
            (SelectorType::Case, &["ids"][..]),
            (SelectorType::Filter, &["filter"][..]),
            (SelectorType::Filter, &["filters"][..]),
        ]
    );
    Ok(())
}

/// Exercise both saved and tool selector shapes without widening unsupported requests.
#[test]
fn multi_selectors_preserve_scope_and_reject_mixed_fields() -> Result<()> {
    let nextest = configuration::builtin_check("tests", Builtin::RustNextest)?;
    let vitest = configuration::builtin_check("tests", Builtin::Vitest)?;
    let format = configuration::builtin_check("tests", Builtin::RustFormat)?;
    let custom = tests(vec![
        mapping(SelectorType::All, &["tool"]),
        mapping(SelectorType::File, &["tool", "{path}"]),
        Mapping {
            description: Some("Match test names.".into()),
            ..mapping(SelectorType::Filter, &["tool", "{filter}"])
        },
    ])?;
    let request = |source: &str| Invocation {
        check: "tests".into(),
        operation: Operation::Run,
        select: serde_json::from_str(source).unwrap(),
    };
    for source in [
        r#"{"type":"filter","filters":["owner","queue"]}"#,
        r#"{"type":"file","paths":["src/a.rs","src/b.rs"]}"#,
    ] {
        let mut invocation = request(source);
        assert_eq!(serde_json::to_string(&invocation.select).unwrap(), source);
        vitest.validate_invocation(&invocation)?;
        assert!(custom.validate_invocation(&invocation).is_err());
        if invocation.select.filters().is_some() {
            nextest.validate_invocation(&invocation)?;
        } else {
            assert!(nextest.validate_invocation(&invocation).is_err());
            invocation.operation = Operation::Fix;
            assert_eq!(
                format.template(&invocation)?,
                "rustfmt --skip-children src/a.rs src/b.rs"
            );
        }
    }
    for source in [
        r#"{"type":"filter","filters":[]}"#,
        r#"{"type":"file","paths":[]}"#,
        r#"{"type":"file","paths":["a.rs","../b.rs"]}"#,
    ] {
        assert!(vitest.validate_invocation(&request(source)).is_err());
    }
    for source in [
        r#"{"type":"file","path":"a","paths":["b"]}"#,
        r#"{"type":"filter","filter":"a","filters":["b"]}"#,
    ] {
        assert!(serde_json::from_str::<Selector>(source).is_err());
    }
    Ok(())
}

fn mapping(selector: SelectorType, argv: &[&str]) -> Mapping {
    Mapping {
        selector,
        description: None,
        argv: argv.iter().map(|arg| (*arg).to_owned()).collect(),
    }
}

#[test]
fn format_check_requires_a_file_selector_and_does_not_imply_fix() -> Result<()> {
    let format = |select| {
        Definition::for_command(
            "format",
            Command::Format {
                check: Mappings { select },
                fix: None,
            },
        )
    };
    let all = mapping(SelectorType::All, &["formatter", "--check"]);
    let file = mapping(SelectorType::File, &["formatter", "--check", "{path}"]);
    assert!(
        format!("{:#}", format(vec![all.clone()]).unwrap_err()).contains("missing file selector")
    );
    let definition = format(vec![all, file])?;
    assert!(
        definition
            .validate_invocation(&Invocation {
                check: "format".into(),
                operation: Operation::Fix,
                select: Selector::All,
            })
            .is_err()
    );
    Ok(())
}

fn tests(select: Vec<Mapping>) -> Result<Definition> {
    Definition::for_command(
        "tests",
        Command::Test {
            run: Mappings { select },
        },
    )
}

#[test]
fn checks_capabilities_and_keeps_paths_as_one_argument() -> Result<()> {
    let root = tempfile::tempdir()?;
    std::fs::write(root.path().join("two words"), "")?;
    let definition = tests(vec![
        mapping(SelectorType::All, &["tool"]),
        mapping(SelectorType::File, &["tool", "--", "{path}"]),
    ])?;
    let mut request = Invocation {
        check: "tests".into(),
        operation: Operation::Run,
        select: Selector::File(forge_checks::explicit::FileSelection::Single {
            path: "two words".into(),
        }),
    };
    let BoundInvocation::Command(operation) = definition.bind(root.path(), &request)? else {
        panic!("expected a configured command");
    };
    let args = operation.args;
    assert_eq!(args[0], "--");
    assert_eq!(Path::new(&args[1]).file_name().unwrap(), "two words");
    request.select = Selector::Case(CaseAddress::Ids {
        ids: vec!["unknown".into()],
    });
    assert!(definition.bind(root.path(), &request).is_err());
    Ok(())
}

#[test]
fn case_ids_and_check_specific_filters_bind_literal_arguments() -> Result<()> {
    let mut selectors = vec![
        mapping(SelectorType::All, &["tool"]),
        mapping(SelectorType::File, &["tool", "{path}"]),
        mapping(SelectorType::Case, &["tool", "{ids}"]),
        mapping(SelectorType::Filter, &["tool", "--filter", "{filter}"]),
    ];
    assert!(tests(selectors.clone()).is_err());
    selectors[3].description = Some("Match spec paths.".into());
    let definition = tests(selectors)?;
    assert_eq!(
        definition.capabilities()[&Operation::Run][3].description,
        Some("Match spec paths.")
    );
    let args = |select| -> Result<_> {
        let request = Invocation {
            check: "tests".into(),
            operation: Operation::Run,
            select,
        };
        let BoundInvocation::Command(command) = definition.bind(Path::new("."), &request)? else {
            panic!("expected a configured command");
        };
        Ok(command.args)
    };
    let cases = |ids| Selector::Case(CaseAddress::Ids { ids });
    let filter = |text: &str| {
        Selector::Filter(forge_checks::explicit::FilterSelection::Single {
            filter: text.into(),
        })
    };
    assert_eq!(
        args(cases(vec!["a test".into(), "b".into()]))?,
        ["a test", "b"]
    );
    assert_eq!(args(filter("some path"))?, ["--filter", "some path"]);
    assert!(args(cases(vec![])).is_err());
    assert!(args(filter("  ")).is_err());
    Ok(())
}

#[test]
fn custom_filter_batches_preserve_argument_boundaries() -> Result<()> {
    let definition = tests(vec![
        mapping(SelectorType::All, &["tool"]),
        mapping(SelectorType::File, &["tool", "{path}"]),
        Mapping {
            description: Some("Match test names.".into()),
            ..mapping(SelectorType::Filter, &["tool", "match", "{filters}"])
        },
    ])?;
    assert_eq!(
        definition.capabilities()[&Operation::Run][2].fields,
        ["filters"]
    );
    let request = Invocation {
        check: "tests".into(),
        operation: Operation::Run,
        select: serde_json::from_str(r#"{"type":"filter","filters":["two words","a|b"]}"#)?,
    };
    let BoundInvocation::Command(command) = definition.bind(Path::new("."), &request)? else {
        panic!("expected a configured command");
    };
    assert_eq!(command.args, ["match", "two words", "a|b"]);
    Ok(())
}

/// Keep the selected package and fix policy through binding and review.
#[test]
fn package_fix_keeps_the_reviewed_scope() -> Result<()> {
    let definition = configuration::builtin_check("inspect", Builtin::RustClippy)?;
    let request = Invocation {
        check: "inspect".into(),
        operation: Operation::Fix,
        select: Selector::Package { package: "charts".into() },
    };
    let bound = definition.bind(Path::new("."), &request)?;
    assert_eq!(bound.display(), definition.template(&request)?);
    let BoundInvocation::RustClippy { options, operation } = bound else {
        panic!("expected a Clippy invocation");
    };
    assert_eq!(operation, Operation::Fix);
    assert_eq!(options.package.as_deref(), Some("charts"));
    assert!(!options.workspace);
    Ok(())
}

/// Preserve exact test IDs and reject an address from another runner before admission.
#[test]
fn vitest_binding_preserves_exact_cases() -> Result<()> {
    let definition = configuration::builtin_check("samples", Builtin::Vitest)?;
    let mut request = Invocation {
        check: "samples".into(),
        operation: Operation::Run,
        select: Selector::Case(CaseAddress::Ids {
            ids: vec!["case:plots".into(), "case:axes".into(), "case:plots".into()],
        }),
    };
    let BoundInvocation::Vitest(selection) = definition.bind(Path::new("."), &request)? else {
        panic!("expected a Vitest invocation");
    };
    assert_eq!(
        selection.ids.iter().map(|id| id.as_str()).collect::<Vec<_>>(),
        ["case:axes", "case:plots"]
    );
    request.select = Selector::Case(CaseAddress::Ids { ids: vec!["plot axis".into()] });
    assert!(definition.template(&request).is_err());
    assert!(definition.bind(Path::new("."), &request).is_err());
    Ok(())
}

/// Preview explicit invocations in plan order and preserve the selected operation's diagnostic.
#[test]
fn explicit_preview_uses_the_configured_selector_contract() -> Result<()> {
    let definitions = [
        configuration::builtin_check("rust", Builtin::RustNextest)?,
        configuration::builtin_check("web", Builtin::Vitest)?,
    ];
    let mut requests = ["web", "rust"].map(|name| Invocation {
        check: name.into(),
        operation: Operation::Run,
        select: Selector::All,
    });
    let preview = forge_checks::preview::preview(&definitions, &requests)?;
    assert_eq!(
        preview
            .iter()
            .map(|check| check.id.as_str())
            .collect::<Vec<_>>(),
        ["web", "rust"]
    );
    assert_eq!(preview[1].command, "rust-nextest");
    requests[0].check = "missing".into();
    assert_eq!(
        forge_checks::preview::preview(&definitions, &requests)
            .unwrap_err()
            .to_string(),
        "unknown planned check: missing"
    );
    Ok(())
}
