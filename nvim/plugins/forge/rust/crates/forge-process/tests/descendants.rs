use forge_process::process_tree::{
    ProcessIdentity, ProcessRecord, command_descendants, descendants, with_descendants,
};

const OWNER: u32 = 10;
const RUNTIME: u32 = 20;
const WRAPPER: u32 = 30;

fn row(id: u32, started: u64, parent_id: u32) -> ProcessRecord {
    ProcessRecord {
        identity: ProcessIdentity { id, started },
        parent_id,
    }
}

fn identity(id: u32, started: u64) -> ProcessIdentity {
    ProcessIdentity { id, started }
}

/// Owner, its provider runtime, and one command wrapper, as a provider launches a command.
fn launched() -> Vec<ProcessRecord> {
    vec![
        row(OWNER, 1, 1),
        row(RUNTIME, 2, OWNER),
        row(WRAPPER, 5, RUNTIME),
    ]
}

/// The wrapper's whole subtree is selected, deepest first, and the wrapper itself is not.
#[test]
fn selects_wrapper_descendants_deepest_first() {
    let mut table = launched();
    table.extend([
        row(40, 6, WRAPPER),
        row(50, 7, 40),
        row(60, 8, 50),
        row(41, 6, WRAPPER),
        // A sibling command of the same runtime is not part of this command.
        row(31, 5, RUNTIME),
        row(70, 9, 31),
        // A child older than the wrapper belonged to a previous holder of its ID.
        row(71, 4, WRAPPER),
        row(72, 9, 71),
    ]);
    let selected = command_descendants(&table, WRAPPER, OWNER);
    assert_eq!(selected.len(), 4);
    assert_eq!(selected[0], identity(60, 8));
    assert_eq!(selected[1], identity(50, 7));
    assert!(selected[2..].contains(&identity(40, 6)));
    assert!(selected[2..].contains(&identity(41, 6)));
    assert!(!selected.iter().any(|selected| selected.id == WRAPPER));
}

/// A command stays findable after its wrapper exits only when the wrapper was captured
/// while it ran: the job's members alone lose the chain at the dead wrapper.
#[test]
fn captured_tree_reaches_a_command_whose_wrapper_exited() {
    // The runtime started a wrapper outside its job, and the wrapper started a command.
    let running = vec![
        row(OWNER, 1, 1),
        row(RUNTIME, 2, OWNER),
        row(40, 6, RUNTIME),
        row(50, 7, 40),
    ];
    let captured = with_descendants(&running, vec![identity(RUNTIME, 2)]);
    // The provider then ended its runtime and the wrapper; only the command remains.
    let stopped = vec![row(OWNER, 1, 1), row(50, 7, 40)];
    assert!(descendants(&stopped, &[identity(RUNTIME, 2)]).is_empty());
    // The capture names the command itself, so the sweep ends it without the chain.
    assert!(captured.contains(&identity(50, 7)) && captured.contains(&identity(40, 6)));
}

/// A tree stays findable from ancestors that have exited, such as a job's members after the
/// job ended them, and the ancestors themselves are never selected.
#[test]
fn selects_descendants_of_exited_ancestors() {
    // The runtime and a helper it started are gone; a shell the runtime started remains.
    let table = vec![
        row(OWNER, 1, 1),
        row(40, 6, RUNTIME),
        row(50, 7, 40),
        row(60, 3, 31),
        // An unrelated process reused the runtime ID after the original exited.
        row(RUNTIME, 8, 1),
        row(41, 9, RUNTIME),
    ];
    let ancestors = [identity(RUNTIME, 2), identity(31, 4)];
    assert_eq!(
        descendants(&table, &ancestors),
        vec![identity(50, 7), identity(40, 6)]
    );
}

/// Only a grandchild of the owner through a launcher it started can root a selection.
#[test]
fn rejects_wrappers_outside_the_owned_runtime() {
    let mut table = launched();
    table.extend([
        row(40, 6, WRAPPER),
        row(80, 3, 1),
        row(81, 4, 80),
        row(82, 5, 81),
    ]);
    // The runtime itself would select every command it runs.
    assert!(command_descendants(&table, RUNTIME, OWNER).is_empty());
    // An unrelated tree that reused the wrapper's id is not this command.
    assert!(command_descendants(&table, 81, OWNER).is_empty());
    // A wrapper that already exited selects nothing.
    assert!(command_descendants(&table, 99, OWNER).is_empty());
    assert_eq!(
        command_descendants(&table, WRAPPER, OWNER),
        vec![identity(40, 6)]
    );
}
