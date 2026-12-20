pub(super) fn check(project: &crate::Project) {
    // Initialization moves out of the desk. Repeated packing now stops before copying the set.
    project.delete("src/Desk.jsx", "function initialize(collection)");
    project.insert("src/collection.js", "export function initialize(collection)");
    project.replace(
        "src/Desk.jsx",
        "useReducer(reduce, collection, initialize)",
        "useReducer(packingReduce, collection, initialize)",
    );
    project.insert(
        "src/Desk.jsx",
        "if (state.packed.has(accession) || !state.approved.has(accession))",
    );
    project.keep("src/Desk.jsx", "packed.delete(accession)");
}
