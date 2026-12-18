pub(super) fn check(project: &crate::Project) {
    project.delete("src/Desk.jsx", "function initialize(collection) {");
    project.insert("src/collection.js", "export function initialize(collection) {");
}
