pub(super) fn check(project: &crate::Project) {
    project.moved("src/Desk.jsx", "src/collection.js", "function initialize(collection) {");
}
