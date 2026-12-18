pub(super) fn check(project: &crate::Project) {
    // A coordinated import change does not move the declaration or the callback.
    project.replace("fees.ts", "function charge(", "function rentalFee(");
    project.replace("billing.ts", "=> charge(days)", "=> rentalFee(days)");
    project.keep("billing.ts", "collect(charge: () => number)");
    project.keep("billing.ts", "return charge()");
}
