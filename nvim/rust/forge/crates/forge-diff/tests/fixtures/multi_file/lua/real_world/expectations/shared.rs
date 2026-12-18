pub(super) fn check(project: &crate::Project) {
    // The ledger method changes name while the local listener keeps its binding.
    project.replace("radio/ledger.lua", "Ledger:finish(message)", "Ledger:completeCue(message)");
    project.replace("radio/ledger.lua", "self:finish(message)", "self:completeCue(message)");
    project.keep("radio/ledger.lua", "local function finish(message)");
    project.insert("compliance.lua", "local total = monitoredTime(ledger)");
    project.replace("compliance.lua", "minimum = Airtime.minutes(3)", "minimum = Airtime.minutes(4)");
    project.keep("compliance.lua", "minimum = Airtime.minutes(2)");
}
