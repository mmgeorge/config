accepted <- function(records) {
    keep <- records$accepted
    records[keep, , drop = FALSE]
}
