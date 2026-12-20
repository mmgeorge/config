accepted <- function(records) {
    keep <- records$accepted
    records[which(keep), , drop = FALSE]
}
