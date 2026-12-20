sample_size <- 20

recent <- function(scores) {
  scores[seq_len(min(length(scores), sample_size))]
}
