sample_size <- 10

recent <- function(scores) {
  scores[seq_len(min(length(scores), sample_size))
}
