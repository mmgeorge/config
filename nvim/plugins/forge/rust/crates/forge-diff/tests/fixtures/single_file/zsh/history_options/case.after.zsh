configure_history() {
  HISTSIZE=20000
  SAVEHIST=10000
  setopt append_history
  setopt hist_ignore_dups
  setopt hist_reduce_blanks
}
