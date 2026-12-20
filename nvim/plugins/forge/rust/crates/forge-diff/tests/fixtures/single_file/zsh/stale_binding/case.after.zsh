bind_report_keys() {
  emulate -L zsh
  bindkey -M emacs '^Xv' show-report
  bindkey -M vicmd 'gr' show-report
}
