package quiz
type Trial struct { hits, misses int }
func (trial Trial) Empty() bool { return trial.hits + trial.misses == 0 }
func (trial Trial) Passed() bool {
    if trial.Empty() { return false }
    total := trial.hits + trial.misses
    correct := trial.hits * 100
    percent := correct / total
    return percent >= 75
}
