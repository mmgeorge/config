struct Preview;
impl Preview { fn score(&self) -> i32 { 0 } }
struct Survey { hits: i32, misses: i32 }
impl Survey {
    fn score(&self) -> i32 {
        let hits = self.hits;
        let total = hits + self.misses;
        if total == 0 { return 0; }
        let percent = hits * 100 / total;
        percent.min(75)
    }
}
