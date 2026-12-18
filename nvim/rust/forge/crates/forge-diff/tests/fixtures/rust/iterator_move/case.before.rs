struct Departure {
    minute: u16,
    platform: u8,
}

struct Board {
    departures: Vec<Departure>,
}

impl Board {
    /// List upcoming departures in timetable order.
    fn visible(&self, now: u16) -> impl Iterator<Item = &Departure> {
        self.departures.iter()
            .filter(move |row| row.minute >= now)
            .take(4)
    }

    fn next_at(&self, platform: u8, now: u16) -> Option<&Departure> {
        self.departures.iter()
            .find(|row| row.platform == platform && row.minute >= now)
    }

    fn last_at(&self, platform: u8) -> Option<&Departure> {
        self.departures.iter().rev()
            .find(|row| row.platform == platform)
    }
}

fn panel(board: &Board, now: u16) -> Vec<u8> {
    board.visible(now).map(|row| row.platform).collect()
}

fn due_count(board: &Board, now: u16) -> usize {
    board.visible(now).count()
}
