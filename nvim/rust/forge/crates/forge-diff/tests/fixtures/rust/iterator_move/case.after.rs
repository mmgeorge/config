struct Departure {
    minute: u16,
    platform: u8,
}

struct Board {
    departures: Vec<Departure>,
}

impl Board {
    fn next_at(&self, platform: u8, now: u16) -> Option<&Departure> {
        self.departures.iter()
            .find(|row| row.platform == platform && row.minute >= now)
    }

    fn last_at(&self, platform: u8) -> Option<&Departure> {
        self.departures.iter().rev()
            .find(|row| row.platform == platform)
    }

    /// List upcoming departures in timetable order.
    fn upcoming(&self, now: u16, limit: usize) -> impl Iterator<Item = &Departure> {
        self.departures.iter()
            .filter(move |row| row.minute >= now)
            .take(limit)
    }
}

fn panel(board: &Board, now: u16) -> Vec<u8> {
    board.upcoming(now, 4).map(|row| row.platform).collect()
}

fn due_count(board: &Board, now: u16) -> usize {
    board.upcoming(now, 4).count()
}
