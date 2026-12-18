struct Gauge(u16);

impl Gauge {
    #[tracing::instrument(skip(self), ret)]
    fn read(&self) -> u16 {
        self.0
    }

    fn write(&mut self, value: u16) {
        self.0 = value;
    }
}
