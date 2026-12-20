struct Envelope<A> {
    address: A,
    body: String,
}

impl Envelope<()> {
    fn new(body: String) -> Self {
        Self { address: (), body }
    }

    fn address(self, address: String) -> Envelope<String> {
        Envelope { address, body: self.body }
    }
}

impl Envelope<String> {
    fn finish(self) -> (String, String) {
        (self.address, self.body)
    }
}

fn alert(to: String) -> (String, String) {
    Envelope::new("Last ferry".into()).address(to).finish()
}
