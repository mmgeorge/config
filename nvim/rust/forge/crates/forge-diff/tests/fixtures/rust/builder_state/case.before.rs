struct Envelope {
    address: Option<String>,
    body: String,
}

impl Envelope {
    fn new(body: String) -> Self {
        Self { address: None, body }
    }

    fn address(mut self, address: String) -> Self {
        self.address = Some(address);
        self
    }

    fn finish(self) -> (String, String) {
        (self.address.expect("missing address"), self.body)
    }
}

fn alert(to: String) -> (String, String) {
    Envelope::new("Last ferry".into()).address(to).finish()
}
