trait Render {
    type Frame;
    fn read(&self) -> Self::Frame;
}

trait Archive {
    type Frame;
}

fn render<R: Render>(source: &R) -> R::Frame {
    source.read()
}
