trait Render {
    type Sample;
    fn read(&self) -> Self::Sample;
}

trait Archive {
    type Frame;
}

fn render<R: Render>(source: &R) -> R::Sample {
    source.read()
}
