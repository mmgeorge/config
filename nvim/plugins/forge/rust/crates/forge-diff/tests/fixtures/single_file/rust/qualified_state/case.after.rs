enum Input { Armed, Silent }
enum Output { Ready, Muted }

fn running(input: Input, output: Output) -> bool {
    match (input, output) {
        (Input::Armed, Output::Ready) => true,
        _ => false,
    }
}
