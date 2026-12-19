enum Input { Ready, Silent }
enum Output { Ready, Muted }

fn running(input: Input, output: Output) -> bool {
    match (input, output) {
        (Input::Ready, Output::Ready) => true,
        _ => false,
    }
}
