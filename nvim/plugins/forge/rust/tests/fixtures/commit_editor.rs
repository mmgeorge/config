use std::{env, fs, io::Write};

fn main() {
    let mut arguments = env::args().skip(1);
    let endpoint = arguments.next().expect("missing endpoint");
    let target = arguments.next().expect("missing COMMIT_EDITMSG argument");
    fs::write(
        &target,
        "fixture: editor commit\n\nRecorded by the copied editor fixture.\n",
    )
    .expect("write COMMIT_EDITMSG");
    fs::write("commit-editor-argument", endpoint).expect("record editor argument");
    fs::write("commit-editor-target", target).expect("record editor target");
    println!("editor stdout receipt");
    eprintln!("editor stderr receipt");
    std::io::stdout().flush().expect("flush stdout");
    std::io::stderr().flush().expect("flush stderr");
}
