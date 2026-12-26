/// Editor handshake version embedded in this host, independent of the shared message types.
pub const WIRE_VERSION: u32 = {
    let text = include_str!("../../../../forge/protocol-version.txt");
    match u32::from_str_radix(text.trim_ascii(), 10) {
        Ok(version) => version,
        Err(_) => panic!("forge/protocol-version.txt must contain one unsigned integer"),
    }
};
