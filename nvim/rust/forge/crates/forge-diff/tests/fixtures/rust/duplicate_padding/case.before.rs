/// Write a length and reserve space before the checksum.
fn header(length: u8, checksum: u8) -> Vec<u8> {
    let mut bytes = vec![length];
    bytes.push(0);
    bytes.push(0);
    bytes.push(checksum);
    bytes
}
