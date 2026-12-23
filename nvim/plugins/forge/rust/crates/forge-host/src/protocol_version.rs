/// Editor handshake version embedded in this host, independent of the shared message types.
pub const WIRE_VERSION: u32 = parse(include_str!("../../../../forge/protocol-version.txt"));

const fn parse(contents: &str) -> u32 {
    let [digits @ .., b'\n'] = contents.as_bytes() else {
        panic!("forge/protocol-version.txt must end with LF");
    };
    assert!(!digits.is_empty(), "forge/protocol-version.txt is empty");
    let mut version = 0_u32;
    let mut index = 0;
    while index < digits.len() {
        let digit = digits[index];
        assert!(
            digit.is_ascii_digit(),
            "forge/protocol-version.txt must contain one unsigned decimal integer"
        );
        version = version
            .checked_mul(10)
            .expect("forge/protocol-version.txt exceeds u32");
        version = version
            .checked_add((digit - b'0') as u32)
            .expect("forge/protocol-version.txt exceeds u32");
        index += 1;
    }
    version
}

#[cfg(test)]
mod tests {
    use super::parse;

    #[test]
    fn accepts_the_full_unsigned_decimal_range() {
        assert_eq!(parse("0\n"), 0);
        assert_eq!(parse("00077\n"), 77);
        assert_eq!(parse("4294967295\n"), u32::MAX);
    }

    #[test]
    fn rejects_malformed_version_resources() {
        for contents in [
            "",
            "\n",
            "1",
            "1\r\n",
            "1\n2\n",
            "1\n\n",
            "+1\n",
            "-1\n",
            "1.0\n",
            " 1\n",
            "4294967296\n",
            "10000000000\n",
        ] {
            assert!(
                std::panic::catch_unwind(|| parse(contents)).is_err(),
                "accepted {contents:?}"
            );
        }
    }
}
