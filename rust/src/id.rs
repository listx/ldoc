const DIGITS: &[u8; 62] = b"0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz";

pub fn new_id() -> Result<String, getrandom::Error> {
    let mut bs = [0; 16];
    getrandom::fill(&mut bs)?;
    Ok(id_from(u128::from_be_bytes(bs)))
}

fn id_from(mut n: u128) -> String {
    let mut digits = [b'0'; 22];
    for digit in digits.iter_mut().rev() {
        *digit = DIGITS[(n % 62) as usize];
        n /= 62;
    }
    digits.iter().map(|&b| b as char).collect()
}
