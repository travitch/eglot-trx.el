//! Fixture crate for the eglot-trx rust-analyzer integration tests.

use std::collections::HashMap;

mod util;

macro_rules! square {
    ($e:expr) => {
        $e * $e
    };
}

pub struct Counter;

impl Default for Counter {
    fn default() -> Self {
        Counter
    }
}

pub fn longest<'a>(a: &'a str, b: &'a str) -> &'a str {
    if a.len() >= b.len() { a } else { b }
}

pub fn count() -> usize {
    let mut counts: HashMap<&str, i32> = HashMap::new();
    counts.insert("nine", square!(3));
    counts.len() + util::helper()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn counts_one() {
        assert_eq!(count(), 2);
    }
}
