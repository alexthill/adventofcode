use adventofcode_2026::Year2026;
use aoc_lib_rust::cli_print;
use std::env;

fn main() {
    cli_print::<Year2026, _>(env::args()).unwrap();
}
