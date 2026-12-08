use aoc_lib_rust::{Day, Example, Solution, next};

pub struct Day08;

impl Day for Day08 {

    const PART1: Solution = Solution::Str("nhkbmvwmdwkbmdnh");
    const PART2: Solution = Solution::Str("bdmvwnhkkwdnhkbm");

    fn solve(input: &str) -> [Solution; 2] {
        let mut lines = input.lines();
        let seed = &next!(lines)["Seed: ".len()..];
        let start = next!(lines)["Password start: ".len()..].parse::<usize>().unwrap() - 1;
        let length = next!(lines)["Password length: ".len()..].parse::<usize>().unwrap();

        fn solve_letter(seed: &[u8], idx: usize) -> u8 {
            if let Some(ch) = seed.get(idx) {
                return *ch;
            }

            let delta = 1.0 + 8.0 * (idx - seed.len()) as f64;
            let n2 = delta.sqrt() * 0.5 - 0.5;
            let n = if n2.fract() == 0.0 {
                n2 as usize + 1
            } else {
                n2.ceil() as usize
            };
            let len = seed.len() + n * (n + 1) / 2;

            solve_letter(seed, len - idx + n - 2)
        }

        fn solve(seed: &[u8], start: usize, length: usize) -> String {
            let mut sol = String::new();
            for i in start..start + length {
                let ch = solve_letter(seed, i);
                sol.push(char::from_u32(ch as u32).unwrap());
            }
            sol
        }

        let sol1 = solve(seed.as_bytes(), start, length);
        let sol2 = solve(seed.as_bytes(), start + 100_000_000_000_000, length);

        [Solution::String(sol1), Solution::String(sol2)]
    }

    const EXAMPLES: &'static [Example] = &[
        Example {
            solution: [Solution::Str("dceacbed"), Solution::Str("edebcaac")],
            input: "Seed: abcde
Password start: 60
Password length: 8",
        },
    ];
}
