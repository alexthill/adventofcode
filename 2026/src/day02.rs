use aoc_lib_rust::{Day, Example, Solution};

pub struct Day02;

impl Day for Day02 {

    const PART1: Solution = Solution::U32(3415);
    const PART2: Solution = Solution::U32(5467);

    fn solve(input: &str) -> [Solution; 2] {
        fn map_color(ch: u8) -> u32 {
            match ch {
                b'r' => 0,
                b'o' => 1,
                b'y' => 2,
                b'g' => 3,
                b'b' => 4,
                b'v' => 5,
                other => unreachable!("invalid color {other}"),
            }
        }

        fn _map_color_inverse(n: u32) -> u8 {
            match n {
                0 => b'r',
                1 => b'o',
                2 => b'y',
                3 => b'g',
                4 => b'b',
                5 => b'v',
                other => unreachable!("invalid color index {other}"),
            }
        }

        let mut sol1 = 0;
        for ch in input.bytes() {
            let n = map_color(ch);
            let p = sol1 % 6;
            sol1 += ((n + 5 - p) % 6) + 1;
        }

        let mut counts = [0; 6];
        for ch in input.bytes() {
            counts[map_color(ch) as usize] += 1;
        }

        let mut sol2 = 0;
        for _ in 0..counts.into_iter().sum::<u32>() {
            let p = sol2 % 6;
            let mut n = 0;
            let mut max = 0;
            for (ch, count) in counts.iter().copied().enumerate() {
                let d = ((ch as u32 + 5 - p) % 6) + 1;
                if count != 0 && d > max {
                    n = ch as u32;
                    max = d;
                }
            }
            counts[n as usize] -= 1;
            sol2 += max;
        }

        [Solution::U32(sol1), Solution::U32(sol2)]
    }

    const EXAMPLES: &'static [Example] = &[
        Example {
            solution: [Solution::U32(16), Solution::None],
            input: "obbvb",
        },

        Example {
            solution: [Solution::U32(16), Solution::U32(32)],
            input: "rybryb",
        },
    ];
}
