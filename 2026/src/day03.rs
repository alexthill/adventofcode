use aoc_lib_rust::{Day, Example, Solution};

pub struct Day03;

impl Day for Day03 {

    const PART1: Solution = Solution::U32(283);
    const PART2: Solution = Solution::U32(947);

    fn solve(input: &str) -> [Solution; 2] {
        let map = input.as_bytes();
        let w = map.iter().position(|ch| *ch == b'\n').unwrap_or(0) + 1;
        let h = map.len().div_ceil(w);

        let mut sol1 = 0;
        for (i, &a) in map.iter().enumerate() {
            if a != b'#' {
                continue;
            }

            let y = i / w;

            for (j, &b) in map.iter().enumerate().skip(i + 1) {
                if b == b'\n' {
                    break;
                }
                if b != b'#' {
                    continue;
                }

                let d = j - i;
                if y + d < h && map[i + d * w] == b'#' && map[j + d * w] == b'#' {
                    sol1 += 1;
                }
            }
        }

        let mut sol2 = 0;
        for (i, &a) in map.iter().enumerate() {
            if a != b'#' {
                continue;
            }

            let x = i % w;
            let y = i / w;

            for y2 in y..h - 1 {
                let dy = y2 - y;

                for dx in 1..(w - x).min(h - y2) {
                    let x2 = x + dx;

                    if map.get(x2 + y2 * w) != Some(&b'#') {
                        continue;
                    }

                    if x >= dy
                        && map.get(x - dy + (y + dx) * w) == Some(&b'#')
                        && map.get(x2 - dy + (y2 + dx) * w) == Some(&b'#')
                    {
                        sol2 += 1;
                    }
                }
            }
        }

        [Solution::U32(sol1), Solution::U32(sol2)]
    }

    const EXAMPLES: &'static [Example] = &[
        Example {
            solution: [Solution::U32(5), Solution::None],
            input: "#.#.#
.....
#.#.#
.....
#.#.#
",
        },
        Example {
            solution: [Solution::U32(5), Solution::U32(6)],
            input: "#..#..#
.......
.......
#..#..#
.......
.......
#..#..#
",
        },
    ];
}
