use aoc_lib_rust::{Day, Example, Solution};

pub struct Day04;

impl Day for Day04 {

    const PART1: Solution = Solution::U32(8126);
    const PART2: Solution = Solution::U32(1746);

    fn solve(input: &str) -> [Solution; 2] {
        let mut pattern = Vec::with_capacity(input.len());

        let sol1 = input.lines().map(|line_str| {
            let line = line_str.as_bytes();
            'outer: for len in 1..=line.len() {
                let (head, tail) = line.split_at(len);
                pattern.clear();
                pattern.extend(head);
                for (i, &ch) in tail.iter().enumerate() {
                    match (pattern[i % len], ch) {
                        (a, b) if a == b => {}
                        (_, b'?') => {}
                        (b'?', b) => pattern[i % len] = b,
                        _ => continue 'outer,
                    }
                }

                return len as u32;
            }

            line.len() as u32
        }).sum();

        let line = input.lines().flat_map(|line| line.bytes()).collect::<Box<[u8]>>();
        let mut sol2 = line.len() as u32;
        'outer: for len in 1..=line.len() {
            let (head, tail) = line.split_at(len);
            pattern.clear();
            pattern.extend(head);
            for (i, &ch) in tail.iter().enumerate() {
                match (pattern[i % len], ch) {
                    (a, b) if a == b => {}
                    (_, b'?') => {}
                    (b'?', b) => pattern[i % len] = b,
                    _ => continue 'outer,
                }
            }

            sol2 = len as u32;
            break;
        }

        [Solution::U32(sol1), Solution::U32(sol2)]
    }

    const EXAMPLES: &'static [Example] = &[
        Example {
            solution: [Solution::U32(16), Solution::None],
            input: "rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???",
        },
        Example {
            solution: [Solution::U32(31), Solution::U32(16)],
            input: "rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r",
        },
    ];
}
