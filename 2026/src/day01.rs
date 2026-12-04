use aoc_lib_rust::{Day, Example, Solution};

pub struct Day01;

impl Day for Day01 {

    const PART1: Solution = Solution::U32(182499840);
    const PART2: Solution = Solution::U32(138043584);

    fn solve(input: &str) -> [Solution; 2] {
        let mut counts = [0; 1000];

        for line in input.lines() {
            let val = line.parse::<u32>().unwrap();
            counts[val as usize] += 1;
        }

        let mut max_values = [(0, 0); 3];
        let mut min_values = [(u32::MAX, 0); 3];

        for (idx, value) in counts.into_iter().enumerate() {
            if value == 0 {
                continue;
            }

            if value > max_values[0].0 {
                max_values[0] = (value, idx as u32);
                max_values.sort_unstable_by_key(|(v, _)| *v);
            }
            if value < min_values[2].0 {
                min_values[2] = (value, idx as u32);
                min_values.sort_unstable_by_key(|(v, _)| *v);
            }
        }

        let sol1 = max_values.into_iter().map(|(_, idx)| idx).product();
        let sol2 = min_values.into_iter().map(|(_, idx)| idx).product();

        [Solution::U32(sol1), Solution::U32(sol2)]
    }

    const EXAMPLES: &'static [Example] = &[
        Example {
            solution: [Solution::U32(186276), Solution::U32(193050)],
            input: "57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76
",
        },
    ];
}
