use aoc_lib_rust::{Day, Example, Solution, next, next_parse};

pub struct Day11;

impl Day for Day11 {

    const PART1: Solution = Solution::U64(9104620);
    const PART2: Solution = Solution::U64(165945186121400);

    fn solve(input: &str) -> [Solution; 2] {
        let instructions = input.lines().map(|line| {
            let mut parts = line.split(' ');
            assert_eq!(next!(parts), "acc");
            assert_eq!(next!(parts), "=");

            let part = next!(parts);
            let (add, mul) = if part == "acc" {
                assert_eq!(next!(parts), "+");
                (next_parse!(parts, i64), 1)
            } else {
                let x = part.parse().unwrap();
                assert_eq!(next!(parts), "-");
                assert_eq!(next!(parts), "acc");
                (x, -1)
            };

            let cond = parts.next().map(|part| {
                assert_eq!(part, "if");
                assert_eq!(next!(parts), "acc");
                match next!(parts) {
                    "<" => Cond::Less(next_parse!(parts, i64)),
                    ">" => Cond::Greater(next_parse!(parts, i64)),
                    _ => unreachable!(),
                }
            });

            Instruction { add, mul, cond }
        }).collect::<Vec<_>>();

        let sol1 = instructions.iter().fold(2026, |acc, instr| instr.execute(acc)) as u64;

        let mut inputs = Vec::with_capacity(80_000);
        let mut outputs = Vec::with_capacity(80_000);
        inputs.push([2026_i64; 2]);
        for instr in instructions.into_iter().rev() {
            for input in inputs.drain(..) {
                let val = instr.rev_apply_range(input);
                match instr.cond {
                    Some(Cond::Less(less)) => {
                        if val[0] < less {
                            outputs.push([val[0], val[1].min(less - 1)]);
                        }
                        if input[1] >= less {
                            outputs.push([input[0].max(less), input[1]]);
                        }
                    }
                    Some(Cond::Greater(greater)) => {
                        if val[1] > greater {
                            outputs.push([val[0].max(greater + 1), val[1]]);
                        }
                        if input[0] <= greater {
                            outputs.push([input[0], input[1].min(greater)]);
                        }
                    }
                    None => outputs.push(val),
                }
            }

            outputs.sort_unstable_by_key(|[a, _]| *a);
            let mut prev_range = outputs[0];
            for range in outputs.drain(..).skip(1) {
                if range[0] > prev_range[1] + 1 {
                    inputs.push(prev_range);
                    prev_range = range;
                } else {
                    prev_range[1] = range[1];
                }
            }
            inputs.push(prev_range);
        }
        let sol2 = inputs.into_iter().map(|[a, b]| (b - a) as u64 + 1).sum();

        [Solution::U64(sol1), Solution::U64(sol2)]
    }

    const EXAMPLES: &'static [Example] = &[
        Example {
            solution: [Solution::U32(2026), Solution::U32(2)],
            input: "acc = acc + 10 if acc < 2026",
        },
        Example {
            solution: [Solution::U32(2026), Solution::U32(1)],
            input: "acc = acc + 10 if acc < 2000",
        },
        Example {
            solution: [Solution::U32(3545), Solution::U32(40)],
            input: "acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359",
        },
    ];
}

#[derive(Debug, Clone, Copy)]
struct Instruction {
    add: i64,
    mul: i64,
    cond: Option<Cond>,
}

impl Instruction {
    fn execute(self, input: i64) -> i64 {
        let op = match self.cond {
            Some(Cond::Less(less)) => input < less,
            Some(Cond::Greater(greater)) => input > greater,
            None => true,
        };

        if op {
            input * self.mul + self.add
        } else {
            input
        }
    }

    fn rev_apply_range(self, input: [i64; 2]) -> [i64; 2] {
        if self.mul == 1 {
            [input[0] - self.add, input[1] - self.add]
        } else {
            [self.add - input[1], self.add - input[0]]
        }
    }
}

#[derive(Debug, Clone, Copy)]
enum Cond {
    Less(i64),
    Greater(i64),
}
