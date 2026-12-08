use aoc_lib_rust::{Day, Example, Solution, utils::vector::IVec2};

use nalgebra::{DMatrix, DVector};
use std::collections::HashMap;

pub struct Day07;

impl Day for Day07 {

    const PART1: Solution = Solution::Str("12663,19080");
    const PART2: Solution = Solution::Str("17132,18989");

    fn solve(input: &str) -> [Solution; 2] {
        fn look_up<'b, 'a: 'b>(
            name: &'a str,
            map: &'b mut HashMap<&'a str, u32>,
            nodes: &mut Vec<Node>,
        ) -> u32 {
            *map.entry(name).or_insert_with(|| {
                let len = nodes.len();
                nodes.push(Node {
                    name: name.to_owned(),
                    list: Vec::new(),
                });
                len as u32
            })
        }

        let mut map = HashMap::new();
        let mut nodes = Vec::with_capacity(256);
        let mut rule_count = 0;
        for line in input.lines() {
            let mut parts = line.split(' ');
            let name = parts.next().unwrap();
            let instr_idx = look_up(name, &mut map, &mut nodes);
            assert_eq!(parts.next(), Some("is"));

            let instr = match parts.next().unwrap() {
                "at" => {
                    let mut coords = parts.next().unwrap().split(',');
                    let coords = [0; 2].map(|_| coords.next().unwrap().parse::<i32>().unwrap());
                    Instruction::At(IVec2::new(coords))
                }
                "between" => {
                    let a = look_up(parts.next().unwrap(), &mut map, &mut nodes);
                    assert_eq!(parts.next(), Some("and"));
                    let b = look_up(parts.next().unwrap(), &mut map, &mut nodes);
                    Instruction::Between(a, b)
                }
                coords => {
                    let mut coords = coords.split(',');
                    let coords = [0; 2].map(|_| coords.next().unwrap().parse::<i32>().unwrap());
                    assert_eq!(parts.next(), Some("from"));
                    let a = look_up(parts.next().unwrap(), &mut map, &mut nodes);
                    Instruction::From(IVec2::new(coords), a)
                }
            };
            nodes[instr_idx as usize].list.push(instr);
            rule_count += 1;
        }

        let var_count = map.len() * 2;
        let rule_count = rule_count * 2;
        let mut a = vec![0.0_f64; var_count * rule_count];
        let mut b = vec![0.0_f64; rule_count];
        let mut rule = 0;
        for (var, node) in nodes.iter().enumerate() {
            let var = var * 2;
            for instr in &node.list {
                a[rule + var * rule_count] = 1.0;
                a[rule + 1 + (var + 1) * rule_count] = 1.0;

                match *instr {
                    Instruction::At(coords) => {
                        // node == coords
                        b[rule] = coords.x() as f64;
                        b[rule + 1] = coords.y() as f64;
                    }
                    Instruction::Between(l, r) => {
                        // node = (l + r) / 2 => node - l/2 - r/2 = 0
                        let (l, r) = (l * 2, r * 2);
                        a[rule + l as usize * rule_count] = -0.5;
                        a[rule + r as usize * rule_count] = -0.5;
                        a[rule + 1 + (l as usize + 1) * rule_count] = -0.5;
                        a[rule + 1 + (r as usize + 1) * rule_count] = -0.5;
                    }
                    Instruction::From(coords, other) => {
                        // node = other + coords => node - other = coords
                        let other = other * 2;
                        a[rule + other as usize * rule_count] = -1.0;
                        a[rule + 1 + (other as usize + 1) * rule_count] = -1.0;
                        b[rule] = coords.x() as f64;
                        b[rule + 1] = coords.y() as f64;
                    }
                }

                rule += 2;
            }
        }

        let a = DMatrix::from_vec(rule_count, var_count, a);
        let b = DVector::from_vec(b);
        assert_eq!(a.nrows(), b.len(), "dimension mismatch between A and b");
        let svd = a.svd(true, true);
        let sol = svd.solve(&b, 1e-12).map_err(|e| e.to_string()).unwrap();

        fn look_up_solution(sol: &DVector<f64>, idx: u32) -> String {
            let x = sol[idx as usize * 2].round() as i32;
            let y = sol[idx as usize * 2 + 1].round() as i32;
            format!("{},{}", x, y)
        }

        let shovel_idx = look_up("SHOVEL", &mut map, &mut nodes);
        let sol1 = look_up_solution(&sol, shovel_idx);

        let x_idx = look_up("X", &mut map, &mut nodes);
        let sol2 = look_up_solution(&sol, x_idx);

        // fn resolve_inner_2(
        //     idx: u32,
        //     i: usize,
        //     instr: Instruction,
        //     nodes: &mut [Node],
        // ) -> Option<IVec2> {
        //     Some(match instr {
        //         Instruction::Between(a, b) if a == idx => {
        //             println!("found {} {}", nodes[i].name, instr.display(nodes));
        //             let c = resolve(i as u32, nodes)?;
        //             let b = resolve(b, nodes)?;
        //             c * 2 - b
        //         }
        //         Instruction::Between(a, b) if b == idx => {
        //             println!("found {} {}", nodes[i].name, instr.display(nodes));
        //             let c = resolve(i as u32, nodes)?;
        //             let a = resolve(a, nodes)?;
        //             c * 2 - a
        //         }
        //         Instruction::From(offset, a) if a == idx => {
        //             println!("found {} {}", nodes[i].name, instr.display(nodes));
        //             let c = resolve(i as u32, nodes)?;
        //             c - offset
        //         }
        //         _ => return None,
        //     })
        // }
        //
        // fn resolve_inner_1(
        //     _idx: u32,
        //     instr: Instruction,
        //     nodes: &mut [Node],
        // ) -> Option<IVec2> {
        //     Some(match instr {
        //         Instruction::At(coords) => coords,
        //         Instruction::Between(a, b) => {
        //             let a = resolve(a, nodes)?;
        //             let b = resolve(b, nodes)?;
        //             (a + b) / 2
        //         }
        //         Instruction::From(coords, a) => {
        //             let a = resolve(a, nodes)?;
        //             coords + a
        //         }
        //         _ => return None,
        //     })
        // }
        //
        // fn resolve(
        //     idx: u32,
        //     nodes: &mut [Node],
        // ) -> Option<IVec2> {
        //     let instr_len = nodes[idx as usize].list.len();
        //     println!("resolve {} count {instr_len}", nodes[idx as usize].name);
        //
        //     for instr_idx in 0..instr_len {
        //         println!(
        //             "try1 {} {}",
        //             nodes[idx as usize].name,
        //             nodes[idx as usize].list[instr_idx].display(nodes),
        //         );
        //         let instr = nodes[idx as usize].list[instr_idx];
        //         nodes[idx as usize].list[instr_idx] = Instruction::None;
        //         if let Some(at) = resolve_inner_1(idx, instr, nodes) {
        //             println!("solved {} = {at:?}", nodes[idx as usize].name);
        //             nodes[idx as usize].list[instr_idx] = Instruction::At(at);
        //             return Some(at);
        //         }
        //         nodes[idx as usize].list[instr_idx] = instr;
        //     }
        //
        //     for i in 0..nodes.len() {
        //         let instr_len = nodes[i].list.len();
        //         for instr_idx in 0..instr_len {
        //             let instr = nodes[i].list[instr_idx];
        //             nodes[i].list[instr_idx] = Instruction::None;
        //             let at = resolve_inner_2(idx, i, instr, nodes);
        //             nodes[i].list[instr_idx] = instr;
        //             if let Some(at) = at {
        //                 println!("solved1 {} = {at:?}", nodes[idx as usize].name);
        //                 nodes[idx as usize].list.push(Instruction::At(at));
        //                 return Some(at);
        //             }
        //         }
        //     }
        //
        //     println!("oh no {}", nodes[idx as usize].name);
        //
        //     None
        // }
        //
        // // let shovel_idx = look_up("SHOVEL", &mut map, &mut nodes);
        // // let shovel_coords = resolve(shovel_idx, &mut nodes).unwrap();
        // // let sol1 = format!("{},{}", shovel_coords.x(), shovel_coords.y());
        // let sol1 = "10185,13797".to_owned();
        //
        // let x_idx = look_up("X", &mut map, &mut nodes);
        // let x_coords = resolve(x_idx, &mut nodes).unwrap();
        // let sol2 = format!("{},{}", x_coords.x(), x_coords.y());
        // //let sol2 = "42,0".to_owned();

        [Solution::String(sol1), Solution::String(sol2)]
    }

    const EXAMPLES: &'static [Example] = &[
        Example {
            solution: [Solution::Str("2,3"), Solution::Str("22,44")],
            input: "A is at 1,2
B is at 3,4
SHOVEL is between A and B
X is +21,+42 from A
",
        },
        Example {
            solution: [Solution::Str("10185,13797"), Solution::Str("42,0")],
            input: "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B
Y is at +0,+0
Z is at +21,+0
Z is between X and Y
",
        },
    ];
}

struct Node {
    #[expect(unused)]
    name: String,
    list: Vec<Instruction>,
}

#[derive(Debug, Clone, Copy)]
enum Instruction {
    At(IVec2),
    Between(u32, u32),
    From(IVec2, u32),
}

impl Instruction {
    #[expect(unused)]
    fn display(self, nodes: &[Node]) -> String {
        match self {
            Self::At(coords) => format!("At({coords:?})"),
            Self::Between(a, b) =>
                format!(
                    "Between({}, {})",
                    nodes[a as usize].name,
                    nodes[b as usize].name,
                ),
            Self::From(coords, a) =>
                format!("From({coords:?}, {})", nodes[a as usize].name),
        }
    }
}
