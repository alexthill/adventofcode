use aoc_lib_rust::{Day, Example, Solution};

use std::collections::VecDeque;

pub struct Day06;

impl Day for Day06 {

    const PART1: Solution = Solution::None;
    const PART2: Solution = Solution::None;

    fn solve(input: &str) -> [Solution; 2] {
        fn parse(num: &[u8]) -> usize {
            let mut n = 0;
            for &ch in num {
                n = n * 10 + (ch - b'0') as usize;
            }
            n
        }

        fn look_up(num: &[u8], count: &mut usize, map: &mut[u16]) -> u16 {
            let n = parse(num);
            if map[n] == u16::MAX {
                map[n] = *count as u16;
                *count += 1;
            }
            map[n]
        }

        let mut count = 0;
        let mut map = [u16::MAX; 2027];
        let mut reverse_map = [u16::MAX; 2027];
        for num in input.as_bytes().split(|ch| matches!(*ch, b'\n' | b'-' | b',')) {
            let n = look_up(num, &mut count, &mut map);
            reverse_map[n as usize] = parse(num) as u16;
        }

        let mut adj = vec![false; count * count];
        for line in input.as_bytes().split(|ch| *ch == b'\n') {
            let mut parts = line.split(|ch| matches!(*ch, b'-' | b','));
            let a = map[parse(parts.next().unwrap())] as usize;
            for b in parts {
                let b = map[parse(b)] as usize;
                adj[a * count + b] = true;
                adj[b * count + a] = true;
            }
        }

        let mut queue = VecDeque::with_capacity(count);
        let mut found = vec![false; count];
        let mut to_find = count;
        for (i, row) in adj.chunks(count).enumerate() {
            let count = row.iter().filter(|x| **x).count();
            if count < 4 {
                queue.push_back(i);
                to_find -= 1;
                found[i] = true;
            }
        }

        let mut sol1 = 0;
        'outer: while let Some(n) = queue.pop_front() {
            for (i, &is_adj) in adj[n * count..n * count + count].iter().enumerate() {
                if is_adj && !found[i] {
                    found[i] = true;
                    queue.push_back(i);
                    to_find -= 1;
                    if to_find == 0 {
                        sol1 = reverse_map[i] as u32;
                        break 'outer;
                    }
                }
            }
        }

        [Solution::U32(sol1), Solution::None]
    }

    const EXAMPLES: &'static [Example] = &[
        Example {
            solution: [Solution::U32(6), Solution::None],
            input: "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3",
        },
    ];
}
