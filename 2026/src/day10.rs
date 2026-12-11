use aoc_lib_rust::{Day, Example, Solution};

use std::collections::{HashSet, VecDeque};

pub struct Day10;

impl Day for Day10 {

    const PART1: Solution = Solution::U64(30594170880);
    const PART2: Solution = Solution::U64(594958000);

    fn solve(input: &str) -> [Solution; 2] {
        fn find_shortes_path1(
            map: &[u8],
            visited: &mut [bool],
            w: usize,
            x: usize,
            y: usize,
            queue: &mut VecDeque<(i32, u32)>,
        ) -> u32 {
            let start = x + y * w;
            assert_eq!(map[start], b'@', "{x},{y} {w}\n{}", String::from_utf8_lossy(map));
            queue.clear();
            queue.push_back((start as i32, 0));

            while let Some((pos, depth)) = queue.pop_front() {
                for d in [1, -1, w as i32, -(w as i32)] {
                    let next = pos + d;

                    if map[next as usize] == b'S' {
                        return depth + 1;
                    }

                    if !visited[next as usize] && map[next as usize] != b'#' {
                        visited[next as usize] = true;
                        queue.push_back((next, depth + 1));
                    }
                }
            }

            panic!("found no path");
        }

        fn find_shortes_path2(map: &[u8], w: usize, robots: &[usize]) -> u64 {
            fn set_pos(store: &mut u128, idx: u32, bits: u32, pos: i32) {
                let shift = idx * bits;
                *store = *store & !((!(!0 << bits)) << shift) | ((pos as u128) << shift);
            }

            fn get_pos(store: u128, idx: u32, bits: u32) -> i32 {
                let shift = idx * bits;
                ((store >> shift) & !(!0 << bits)) as i32
            }

            let robot_count = robots.len() as u32;
            assert!(robot_count <= 12, "too many robots");
            let bits = u32::BITS - (map.len() as u32).leading_zeros();
            assert!(bits * robot_count <= u128::BITS, "too many bits {}", bits * robot_count);

            let mut store = 0;
            for (i, &pos) in robots.iter().enumerate() {
                let [x, y] = [pos % w, pos / w];
                assert_eq!(map[pos], b'@', "{x},{y} {w}\n{}", String::from_utf8_lossy(map));
                set_pos(&mut store, i as u32, bits, pos as i32);
            }

            let mut visited = HashSet::with_capacity(128);
            let mut queue = VecDeque::with_capacity(32);
            queue.push_back((store, 0));

            while let Some((store, depth)) = queue.pop_front() {
                for d in [1, -1, w as i32, -(w as i32)] {
                    let mut next_store = 0;
                    let mut goal_count = 0;
                    for i in 0..robot_count {
                        let pos = get_pos(store, i, bits) + d;
                        let next = if map[pos as usize] == b'#' { pos - d } else { pos };
                        set_pos(&mut next_store, i, bits, next);
                        goal_count += (map[next as usize] == b'S') as u8;
                    }

                    if goal_count == robot_count as u8 {
                        return depth as u64 + 1;
                    }

                    if visited.insert(next_store) {
                        queue.push_back((next_store, depth + 1));
                    }
                }
            }

            panic!("found no path, visited {}", visited.len());
        }

        let map = input.as_bytes();
        let mut sol1 = 1;
        let mut sol2 = 1;
        let mut region_score = 0;
        let mut visited = vec![false; input.len()];
        let mut queue = VecDeque::with_capacity(32);
        let mut offset_count = 0;
        let mut map_offset = 0;
        let mut w = 0;
        let mut y = 0;
        let mut robots = Vec::with_capacity(16);
        for line in input.lines() {
            offset_count += line.len() + 1;

            if line.is_empty() {
                sol1 *= region_score as u64;
                sol2 *= find_shortes_path2(&map[map_offset..offset_count], w, &robots);
                region_score = 0;
                map_offset = offset_count;
                y = 0;
                robots.clear();
                continue;
            }

            for (x, ch) in line.bytes().enumerate() {
                if ch == b'@' {
                    robots.push(x + y * w);
                    region_score += find_shortes_path1(
                        &map[map_offset..],
                        &mut visited[map_offset..],
                        w,
                        x,
                        y,
                        &mut queue,
                    );
                }
            }

            y += 1;
            w = line.len() + 1;
        }
        sol1 *= region_score as u64;
        sol2 *= find_shortes_path2(&map[map_offset..], w, &robots);

        [Solution::U64(sol1), Solution::U64(sol2)]
    }

    const EXAMPLES: &'static [Example] = &[
        Example {
            solution: [Solution::U32(48384), Solution::U32(11424)],
            input: "###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################

#########################
#@..#.#@....#@..#.#@....#
#.###.#.#####.#.#.#####.#
#.....#.#...#.#.#.#.#...#
#####.#.#.###.###.#.#.###
#....S#....S#....S#....S#
#########################

#########################
#@..#...#@....#.#@......#
#.#.#.#.#.#####.#.#.#####
#.#...#.#.#.....#.#.....#
#.#######.#.###.#.#####.#
#...#...#.#...#.#.#...#.#
#.#.#.###.###.#.#.###.#.#
#.#....S#.....#S#...#..S#
#########################",
        },
    ];
}
