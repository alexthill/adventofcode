use aoc_lib_rust::{Day, Example, Solution};

use std::iter;

pub struct Day09;

impl Day for Day09 {

    const PART1: Solution = Solution::U64(7948364570);
    const PART2: Solution = Solution::U64(8651487363);

    fn solve(input: &str) -> [Solution; 2] {
        let h = input.lines().count() + 2;
        let w = input.lines().next().unwrap().len() + 2;
        let mut map = Vec::with_capacity(w * h);

        map.extend(iter::repeat(b'*').take(w - 1));
        map.push(b'\n');
        for line in input.lines() {
            map.push(b'*');
            map.extend(line.bytes());
            map.push(b'\n');
        }
        map.extend(iter::repeat(b'*').take(w - 1));
        map.push(b'\n');

        fn solve_part1(map: &mut [u8], w: usize, h: usize) -> u32 {
            for run in 0.. {
                let mut changed = false;
                for y in 1..h - 1 {
                    for x in 1..w - 1 {
                        let idx = x + y * w;
                        let tile = Tile(map[idx]);
                        let adj = [-1, -(w as i32), 1, (w as i32)]
                            .map(|d| Tile(map[(idx as i32 + d) as usize]));
                        if let Some(new) = tile.reconstruct(adj) {
                            map[idx] = new.0;
                            changed = true;
                        }
                    }
                }

                if !changed {
                    return run;
                }
            }
            0
        }

        fn print_time(map: &[u8], w: usize, h: usize) -> u64 {
            let mut time = 0;
            for y in 1..h - 1 {
                for x in 1..w - 1 {
                    let idx = x + y * w;
                    let tile = Tile(map[idx]);
                    let position_factor = y as u64 + (x as u64 - 1) * 1000;
                    time += position_factor * tile.cost();
                }
            }
            time
        }

        solve_part1(&mut map, w, h);
        let sol1 = print_time(&map, w, h);

        fn conn_sets(map: &[u8], sets: &mut [u32], w: usize) {
            sets.fill(0);
            let mut set_count = 0;
            for (i, &ch) in map.iter().enumerate() {
                if !matches!(ch, b'-' | b'|' | b'F' | b'7' | b'L' | b'J') || sets[i] != 0 {
                    continue;
                }
                set_count += 1;
                let dirs = Tile(ch).entry_dirs(w as i32);
                'dir_loop: for mut dir in dirs {
                    let mut idx = i;
                    while map[idx] != b'.' {
                        dir = Tile(map[idx]).follow(dir, w as i32);
                        idx = ((idx as i32) + dir) as usize;
                        if idx == i {
                            break 'dir_loop;
                        }
                        sets[idx] = set_count;
                    }
                }
                sets[i] = set_count;
            }
        }

        fn solve_part2(map: &mut [u8], sets: &mut [u32], w: usize) {
            'tile_loop: for i in 0..map.len() {
                if map[i] != b'.' || sets[i] == 0 {
                    continue;
                }

                let i = i as i32;
                let mut fits = None;
                for new_ch in [b'-', b'|', b'F', b'7', b'L', b'J'] {
                    let adj = [-1, -(w as i32), 1, (w as i32)]
                        .map(|d| Tile(map[(i + d) as usize]));
                    if !Tile(new_ch).would_fit(adj) {
                        continue;
                    }

                    let [a, b] = Tile(new_ch).entry_dirs(w as i32);
                    let [set_a, set_b] = [a, b].map(|dir| sets[(i - dir) as usize]);
                    if set_a != 0 && set_a == set_b {
                        continue;
                    }

                    if fits.is_some() {
                        continue 'tile_loop;
                    }
                    fits = Some(new_ch);
                }

                let Some(new_ch) = fits else { continue };
                let [a, b] = Tile(new_ch).entry_dirs(w as i32);
                let [set_a, set_b] = [a, b].map(|dir| sets[(i - dir) as usize]);
                sets[i as usize] = set_a;
                map[i as usize] = new_ch;

                let mut idx = i - b;
                let mut dir = -b;
                while map[idx as usize] != b'.' && sets[idx as usize] == set_b {
                    sets[idx as usize] = set_a;
                    dir = Tile(map[idx as usize]).follow(dir, w as i32);
                    idx += dir;
                }
            }
        }

        let mut sets = vec![0; map.len()];
        loop {
            conn_sets(&map, &mut sets, w);
            solve_part2(&mut map, &mut sets, w);
            if solve_part1(&mut map, w, h) == 0 {
                break;
            }
        }

        let sol2 = print_time(&map, w, h);

        [Solution::U64(sol1), Solution::U64(sol2)]
    }

    const EXAMPLES: &'static [Example] = &[
        Example {
            solution: [Solution::U32(50104), Solution::None],
            input: "...
.#.
...",
        },
        Example {
            solution: [Solution::U32(60060), Solution::None],
            input: "....
....
####",
        },
        Example {
            solution: [Solution::U32(290521), Solution::U32(662985)],
            input: "...#..
......
F...F.
L..7..
......
...#..
",
        },
        Example {
            solution: [Solution::U32(1853455), Solution::U32(2663193)],
            input: "..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........",
        },
    ];
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Bool {
    True,
    False,
    Maybe,
}

use Bool::*;

#[derive(Clone, Copy)]
struct Tile(u8);

impl Tile {
    fn as_char(self) -> char {
        char::from_u32(self.0 as u32).unwrap_or('?')
    }

    fn conn_left(self) -> Bool {
        match self.0 {
            b'.' => Maybe,
            b'-' | b'J' | b'7' => True,
            _ => False,
        }
    }

    fn conn_top(self) -> Bool {
        match self.0 {
            b'.' => Maybe,
            b'|' | b'J' | b'L' => True,
            _ => False,
        }
    }

    fn conn_right(self) -> Bool {
        match self.0 {
            b'.' => Maybe,
            b'-' | b'F' | b'L' => True,
            _ => False,
        }
    }

    fn conn_bottom(self) -> Bool {
        match self.0 {
            b'.' => Maybe,
            b'|' | b'F' | b'7' => True,
            _ => False,
        }
    }

    fn entry_dirs(self, w: i32) -> [i32; 2] {
        match self.0 {
            b'-' => [1, -1],
            b'|' => [w, -w],
            b'F' => [-1, -w],
            b'7' => [1, -w],
            b'L' => [-1, w],
            b'J' => [1, w],
            _ => panic!("bad input"),
        }
    }

    fn follow(self, prev_dir: i32, w: i32) -> i32 {
        match self.0 {
            b'-' => prev_dir,
            b'|' => prev_dir,
            b'F' if prev_dir == -1 => w,
            b'F' if prev_dir == -w => 1,
            b'7' if prev_dir == 1 => w,
            b'7' if prev_dir == -w => -1,
            b'L' if prev_dir == w => 1,
            b'L' if prev_dir == -1 => -w,
            b'J' if prev_dir == 1 => -w,
            b'J' if prev_dir == w => -1,
            _ => panic!("{:?}.follow({prev_dir}, {w}) bad input", self.as_char()),
        }
    }

    fn would_fit(self, adj: [Self; 4]) -> bool {
        let l = adj[0].conn_right();
        let t = adj[1].conn_bottom();
        let r = adj[2].conn_left();
        let b = adj[3].conn_top();

        match self.0 {
            b'-' => !(l == False || t == True || r == False || b == True),
            b'|' => !(l == True || t == False || r == True || b == False),
            b'F' => !(l == True || t == True || r == False || b == False),
            b'7' => !(l == False || t == True || r == True || b == False),
            b'L' => !(l == True || t == False || r == False || b == True),
            b'J' => !(l == False || t == False || r == True || b == True),
            _ => panic!("bad input"),
        }
    }

    fn reconstruct(self, adj: [Self; 4]) -> Option<Self> {
        if self.0 != b'.' {
            return None;
        }

        let l = adj[0].conn_right();
        let t = adj[1].conn_bottom();
        let r = adj[2].conn_left();
        let b = adj[3].conn_top();

        match (l, t, r, b) {
            (False, False, _, _) | (_, _, True, True)
                => Some(Self(b'F')),
            (True, True, _, _) | (_, _, False, False)
                => Some(Self(b'J')),
            (_, False, False, _) | (True, _, _, True)
                => Some(Self(b'7')),
            (_, True, True, _) | (False, _, _, False)
                => Some(Self(b'L')),
            (False, _, False, _) | (_, True, _, True)
                => Some(Self(b'|')),
            (True, _, True, _) | (_, False, _, False)
                => Some(Self(b'-')),
            (Maybe, Maybe, Maybe, _) | (Maybe, Maybe, _, Maybe)
            | (Maybe, _, Maybe, Maybe) | (_, Maybe, Maybe, Maybe)
            | (Maybe, Maybe, True, False) // '-' or 'L'
            | (Maybe, Maybe, False, True) // '|' or '7'
            | (Maybe, True, Maybe, False) // 'J' or 'L'
            | (Maybe, True, False, Maybe) // '|' or 'J'
            | (Maybe, False, Maybe, True) // 'F' or '7'
            | (Maybe, False, True, Maybe) // '-' or 'F'
            | (True, Maybe, Maybe, False) // '-' or 'J'
            | (True, Maybe, False, Maybe) // 'J' or '7'
            | (True, False, Maybe, Maybe) // '-' or '7'
            | (False, Maybe, Maybe, True) // '|' or 'F'
            | (False, Maybe, True, Maybe) // 'F' or 'J'
            | (False, True, Maybe, Maybe) // '|' or 'L'
                => None
        }
    }

    fn cost(self) -> u64 {
        match self.0 {
            b'|' => 2,
            b'-' => 3,
            b'F' => 5,
            b'7' => 7,
            b'L' => 11,
            b'J' => 13,
            _ => 0,
        }
    }
}
