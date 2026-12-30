use aoc_lib_rust::{Day, Example, Solution};

use std::collections::{HashMap, VecDeque};

const MAX_RECURISVE_EXPANSION: usize = 8;

struct Context<'m> {
    width: usize,
    map: &'m [u8],
    room_mapping: HashMap<char, usize>,
    rooms: Vec<Room>,
    distances: Vec<[[[u64; 4]; 4]; MAX_RECURISVE_EXPANSION + 1]>,
    queue: VecDeque<(i32, usize, u64)>,
}

impl<'m> Context<'m> {
    fn new(width: usize, map: &'m [u8], cap: usize) -> Self {
        Self {
            width,
            map,
            room_mapping: HashMap::with_capacity(cap),
            rooms: Vec::with_capacity(cap),
            distances: Vec::with_capacity(cap),
            queue: VecDeque::new(),
        }
    }
}

impl Context<'_> {
    fn add_room(&mut self, room: Room) {
        self.room_mapping.insert(room.name, self.rooms.len());
        self.rooms.push(room);
        self.distances.push([[[0; 4]; 4]; MAX_RECURISVE_EXPANSION + 1]);
    }

    fn find_shortes_paths(&mut self, room_idx: usize, depth: usize) {
        let w = self.width;
        let h = w - 1;
        let entries = [h / 2 * w, w / 2 - 1, h / 2 * w + w - 2, w * h - w / 2 - 1];
        let rev_dirs = [-1, -(w as i32), 1, w as i32];
        for (i, start) in entries.into_iter().enumerate() {
            for ((j, end), rev_dir) in entries.into_iter().enumerate().zip(rev_dirs) {
                let dist = self.find_shortest_path(
                    room_idx,
                    depth,
                    i,
                    start as i32,
                    end as i32 + rev_dir,
                );
                self.distances[room_idx][depth][i][j] = dist;
            }
        }
    }

    fn find_shortest_path(
        &mut self,
        room_idx: usize,
        depth: usize,
        start_dir_idx: usize,
        start: i32,
        end: i32,
    ) -> u64 {
        let room = &self.rooms[room_idx];
        let w = self.width as i32;
        let dirs = [1, w, -1, -w];

        self.queue.clear();
        self.queue.push_back((start, start_dir_idx, 0));

        while let Some((pos, last_dir_idx, dist)) = self.queue.pop_front() {
            for (dir_idx, dir) in dirs.into_iter().enumerate() {
                if (dir_idx + 2) % 4 == last_dir_idx {
                    continue;
                }

                let next = pos + dir;
                let add_dist = if depth == 0 {
                    if next == end {
                        return dist + 1;
                    }
                    if room.get_mundane(next, self.map) != b'.' {
                        continue;
                    }
                    1
                } else {
                    let rec_room_name = room.get_recursive(pos, self.map);
                    let ch = char::from_u32(rec_room_name as u32).unwrap();
                    let Some(rec_room_idx) = self.room_mapping.get(&ch) else {
                        continue;
                    };

                    let i = last_dir_idx;
                    let j = (dir_idx + 2) % 4;
                    let rec_dist = self.distances[*rec_room_idx][depth - 1][i][j];
                    if rec_dist == 0 {
                        continue;
                    }
                    if next == end {
                        return dist + rec_dist;
                    }
                    rec_dist
                };

                self.queue.push_back((next, dir_idx, dist + add_dist));
            }
        }

        0
    }
}

struct Room {
    name: char,
    recursive: i32,
    mundane: i32,
}

impl Room {
    fn get_mundane(&self, offset: i32, map: &[u8]) -> u8 {
        map.get((self.mundane + offset) as usize).copied().unwrap_or(b'-')
    }

    fn get_recursive(&self, offset: i32, map: &[u8]) -> u8 {
        map.get((self.recursive + offset) as usize).copied().unwrap_or(b'-')
    }
}

pub struct Day12;

impl Day for Day12 {

    const PART1: Solution = Solution::U64(1085297495212580);
    const PART2: Solution = Solution::None;

    fn solve(input: &str) -> [Solution; 2] {
        let h = input.lines().nth(2).unwrap().len();
        let w = h + 1;
        let mut idx = 0;
        let mut context = Context::new(w, input.as_bytes(), 36);
        while idx < input.len() {
            let name = char::from_u32(input.as_bytes()[idx + 6] as u32).unwrap();
            let room = Room {
                name,
                recursive: (idx + "Room 'H':\n\n".len()) as i32,
                mundane: (idx + "Room 'H':\n\n".len() + w * h + 1) as i32,
            };
            context.add_room(room);
            idx += "Room 'H':\n\n".len() + 2 * w * h + 3;
        }

        for depth in 0..=MAX_RECURISVE_EXPANSION {
            for room_idx in 0..context.rooms.len() {
                context.find_shortes_paths(room_idx, depth);
            }
        }

        let h = w - 1;
        let room_idx = *context.room_mapping.get(&'T').unwrap();
        let sol1 = context.find_shortest_path(
            room_idx,
            MAX_RECURISVE_EXPANSION + 1,
            0,
            (h / 2 * w) as i32,
            (h / 2 * w + w - 1) as i32,
        ) - 1;

        [Solution::U64(sol1), Solution::None]
    }

    const EXAMPLES: &'static [Example] = &[
        Example {
            solution: [Solution::U32(19472200), Solution::None],
            input: r#"Room "T":

92tt9
2929t
TTt2T
ttt29
99t9t

##.##
##..#
..#..
#...#
##.##


Room "t":

t9tt9
9t2tt
t9t9t
tt22t
9tt29

##.##
##..#
..#..
#..##
##.##


Room "9":

92229
ttt9t
t2ttt
t9t29
9tt9t

##.##
###.#
..#..
#.###
##.##


Room "2":

92299
222t2
222t2
9t222
29229

##.##
#..##
..#..
##..#
##.##"#,
        },
    ];
}
