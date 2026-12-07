use aoc_lib_rust::{Day, Example, Solution};

pub struct Day06;

impl Day for Day06 {

    const PART1: Solution = Solution::U32(1487);
    const PART2: Solution = Solution::Str("42,55");

    fn solve2(input: &str, is_example: bool) -> [Solution; 2] {
        fn parse(num: &[u8]) -> usize {
            let mut n = 0;
            for &ch in num {
                n = n * 10 + (ch - b'0') as usize;
            }
            n
        }

        fn look_up(num: &[u8], count: &mut usize, map: &mut [u16], nodes: &mut Vec<Node>) {
            let n = parse(num);
            assert_ne!(n, 0);

            if map[n] == u16::MAX {
                let idx = *count;
                *count += 1;
                assert_eq!(nodes.len(), idx);
                nodes.push(Node::new(n as u16));
                map[n] = idx as u16;
            }
        }

        let mut count = 0;
        let mut map = [u16::MAX; 2027];
        let mut nodes = Vec::with_capacity(2026);
        for num in input.as_bytes().split(|ch| matches!(*ch, b'\n' | b'-' | b',')) {
            look_up(num, &mut count, &mut map, &mut nodes);
        }

        for line in input.as_bytes().split(|ch| *ch == b'\n') {
            let mut parts = line.split(|ch| matches!(*ch, b'-' | b','));
            let n = parse(parts.next().unwrap());
            let a = map[n] as usize;
            for b in parts {
                let b = map[parse(b)] as usize;
                nodes[a].add_adj(b as u16);
                nodes[b].add_adj(a as u16);
            }
        }

        let mut queue = Vec::with_capacity(count);
        let mut edge_idx = 0;
        for node in &mut nodes {
            if node.adj_count() == 2 {
                node.coords = [0; 2];
                let mut adj = node.adj();
                edge_idx = adj.next().unwrap() as usize;
                queue.extend(adj.map(|x| x as usize));
                break;
            }
        }

        assert_eq!(queue.len(), 1, "failed to find edge");

        let w = count.isqrt() as i16 - 1;
        let mut round = 0;
        let mut queue_next = Vec::with_capacity(count);
        let mut phase1 = true;
        loop {
            round += 1;
            nodes[edge_idx].coords = if phase1 { [round, 0] } else { [w, round - w] };

            for idx in queue.drain(..) {
                if nodes[idx].coords != [i16::MAX; 2] {
                    continue;
                }

                let mut a = None;
                let mut b = None;
                for adj in nodes[idx].adj() {
                    let adj = adj as usize;
                    if nodes[adj].coords == [i16::MAX; 2] {
                        queue_next.push(adj);
                    } else if a.is_none() {
                        a = Some(adj);
                    } else if b.is_none() {
                        b = Some(adj);
                    } else {
                        unreachable!();
                    }
                }

                if let Some(b) = b {
                    let a = a.unwrap();
                    nodes[idx].coords = [
                        nodes[a].coords[0].max(nodes[b].coords[0]),
                        nodes[a].coords[1].max(nodes[b].coords[1]),
                    ];
                } else {
                    nodes[idx].coords = if phase1 { [0, round] } else { [round - w, w] };
                }
            }
            std::mem::swap(&mut queue, &mut queue_next);

            if nodes[edge_idx].adj_count() == 2 {
                phase1 = false;
            }

            if let Some(idx) = nodes[edge_idx].adj().find(|idx| {
                let adj = nodes[*idx as usize];
                adj.coords == [i16::MAX; 2] && adj.adj_count() < 4
            }) {
                edge_idx = idx as usize;
            } else {
                break;
            }
        }

        let sol1 = nodes.iter().find(|node| node.coords == [w / 2; 2]).unwrap().id as u32;

        let (specific, find) = if is_example {
            ([[11, 20], [10, 22], [12, 20]], 7)
        } else {
            ([[47, 30], [29, 59], [56, 35]], 2026)
        };
        let node_coords = [1, 2, 3, find].map(|id| {
            nodes.iter().find(|node| node.id == id).unwrap().coords
        });
        let mut sol2 = String::new();
        for matrix in TRANSFORMS {
            let [p1, p2, p3, pfind] = node_coords.map(|coords| transform(coords, matrix));
            if sub(p1, p2) == sub(specific[0], specific[1])
                && sub(p1, p3) == sub(specific[0], specific[2])
                && sub(p2, p3) == sub(specific[1], specific[2])
            {
                let offset = sub(specific[0], p1);
                let p = add(pfind, offset);
                sol2 = format!("{},{}", p[0], p[1]);
                break;
            }
        }

        [Solution::U32(sol1), Solution::String(sol2)]
    }

    const EXAMPLES: &'static [Example] = &[
        Example {
            solution: [Solution::U32(6), Solution::Str("12,22")],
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

#[derive(Debug, Clone, Copy)]
struct Node {
    id: u16,
    adj: [u16; 4],
    coords: [i16; 2],
}

impl Node {
    fn new(id: u16) -> Self {
        Self {
            id,
            adj: [u16::MAX; 4],
            coords: [i16::MAX; 2],
        }
    }

    fn add_adj(&mut self, node: u16) {
        for adj in &mut self.adj {
            if *adj == u16::MAX {
                *adj = node;
                break;
            }
            if *adj == node {
                break;
            }
        }
    }

    fn adj(&self) -> impl Iterator<Item = u16> {
        self.adj.iter().copied().take_while(|x| *x != u16::MAX)
    }

    fn adj_count(&self) -> u8 {
        self.adj().count() as u8
    }
}

const TRANSFORMS: [[i16; 4]; 8] = [
    [ 1, 0, 0, 1],
    [-1, 0, 0, 1],
    [ 1, 0, 0,-1],
    [-1, 0, 0,-1],
    [ 0, 1, 1, 0],
    [ 0,-1, 1, 0],
    [ 0, 1,-1, 0],
    [ 0,-1,-1, 0],
];

fn transform(coords: [i16; 2], matrix: [i16; 4]) -> [i16; 2] {
    [
        coords[0] * matrix[0] + coords[1] * matrix[1],
        coords[0] * matrix[2] + coords[1] * matrix[3],
    ]
}

fn sub(a: [i16; 2], b: [i16; 2]) -> [i16; 2] {
    [a[0] - b[0], a[1] - b[1]]
}

fn add(a: [i16; 2], b: [i16; 2]) -> [i16; 2] {
    [a[0] + b[0], a[1] + b[1]]
}
