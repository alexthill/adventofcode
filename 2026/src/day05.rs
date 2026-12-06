use aoc_lib_rust::{Day, Example, Solution};

pub struct Day05;

impl Day for Day05 {

    const PART1: Solution = Solution::U32(22743);
    const PART2: Solution = Solution::U32(42939414);

    fn solve(input: &str) -> [Solution; 2] {
        let buttons = input.as_bytes()
            .split(|ch| *ch == b' ')
            .map(|part| {
                match part[1] {
                    b'*' => Button::Mul(part[2] - b'0'),
                    b'/' => Button::Div(part[2] - b'0'),
                    b'o' => Button::Oct,
                    b'b' => Button::Bksp,
                    n if part.len() == 3 => Button::Value(n - b'0'),
                    n if part.len() == 6 => Button::Replace(n - b'0', part[4] - b'0'),
                    _ => unreachable!("invalid button"),
                }
            })
            .collect::<Vec<Button>>();

        fn check(depth: u8, buttons: &[Button], num: u32, found: &mut[bool]) -> u32 {
            if depth == 0 {
                return if found[num as usize] {
                    0
                } else {
                    found[num as usize] = true;
                    num
                }
            }

            let mut count = 0;
            for button in buttons {
                let num = button.apply(num);
                count += check(depth - 1, buttons, num, found);
            }
            count
        }

        let mut found = [false; 1000];
        let sol1 = check(3, &buttons, 0, &mut found);

        let mut sol2 = 0;
        let mut found = [false; 10000];
        let mut queue = Vec::with_capacity(5000);
        queue.push(0);
        while let Some(num) = queue.pop() {
            for button in &buttons {
                let next = button.apply(num);
                if !found[next as usize] {
                    found[next as usize] = true;
                    sol2 += next;
                    queue.push(next);
                }
            }
        }

        [Solution::U32(sol1), Solution::U32(sol2)]
    }

    const EXAMPLES: &'static [Example] = &[
        Example {
            solution: [Solution::U32(4268), Solution::U32(35332647)],
            input: "[9] [*9] [/2] [1->9] [oct] [bksp]",
        },
    ];
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Button {
    Value(u8),
    Mul(u8),
    Div(u8),
    Replace(u8, u8),
    Oct,
    Bksp,
}

impl Button {
    fn apply(self, mut num: u32) -> u32 {
        match self {
            Self::Value(_) if num > 999 => num,
            Self::Value(a) => num * 10 + a as u32,
            Self::Mul(a) => {
                let out = num * a as u32;
                if out > 9999 { num } else { out }
            }
            Self::Div(a) => num / a as u32,
            Self::Replace(0, b) if num == 0 => b as u32,
            Self::Replace(a, b) => {
                let mut out = 0;
                let mut place = 1;
                while num != 0 {
                    let d = num % 10;
                    if d == a as u32 {
                        out += b as u32 * place;
                    } else {
                        out += d as u32 * place;
                    }
                    num /= 10;
                    place *= 10;
                }
                out
            }
            Self::Oct if num > 4095 => num,
            Self::Oct => {
                let mut out = 0;
                let mut place = 1;
                while num != 0 {
                    out += num % 8 * place;
                    num /= 8;
                    place *= 10;
                }
                out
            }
            Self::Bksp => num / 10
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn day05_button_replace() {
        let button = Button::Replace(1, 2);
        assert_eq!(button.apply(12345110).to_string(), "22345220");
    }

    #[test]
    fn day05_button_replace_zero() {
        let button = Button::Replace(0, 2);
        assert_eq!(button.apply(0).to_string(), "2");
    }

    #[test]
    fn day05_button_oct() {
        let button = Button::Oct;
        assert_eq!(button.apply(123).to_string(), "173");
        assert_eq!(button.apply(173).to_string(), "255");
    }
}
