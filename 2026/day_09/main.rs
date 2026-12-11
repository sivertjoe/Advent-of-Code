use std::collections::*;

fn parse(input: &[String]) -> HashMap<(isize, isize), char> {
    let mut map = HashMap::new();
    for (y, line) in input.iter().enumerate() {
        for (x, ch) in line.chars().enumerate() {
            map.insert((y as isize, x as isize), ch);
        }
    }
    map
}

type Map = HashMap<(isize, isize), char>;

fn no_way_up(map: &Map, p @ (y, x): (isize, isize)) -> bool {
    match map.get(&(y - 1, x)) {
        None => true,
        Some('.') => false,
        Some(_) => !can_attach_up(map, p),
    }
}
fn no_way_down(map: &Map, p @ (y, x): (isize, isize)) -> bool {
    match map.get(&(y + 1, x)) {
        None => true,
        Some('.') => false,
        Some(_) => !can_attach_down(map, p),
    }
}

fn no_way_left(map: &Map, p @ (y, x): (isize, isize)) -> bool {
    match map.get(&(y, x - 1)) {
        None => true,
        Some('.') => false,
        Some(_) => !can_attach_left(map, p),
    }
}

fn no_way_right(map: &Map, p @ (y, x): (isize, isize)) -> bool {
    match map.get(&(y, x + 1)) {
        None => true,
        Some('.') => false,
        Some(_) => !can_attach_right(map, p),
    }
}

fn line_separator(map: &Map, p @ (y, x): (isize, isize)) -> bool {
    map.get(&(y, x)).is_some_and(|ch| *ch == '.')
        && can_attach_left(map, p)
        && can_attach_right(map, p)
}

fn bar_separator(map: &Map, p @ (y, x): (isize, isize)) -> bool {
    map.get(&(y, x)).is_some_and(|ch| *ch == '.')
        && can_attach_up(map, p)
        && can_attach_down(map, p)
}

fn can_attach_left(map: &Map, (y, x): (isize, isize)) -> bool {
    map.get(&(y, x - 1))
        .is_some_and(|ch| ['-', 'L', 'F'].contains(ch))
}
fn can_attach_right(map: &Map, (y, x): (isize, isize)) -> bool {
    map.get(&(y, x + 1))
        .is_some_and(|ch| ['-', 'J', '7'].contains(ch))
}
fn can_attach_up(map: &Map, (y, x): (isize, isize)) -> bool {
    map.get(&(y - 1, x))
        .is_some_and(|ch| ['|', '7', 'F'].contains(ch))
}
fn can_attach_down(map: &Map, (y, x): (isize, isize)) -> bool {
    map.get(&(y + 1, x))
        .is_some_and(|ch| ['|', 'L', 'J'].contains(ch))
}

const DIRS: [(isize, isize, &str); 4] =
    [(-1, 0, "|7F"), (1, 0, "|LJ"), (0, -1, "-LF"), (0, 1, "-J7")];

fn deduce(map: &Map, p: (isize, isize)) -> Option<char> {
    let required = [
        can_attach_up(map, p),
        can_attach_down(map, p),
        can_attach_left(map, p),
        can_attach_right(map, p),
    ];

    let forbidden = [
        no_way_up(map, p),
        no_way_down(map, p),
        no_way_left(map, p),
        no_way_right(map, p),
    ];

    let directions = if required.iter().filter(|&&b| b).count() == 2 {
        required
    } else if forbidden.iter().filter(|&&b| b).count() == 2 {
        forbidden.map(|b| !b)
    } else {
        return None;
    };

    // Up, Down, Left, Right
    match directions {
        [true, true, false, false] => Some('|'),
        [false, false, true, true] => Some('-'),
        [false, true, false, true] => Some('F'),
        [false, true, true, false] => Some('7'),
        [true, false, false, true] => Some('L'),
        [true, false, true, false] => Some('J'),
        _ => None,
    }
}

fn task_one(input: &[String]) -> usize {
    let mut map = parse(input);

    loop {
        let mut changed = false;

        for p in map.keys().copied().collect::<Vec<_>>() {
            if map[&p] != '.' {
                continue;
            }

            if let Some(ch) = deduce(&map, p) {
                map.insert(p, ch);
                changed = true;
            }
        }

        if !changed {
            break;
        }
    }

    map.iter()
        .map(|(&(y, x), &ch)| {
            let cost = match ch {
                '|' => 2,
                '-' => 3,
                'F' => 5,
                '7' => 7,
                'L' => 11,
                'J' => 13,
                _ => 0,
            };

            cost * (1 + y as usize + 1000 * x as usize)
        })
        .sum()
}

fn task_two(input: &[String]) -> usize {
    0
}

fn main() {
    let input = read_input(get_input_file());
    time(Task::One, task_one, &input);
    time(Task::Two, task_two, &input);
}

fn read_input<P>(path: P) -> Vec<String>
where
    P: AsRef<std::path::Path>,
{
    std::fs::read_to_string(path)
        .unwrap()
        .lines()
        .map(String::from)
        .collect()
}

enum Task {
    One,
    Two,
}

fn time<F, T, U>(task: Task, f: F, arg: T)
where
    F: Fn(T) -> U,
    U: std::fmt::Display,
{
    let t = std::time::Instant::now();
    let res = f(arg);
    let elapsed = t.elapsed();
    let fmt = std::env::var("TASKUNIT").unwrap_or("ms".to_owned());

    let (u, elapsed) = match fmt.as_str() {
        "ms" => ("ms", elapsed.as_millis()),
        "ns" => ("ns", elapsed.as_nanos()),
        "us" => ("Î¼s", elapsed.as_micros()),
        "s" => ("s", elapsed.as_secs() as u128),
        _ => panic!("unsupported time format"),
    };

    match task {
        Task::One => {
            println!("({}{u})\tTask one: \x1b[0;34;34m{}\x1b[0m", elapsed, res);
        }
        Task::Two => {
            println!("({}{u})\tTask two: \x1b[0;33;10m{}\x1b[0m", elapsed, res);
        }
    };
}

fn get_input_file() -> String {
    std::env::args()
        .nth(1)
        .unwrap_or_else(|| "input".to_string())
}
