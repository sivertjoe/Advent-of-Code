use std::collections::*;

fn parse(input: &[String]) -> Map {
    input.iter().map(|line| line.chars().collect()).collect()
}

type Map = Vec<Vec<char>>;

fn get(map: &Map, (y, x): (isize, isize)) -> Option<char> {
    map.get(y as usize)?.get(x as usize).copied()
}

fn positions(map: &Map) -> impl Iterator<Item = (isize, isize)> + '_ {
    (0..map.len()).flat_map(|y| (0..map[y].len()).map(move |x| (y as isize, x as isize)))
}

fn no_way_up(map: &Map, p @ (y, x): (isize, isize)) -> bool {
    match get(map, (y - 1, x)) {
        None => true,
        Some('.') => false,
        Some(_) => !can_attach_up(map, p),
    }
}
fn no_way_down(map: &Map, p @ (y, x): (isize, isize)) -> bool {
    match get(map, (y + 1, x)) {
        None => true,
        Some('.') => false,
        Some(_) => !can_attach_down(map, p),
    }
}

fn no_way_left(map: &Map, p @ (y, x): (isize, isize)) -> bool {
    match get(map, (y, x - 1)) {
        None => true,
        Some('.') => false,
        Some(_) => !can_attach_left(map, p),
    }
}

fn no_way_right(map: &Map, p @ (y, x): (isize, isize)) -> bool {
    match get(map, (y, x + 1)) {
        None => true,
        Some('.') => false,
        Some(_) => !can_attach_right(map, p),
    }
}

fn can_attach_left(map: &Map, (y, x): (isize, isize)) -> bool {
    get(map, (y, x - 1)).is_some_and(|ch| ['-', 'L', 'F'].contains(&ch))
}
fn can_attach_right(map: &Map, (y, x): (isize, isize)) -> bool {
    get(map, (y, x + 1)).is_some_and(|ch| ['-', 'J', '7'].contains(&ch))
}
fn can_attach_up(map: &Map, (y, x): (isize, isize)) -> bool {
    get(map, (y - 1, x)).is_some_and(|ch| ['|', '7', 'F'].contains(&ch))
}
fn can_attach_down(map: &Map, (y, x): (isize, isize)) -> bool {
    get(map, (y + 1, x)).is_some_and(|ch| ['|', 'L', 'J'].contains(&ch))
}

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

fn print_time(map: &Map) -> usize {
    positions(map)
        .map(|p @ (y, x)| {
            let cost = match get(map, p).unwrap() {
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

const SHAPES: [(char, [bool; 4]); 6] = [
    ('|', [true, true, false, false]),
    ('-', [false, false, true, true]),
    ('F', [false, true, false, true]),
    ('7', [false, true, true, false]),
    ('L', [true, false, false, true]),
    ('J', [true, false, true, false]),
];
const OFFSETS: [(isize, isize); 4] = [(-1, 0), (1, 0), (0, -1), (0, 1)];

fn candidates(map: &Map, p: (isize, isize)) -> Vec<char> {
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

    SHAPES
        .iter()
        .filter(|(_, dirs)| {
            (0..4).all(|i| !(required[i] || forbidden[i]) || dirs[i] == required[i])
        })
        .map(|&(ch, _)| ch)
        .collect()
}

fn neighbours((y, x): (isize, isize)) -> impl Iterator<Item = (isize, isize)> {
    OFFSETS.iter().map(move |(dy, dx)| (y + dy, x + dx))
}

fn propagate(map: &mut Map, mut changed: Vec<(isize, isize)>) -> Option<Vec<(isize, isize)>> {
    let mut todo: Vec<_> = changed.iter().flat_map(|&p| neighbours(p)).collect();

    while let Some(p @ (y, x)) = todo.pop() {
        if get(map, p) != Some('.') {
            continue;
        }

        match candidates(map, p)[..] {
            [] => return None,
            [ch] => {
                map[y as usize][x as usize] = ch;
                changed.push(p);
                todo.extend(neighbours(p));
            }
            _ => {}
        }
    }

    Some(changed)
}

fn connections(map: &Map, (y, x): (isize, isize)) -> Vec<(isize, isize)> {
    let Some((_, dirs)) = SHAPES.iter().find(|(ch, _)| get(map, (y, x)) == Some(*ch)) else {
        return vec![];
    };
    (0..4)
        .filter(|&i| dirs[i])
        .map(|i| (y + OFFSETS[i].0, x + OFFSETS[i].1))
        .collect()
}

fn walk(map: &Map, start: (isize, isize), mut next: (isize, isize)) -> (Vec<(isize, isize)>, bool) {
    let (mut prev, mut trail) = (start, vec![start]);

    while next != start {
        let &[a, b] = &connections(map, next)[..] else {
            return (trail, false);
        };
        trail.push(next);
        (prev, next) = (next, if a == prev { b } else { a });
    }

    (trail, true)
}

fn has_small_loop(map: &Map, changed: &[(isize, isize)]) -> bool {
    let traces = map.iter().flatten().filter(|&&ch| ch != '#').count();
    let mut seen = HashSet::new();

    for &p in changed {
        let &[a, b] = &connections(map, p)[..] else {
            continue;
        };
        if seen.contains(&p) {
            continue;
        }

        let (forward, closed) = walk(map, p, a);
        if closed && forward.len() < traces {
            return true;
        }
        seen.extend(forward);
        seen.extend(walk(map, p, b).0);
    }

    false
}

fn solve(mut map: Map, changed: Vec<(isize, isize)>) -> Option<Map> {
    let changed = propagate(&mut map, changed)?;
    if has_small_loop(&map, &changed) {
        return None;
    }

    let Some(p @ (y, x)) = positions(&map).find(|&p| get(&map, p) == Some('.')) else {
        return Some(map);
    };

    candidates(&map, p).into_iter().find_map(|ch| {
        let mut guess = map.clone();
        guess[y as usize][x as usize] = ch;
        solve(guess, vec![p])
    })
}

fn task_one(input: &[String]) -> usize {
    let mut map = parse(input);

    loop {
        let mut changed = false;

        for p @ (y, x) in positions(&map).collect::<Vec<_>>() {
            if get(&map, p) != Some('.') {
                continue;
            }

            if let Some(ch) = deduce(&map, p) {
                map[y as usize][x as usize] = ch;
                changed = true;
            }
        }

        if !changed {
            break;
        }
    }

    print_time(&map)
}

fn task_two(input: &[String]) -> usize {
    let map = parse(input);
    let everything = positions(&map).collect();
    print_time(&solve(map, everything).unwrap())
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
