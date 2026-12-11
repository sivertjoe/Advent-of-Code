use rustc_hash::FxHashMap;
use std::collections::*;

type Grid = Vec<Vec<char>>;
type Point = (usize, usize);

fn parse(input: &[String]) -> Vec<Grid> {
    input
        .split(|line| line.is_empty())
        .map(|lines| lines.iter().map(|line| line.chars().collect()).collect())
        .collect()
}

fn ns(p: Point) -> [Point; 4] {
    [
        (p.0 + 1, p.1),
        (p.0 - 1, p.1),
        (p.0, p.1 + 1),
        (p.0, p.1 - 1),
    ]
}

fn bfs(grid: &Grid, p: Point) -> usize {
    let mut vec = VecDeque::new();
    vec.push_back((0, p));
    let mut seen = HashSet::new();
    seen.insert(p);

    while let Some((step, p @ (y, x))) = vec.pop_front() {
        let ch = grid[y][x];
        if ch == 'S' {
            return step;
        }

        for n in ns(p) {
            if grid[n.0][n.1] == '#' {
                continue;
            }
            if seen.insert(n) {
                vec.push_back((step + 1, n));
            }
        }
    }
    unreachable!();
}

type Diff = (isize, isize);

fn pd(p: Point, d: Diff) -> Point {
    ((p.0 as isize + d.0) as usize, (p.1 as isize + d.1) as usize)
}

const DIFFS: [Diff; 4] = [(1, 0), (-1, 0), (0, 1), (0, -1)];

fn move_table(grid: &Grid) -> Vec<[u16; 4]> {
    let w = grid[0].len();
    (0..grid.len() * w)
        .map(|c| {
            let p @ (y, x) = (c / w, c % w);
            if grid[y][x] == '#' {
                return [c as u16; 4];
            }
            DIFFS.map(|d| {
                let (ny, nx) = pd(p, d);
                if grid[ny][nx] == '#' {
                    c as u16
                } else {
                    (ny * w + nx) as u16
                }
            })
        })
        .collect()
}

fn goal_distances(grid: &Grid) -> Vec<usize> {
    let w = grid[0].len();
    let mut dist = vec![usize::MAX; grid.len() * w];
    let mut queue: VecDeque<Point> = find_goal(grid).into();
    for &(y, x) in &queue {
        dist[y * w + x] = 0;
    }

    while let Some(p @ (y, x)) = queue.pop_front() {
        for n @ (ny, nx) in ns(p) {
            if grid[ny][nx] != '#' && dist[ny * w + nx] == usize::MAX {
                dist[ny * w + nx] = dist[y * w + x] + 1;
                queue.push_back(n);
            }
        }
    }
    dist
}

fn broadcast_bfs(grid: &Grid, ps: &[Point]) -> usize {
    use std::cmp::Reverse;

    let w = grid[0].len();
    let moves = move_table(grid);
    let dist = goal_distances(grid);

    let goal_dist = |state: &[u16]| state.iter().map(|&c| dist[c as usize]).max().unwrap();

    let start: Vec<u16> = ps.iter().map(|&(y, x)| (y * w + x) as u16).collect();

    let mut heap = BinaryHeap::new();
    heap.push((Reverse(goal_dist(&start)), 0, start.clone()));
    let mut best = FxHashMap::default();
    best.insert(start, 0);

    while let Some((_, step, state)) = heap.pop() {
        if step > best[&state] {
            continue;
        }
        if goal_dist(&state) == 0 {
            return step;
        }
        for d in 0..4 {
            let next: Vec<u16> = state.iter().map(|&c| moves[c as usize][d]).collect();
            if best.get(&next).is_none_or(|&b| step + 1 < b) {
                best.insert(next.clone(), step + 1);
                heap.push((Reverse(step + 1 + goal_dist(&next)), step + 1, next));
            }
        }
    }

    unreachable!()
}

fn find_start(grid: &Grid) -> Vec<Point> {
    let mut starts = Vec::new();
    for y in 0..grid.len() {
        for x in 0..grid[0].len() {
            if grid[y][x] == '@' {
                starts.push((y, x));
            }
        }
    }
    starts
}

fn find_goal(grid: &Grid) -> Vec<Point> {
    let mut starts = Vec::new();
    for y in 0..grid.len() {
        for x in 0..grid[0].len() {
            if grid[y][x] == 'S' {
                starts.push((y, x));
            }
        }
    }
    starts
}

fn task_one(input: &[String]) -> usize {
    let grids = parse(input);
    grids
        .into_iter()
        .map(|grid| {
            find_start(&grid)
                .into_iter()
                .map(|p| bfs(&grid, p))
                .sum::<usize>()
        })
        .product()
}

fn task_two(input: &[String]) -> usize {
    let grids = parse(input);
    grids
        .into_iter()
        .map(|grid| broadcast_bfs(&grid, &find_start(&grid)))
        .product()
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
