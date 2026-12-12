use std::cmp::Reverse;
use std::collections::{BinaryHeap, HashMap, HashSet, VecDeque};

type Pos = (isize, isize);
type Room = HashMap<Pos, char>;
type Id = char;

type Port = (Dirs, isize);
type Node = (Pos, Port);
type Summary = HashMap<Port, Vec<(Port, usize)>>;
type Summaries = HashMap<Id, Summary>;

#[derive(Debug, PartialEq, Eq, Clone, Copy, Hash, PartialOrd, Ord)]
enum Dirs {
    Left,
    Up,
    Right,
    Down,
}

impl Dirs {
    fn inv(self) -> Self {
        match self {
            Self::Up => Self::Down,
            Self::Down => Self::Up,
            Self::Left => Self::Right,
            Self::Right => Self::Left,
        }
    }

    fn diff(self) -> Pos {
        match self {
            Self::Left => (0, -1),
            Self::Up => (-1, 0),
            Self::Right => (0, 1),
            Self::Down => (1, 0),
        }
    }
}

const DIRS: [Dirs; 4] = [Dirs::Left, Dirs::Up, Dirs::Right, Dirs::Down];

fn parse(input: &[String]) -> HashMap<Id, (Room, Room)> {
    let mut map = HashMap::new();

    let to_room = |lines: &[String]| -> Room {
        lines
            .iter()
            .enumerate()
            .flat_map(|(y, line)| {
                line.chars()
                    .enumerate()
                    .map(move |(x, ch)| ((y as isize, x as isize), ch))
            })
            .collect()
    };

    let blocks: Vec<&[String]> = input
        .split(|line| line.is_empty())
        .filter(|block| !block.is_empty())
        .collect();

    for room_blocks in blocks.chunks(3) {
        let id = room_blocks[0][0]
            .replace("Room \"", "")
            .chars()
            .next()
            .unwrap();

        let recursive = to_room(room_blocks[1]);
        let walls = to_room(room_blocks[2]);

        map.insert(id, (recursive, walls));
    }

    map
}

fn room_size(room: &Room) -> Pos {
    let height = room.keys().map(|k| k.0).max().unwrap() + 1;
    let width = room.keys().map(|k| k.1).max().unwrap() + 1;

    (height, width)
}

fn bfs(map: &Room, pos: Pos, goal: Pos) -> Option<usize> {
    let mut seen = HashSet::from([pos]);
    let mut queue = VecDeque::from([(0, pos)]);

    while let Some((step, pos)) = queue.pop_front() {
        if pos == goal {
            return Some(step);
        }

        for dir in DIRS {
            let (dy, dx) = dir.diff();
            let n = (pos.0 + dy, pos.1 + dx);

            if map.get(&n) == Some(&'.') && seen.insert(n) {
                queue.push_back((step + 1, n));
            }
        }
    }

    None
}

fn add_dist(summary: &mut Summary, from: Port, to: Port, dist: usize) {
    summary.entry(from).or_default().push((to, dist));
    summary.entry(to).or_default().push((from, dist));
}

fn base_summary(room: &Room) -> Summary {
    let (height, width) = room_size(room);

    let mut ports: Vec<(Port, Pos)> = Vec::new();

    for y in 0..height {
        if room.get(&(y, 0)) == Some(&'.') {
            ports.push(((Dirs::Left, y), (y, 0)));
        }

        if room.get(&(y, width - 1)) == Some(&'.') {
            ports.push(((Dirs::Right, y), (y, width - 1)));
        }
    }

    for x in 0..width {
        if room.get(&(0, x)) == Some(&'.') {
            ports.push(((Dirs::Up, x), (0, x)));
        }

        if room.get(&(height - 1, x)) == Some(&'.') {
            ports.push(((Dirs::Down, x), (height - 1, x)));
        }
    }

    let mut summary = Summary::new();

    for i in 0..ports.len() {
        for j in (i + 1)..ports.len() {
            let (from, start) = ports[i];
            let (to, goal) = ports[j];

            if let Some(dist) = bfs(room, start, goal) {
                add_dist(&mut summary, from, to, dist);
            }
        }
    }

    summary
}

fn summarize(room: &Room, prev: &Summaries, child_size: Pos) -> Summary {
    let (height, width) = room_size(room);
    let (child_h, child_w) = child_size;

    let mut graph: HashMap<Node, Vec<(Node, usize)>> = HashMap::new();

    let mut outer: HashMap<Node, Port> = HashMap::new();

    for (&(y, x), id) in room {
        for (&port, links) in &prev[id] {
            let (dir, offset) = port;
            let node = ((y, x), port);

            let mut edges: Vec<(Node, usize)> = links
                .iter()
                .map(|&(to, dist)| (((y, x), to), dist))
                .collect();

            let (dy, dx) = dir.diff();

            let next_pos = (y + dy, x + dx);
            let next_port = (dir.inv(), offset);

            if let Some(next_id) = room.get(&next_pos) {
                if prev[next_id].contains_key(&next_port) {
                    edges.push(((next_pos, next_port), 1));
                }
            }

            let outer_port = match dir {
                Dirs::Left if x == 0 => Some((dir, y * child_h + offset)),
                Dirs::Right if x == width - 1 => Some((dir, y * child_h + offset)),
                Dirs::Up if y == 0 => Some((dir, x * child_w + offset)),
                Dirs::Down if y == height - 1 => Some((dir, x * child_w + offset)),

                _ => None,
            };

            if let Some(port) = outer_port {
                outer.insert(node, port);
            }

            graph.insert(node, edges);
        }
    }

    let mut result = Summary::new();

    for (&start, &from) in &outer {
        let mut seen = HashMap::from([(start, 0)]);
        let mut heap = BinaryHeap::from([Reverse((0, start))]);

        while let Some(Reverse((cost, node))) = heap.pop() {
            if seen.get(&node).copied() != Some(cost) {
                continue;
            }

            if let Some(&to) = outer.get(&node) {
                if from < to {
                    add_dist(&mut result, from, to, cost);
                }
            }

            for &(next, dist) in &graph[&node] {
                let next_cost = cost + dist;

                if next_cost < *seen.get(&next).unwrap_or(&usize::MAX) {
                    seen.insert(next, next_cost);
                    heap.push(Reverse((next_cost, next)));
                }
            }
        }
    }

    result
}

fn calculate_summaries(rooms: &HashMap<Id, (Room, Room)>, depth: usize) -> Summaries {
    let mut summaries: Summaries = rooms
        .iter()
        .map(|(&id, (_, walls))| (id, base_summary(walls)))
        .collect();

    let recursive_size = room_size(&rooms[&'T'].0);
    let mut child_size = room_size(&rooms[&'T'].1);

    for _ in 0..depth {
        summaries = rooms
            .iter()
            .map(|(&id, (recursive, _))| (id, summarize(recursive, &summaries, child_size)))
            .collect();

        child_size.0 *= recursive_size.0;
        child_size.1 *= recursive_size.1;
    }

    summaries
}

fn task_one(input: &[String]) -> usize {
    let rooms = parse(input);

    let expansions = 8;

    let summaries = calculate_summaries(&rooms, expansions + 1);

    summaries[&'T']
        .iter()
        .filter(|(port, _)| port.0 == Dirs::Left)
        .flat_map(|(_, links)| links.iter())
        .filter(|(port, _)| port.0 == Dirs::Right)
        .map(|(_, dist)| *dist)
        .min()
        .unwrap()
}

fn main() {
    let input = read_input(get_input_file());
    time(Task::One, task_one, &input);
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
        "us" => ("µs", elapsed.as_micros()),
        "s" => ("s", elapsed.as_secs() as u128),
        _ => panic!("unsupported time format"),
    };

    match task {
        Task::One => {
            println!("({}{u})\tTask one: \x1b[0;34;34m{}\x1b[0m", elapsed, res);
        }
    };
}

fn get_input_file() -> String {
    std::env::args()
        .nth(1)
        .unwrap_or_else(|| "input".to_string())
}
