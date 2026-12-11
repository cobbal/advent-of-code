private let path = ".".utf8.first!
private let crystal = "#".utf8.first!
private let robot = "@".utf8.first!
private let shelter = "S".utf8.first!

struct LeakyQueue<T>: ExpressibleByArrayLiteral {
    var backer: [T]
    var index: Int = 0

    init(arrayLiteral elements: T...) {
        self.backer = elements
    }

    mutating func popFirst() -> T? {
        guard index < backer.count else { return nil }
        defer { index += 1 }
        return backer[index]
    }

    mutating func push(_ element: T) {
        backer.append(element)
    }
}

struct Day10: Day {
    func number() -> Int { 10 }

    enum Dir: String, Hashable, CaseIterable {
        case n, e, s, w
        func delta() -> Vec2 {
            switch self {
            case .n: Vec2(x: 0, y: -1)
            case .e: Vec2(x: 1, y: 0)
            case .s: Vec2(x: 0, y: 1)
            case .w: Vec2(x: -1, y: 0)
            }
        }
    }

    struct Grid: Equatable {
        let height: Int
        let width: Int
        let grid: [[UInt8]]

        init(_ grid: [[UInt8]]) {
            self.height = grid.count
            self.width = grid[0].count
            self.grid = grid
        }

        func pretty() -> String {
            grid.map { $0.map { String(cString: [$0, 0]) }.joined() }.joined(separator: "\n") + "\n"
        }

        subscript(_ pos: Vec2) -> UInt8 {
            get {
                return grid[pos.y][pos.x]
            }
        }

        func indices() -> some Sequence<Vec2> {
            (0..<height).lazy.flatMap { y in
                (0..<width).lazy.map { x in
                    Vec2(x: x, y: y)
                }
            }
        }

        func bfs(start: Vec2) -> (shelter: Vec2, distance: Int) {
            var seen: Set<Vec2> = [start]
            var queue: LeakyQueue = [(start, 0)]
            while let (pos, dist) = queue.popFirst() {
                for dir in Dir.allCases {
                    let next = pos + dir.delta()
                    switch self[next] {
                    case shelter:
                        return (next, dist + 1)
                    case path where !seen.contains(next):
                        queue.push((next, dist + 1))
                        seen.insert(next)
                    default: continue
                    }
                }
            }
            fatalError("not found")
        }

        func bfss(starts: [Vec2], shelters: [Vec2]) -> Int {
            var seen: Set<[Vec2]> = [starts]
            var queue: LeakyQueue = [(starts, 0)]
            while let (poss, dist) = queue.popFirst() {
                for dir in Dir.allCases {
                    let nexts = poss.map { pos in
                        let next = pos + dir.delta()
                        return self[next] == crystal ? pos : next
                    }
                    if nexts == shelters { return dist + 1 }
                    if !seen.contains(nexts) {
                        queue.push((nexts, dist + 1))
                        seen.insert(nexts)
                    }
                }
            }
            fatalError("not found")
        }
    }

    func part0(lines: [String], extra: Void) throws -> Int {
        func solve(region: [String]) -> Int {
            let grid = Grid(region.map { Array($0.utf8) })
            let starts = grid.indices().filter { grid[$0] == robot }
            return starts.sum { grid.bfs(start: $0).distance }
        }
        return lines.split(separator: "").map { solve(region: Array($0)) }.reduce(1, *)
    }

    func part1(lines: [String], extra: Void) throws -> Int {
        func solve(region: [String]) -> Int {
            let grid = Grid(region.map { Array($0.utf8) })
            let starts = grid.indices().filter { grid[$0] == robot }
            let shelters = starts.map { grid.bfs(start: $0).shelter }
            return grid.bfss(starts: starts, shelters: shelters)
        }
        return lines.split(separator: "").map { solve(region: Array($0)) }.reduce(1, *)
    }

    func main() -> [Bool] {
        [
            check("day-10/input/ex0.txt", 48384, 11424),
            check("day-10/input/real0.txt", 41844940800, 837496800),
        ]
    }
}
