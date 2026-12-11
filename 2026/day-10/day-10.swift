private let path = ".".utf8.first!
private let crystal = "#".utf8.first!
private let robot = "@".utf8.first!
private let shelter = "S".utf8.first!

struct Day10: Day {
    func number() -> Int { 10 }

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

        func bfs(start: Vec2) -> Int {
            var seen: Set<Vec2> = [start]
            var queue = [(start, 0)]
            while let (pos, dist) = queue.first {
                queue.remove(at: 0)
                for (y, x) in [(-1, 0), (0, 1), (1, 0), (0, -1)] {
                    let next = pos + Vec2(x: x, y: y)
                    switch self[next] {
                    case shelter:
                        return dist + 1
                    case path where !seen.contains(next):
                        queue.append((next, dist + 1))
                        seen.insert(next)
                    default: continue
                    }
                }
            }
            fatalError("not found")
        }
    }

    func part0(lines: [String], extra: Void) throws -> Int {
        func solve(region: [String]) -> Int {
            let grid = Grid(region.map { Array($0.utf8) })
            return grid.indices().filter { grid[$0] == robot }.sum { start in
                grid.bfs(start: start)
            }
        }
        return lines.split(separator: "").map { solve(region: Array($0)) }.reduce(1, *)
    }

    func part1(lines: [String], extra: Void) throws -> Int {
        return 0
    }

    func main() -> [Bool] {
        [
            check("day-10/input/ex0.txt", 48384, -1),
            check("day-10/input/real0.txt", 41844940800, -1),
        ]
    }
}
