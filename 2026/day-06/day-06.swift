import Glibc

struct Vec2: Hashable {
    let x: Int
    let y: Int
    static func + (lhs: Vec2, rhs: Vec2) -> Vec2 {
        Vec2(x: lhs.x + rhs.x, y: lhs.y + rhs.y)
    }
    static func - (lhs: Vec2, rhs: Vec2) -> Vec2 {
        Vec2(x: lhs.x - rhs.x, y: lhs.y - rhs.y)
    }
}

struct Day06: Day {
    func number() -> Int { 6 }

    struct Graph {
        let edges: [Int: Set<Int>]

        func union(_ other: Graph) -> Graph {
            Graph(edges: Dictionary(Array(edges) + Array(other.edges)) { $0.union($1) })
        }

        func allEdges() -> [(Int, Int)] {
            edges.flatMap {
                let (from, tos) = $0
                return tos.map { to in (from, to) }
            }
        }

        init(edges: [Int: Set<Int>]) {
            self.edges = edges
        }

        init<C: Sequence>(_ edges: C) where C.Element == (Int, Int) {
            self.edges = Dictionary(grouping: edges, by: { $0.0 }).mapValues { Set($0.map { $0.1 }) }
        }

        func reversed() -> Graph {
            Graph(allEdges().map { ($0.1, $0.0) })
        }

        func undirected() -> Graph {
            self.union(reversed())
        }

        func dfs(from: Set<Int>) -> [Int: Int] {
            func loop(frontier: Set<Int>, distance: Int, result: [Int: Int]) -> [Int: Int] {
                let result = result.merging(frontier.map { ($0, distance) }) { $1 }
                let next = Set(frontier.flatMap { edges[$0, default: []] })
                    .subtracting(result.keys)
                if next.isEmpty { return result }
                return loop(frontier: next, distance: distance + 1, result: result)
            }
            return loop(frontier: from, distance: 0, result: [:])
        }
    }

    func parseLine(_ line: String) -> Graph {
        let parts = line.split(separator: "-")
        precondition(parts.count == 2)
        let from = Int(parts[0])!
        let tos = parts[1].split(separator: ",").map { Int($0)! }
        return Graph(edges: [from: Set(tos)])
    }

    func part0(lines: [String], extra: PartExtra) throws -> Int {
        let graph = lines.reduce(Graph(edges: [:])) { $0.union(parseLine($1)) }.undirected()
        let corners = graph.edges.filter { $0.value.count == 2 }.map(\.key)
        let distances = graph.dfs(from: Set(corners))
        return distances.max { $0.value < $1.value }!.key
    }

    func part1(lines: [String], extra: PartExtra) throws -> String {
        let graph = lines.reduce(Graph(edges: [:])) { $0.union(parseLine($1)) }.undirected()
        let corners = graph.edges.filter { $0.value.count == 2 }.map(\.key).sorted()

        let corner0 = corners[0]
        let dist0 = graph.dfs(from: [corner0])
        let (gridSize, corner1) = corners.map { (dist: dist0[$0]!, id: $0) }.sorted(by: <)[1]
        let dist1 = graph.dfs(from: [corner1])
        func gridCoords(_ id: Int) -> Vec2 {
            let d0 = dist0[id]!
            let d1 = dist1[id]!
            let x = (d0 + d1 - gridSize) / 2
            let y = d0 - x
            return Vec2(x: x, y: y)
        }
        let g1 = gridCoords(1)
        let g2 = gridCoords(2)
        let g3 = gridCoords(3)
        let gTarget = gridCoords(extra.target)

        func rot(_ p: Vec2) -> Vec2 {
            let v = p - g1
            let vRot = Vec2(x: -v.y, y: v.x)
            return g1 + vRot
        }
        func flip(_ p: Vec2) -> Vec2 {
            let v = p - g1
            let vFlip = Vec2(x: -v.x, y: v.y)
            return g1 + vFlip
        }

        func checkRots(i: Int, g2: Vec2, g3: Vec2, gTarget: Vec2) -> Vec2? {
            guard i < 4 else { return nil }
            let computed2 = g2 + (extra.c1 - g1)
            let computed3 = g3 + (extra.c1 - g1)
            if computed2 == extra.c2 && computed3 == extra.c3 {
                return gTarget + (extra.c1 - g1)
            }
            return checkRots(i: i + 1, g2: rot(g2), g3: rot(g3), gTarget: rot(gTarget))
        }

        let result =
            checkRots(i: 0, g2: g2, g3: g3, gTarget: gTarget) ??
            checkRots(i: 0, g2: flip(g2), g3: flip(g3), gTarget: flip(gTarget))

        return "\(result!.x),\(result!.y)"
    }

    typealias PartExtra = (c1: Vec2, c2: Vec2, c3: Vec2, target: Int)
    let exampleExtra = (
        c1: Vec2(x: 11, y: 20),
        c2: Vec2(x: 10, y: 22),
        c3: Vec2(x: 12, y: 20),
        target: 7,
    )
    let realExtra = (
        c1: Vec2(x: 47, y: 30),
        c2: Vec2(x: 29, y: 59),
        c3: Vec2(x: 56, y: 35),
        target: 2026
    )

    func main() -> [Bool] {
        [
            check("day-06/input/ex0.txt", extra: exampleExtra, 6, "12,22"),
            check("day-06/input/real0.txt", extra: realExtra, 1655, "42,57"),
        ]
    }
}
