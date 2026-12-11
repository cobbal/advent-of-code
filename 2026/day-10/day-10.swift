private let path = ".".utf8.first!
private let crystal = "#".utf8.first!
private let robot = "@".utf8.first!
private let shelter = "S".utf8.first!

struct Queue<T>: ExpressibleByArrayLiteral {
    var head: ArraySlice<T>
    var tail: [T]

    init(arrayLiteral elements: T...) {
        self.head = elements[...]
        self.tail = []
    }

    mutating func popFirst() -> T? {
        if head.count == 0 {
            head = tail[...]
            tail = []
        }
        return head.popFirst()
    }

    mutating func push(_ element: T) {
        tail.append(element)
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
            func loop(seen: Set<Vec2>, queue: Queue<(Vec2, Int)>) -> (shelter: Vec2, distance: Int) {
                var queue = queue
                var seen = seen
                guard let (pos, dist) = queue.popFirst() else { fatalError("not found") }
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
                return loop(seen: seen, queue: queue)
            }
            return loop(seen: [start], queue: [(start, 0)])
        }


        func bfss(starts: PosVec, shelters: PosVec) -> Int {
            func loop(seen: inout Set<PosVec>, queue: inout Queue<(PosVec, Int)>) -> Int {
                guard let (posVec, dist) = queue.popFirst() else { fatalError("not found") }
                for dir in Dir.allCases {
                    let nexts = posVec.map(width: width) { pos in
                        let next = pos + dir.delta()
                        return self[next] == crystal ? pos : next
                    }
                    if nexts == shelters { return dist + 1 }
                    if !seen.contains(nexts) {
                        queue.push((nexts, dist + 1))
                        seen.insert(nexts)
                    }
                }
                return loop(seen: &seen, queue: &queue)
            }
            var seen: Set<PosVec> = [starts]
            var queue: Queue<(PosVec, Int)> = [(starts, 0)]
            return loop(seen: &seen, queue: &queue)
        }

        func obfss(starts: PosVec, shelters: PosVec) -> Int {
            var seen: Set<PosVec> = [starts]
            var queue: Queue = [(starts, 0)]
            while let (poss, dist) = queue.popFirst() {
                for dir in Dir.allCases {
                    let nexts = poss.map(width: width) { pos in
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

    struct PosVec: Hashable {
        let storage: [12 of Int16]

        init(width: Int, _ elements: [Vec2]) {
            precondition(elements.count <= 12)
            storage = InlineArray { i in
                elements[safe: i].map { Int16($0.y * width + $0.x) } ?? -1
            }
        }

        init(storage: [12 of Int16]) {
            self.storage = storage
        }

        func hash(into hasher: inout Hasher) {
            for x in storage {
                hasher.combine(x)
            }
        }

        static func == (lhs: borrowing PosVec, rhs: borrowing PosVec) -> Bool {
            for i in 0..<12 {
                if lhs.storage[i] != rhs.storage[i] { return false }
            }
            return true
        }

        func map(width: Int, body: (Vec2) -> Vec2) -> PosVec {
            PosVec(
                storage: InlineArray { (i: Int) -> Int16 in
                    let packedPos = Int(storage[i])
                    if packedPos < 0 { return -1 }
                    let inPos = Vec2(x: packedPos % width, y: packedPos / width)
                    let outPos = body(inPos)
                    return Int16(width * outPos.y + outPos.x)
                }
            )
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
            let starts = PosVec(width: grid.width, grid.indices().filter { grid[$0] == robot })
            let shelters = starts.map(width: grid.width) { grid.bfs(start: $0).shelter }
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
