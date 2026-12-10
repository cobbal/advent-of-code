struct Day09: Day {
    func number() -> Int { 9 }

    enum Dir: CustomStringConvertible, Comparable, CaseIterable {
        case north, east, south, west

        func delta() -> Vec2 {
            switch self {
            case .north: Vec2(x: 0, y: -1)
            case .east: Vec2(x: 1, y: 0)
            case .south: Vec2(x: 0, y: 1)
            case .west: Vec2(x: -1, y: 0)
            }
        }

        func opposite() -> Dir {
            switch self {
            case .north: .south
            case .east: .west
            case .south: .north
            case .west: .east
            }
        }

        var description: String {
            switch self {
            case .north: "N"
            case .east: "E"
            case .south: "S"
            case .west: "W"
            }
        }
    }

    enum Cell: Character, CustomStringConvertible {
        case ns = "|"
        case ew = "-"
        case se = "F"
        case sw = "7"
        case ne = "L"
        case nw = "J"
        case unknown = "."
        case obstruction = "#"

        var description: String { String(rawValue) }

        func dirs() -> [Dir] {
            switch self {
            case .ns: [.north, .south]
            case .ew: [.east, .west]
            case .se: [.south, .east]
            case .sw: [.south, .west]
            case .ne: [.north, .east]
            case .nw: [.north, .west]
            case .unknown: Dir.allCases
            case .obstruction: []
            }
        }

        var pretty: Character {
            switch self {
            case .ns: "┃"
            case .ew: "━"
            case .se: "┏"
            case .sw: "┓"
            case .ne: "┗"
            case .nw: "┛"
            case .unknown: "⋅"
            case .obstruction: " "
            }
        }


        enum ConnectionPref: Comparable {
            case forbidden, possible, mandated
        }

        func connectionPref(to dir: Dir) -> ConnectionPref {
            switch (self, dir) {
            case (.unknown, _): .possible
            case (.ns, .north), (.ns, .south): .mandated
            case (.ew, .east), (.ew, .west): .mandated
            case (.se, .south), (.se, .east): .mandated
            case (.sw, .south), (.sw, .west): .mandated
            case (.ne, .north), (.ne, .east): .mandated
            case (.nw, .north), (.nw, .west): .mandated
            default: .forbidden
            }
        }

        func cost() -> Int {
            switch self {
            case .ns: 2
            case .ew: 3
            case .se: 5
            case .sw: 7
            case .ne: 11
            case .nw: 13
            case .unknown: 0
            case .obstruction: 0
            }
        }

        init(_ dir0: Dir, _ dir1: Dir) {
            guard dir0 < dir1 else {
                self = .init(dir1, dir0)
                return
            }
            switch (dir0, dir1) {
            case (.north, .east): self = .ne
            case (.north, .south): self = .ns
            case (.north, .west): self = .nw
            case (.east, .south): self = .se
            case (.east, .west): self = .ew
            case (.south, .west): self = .sw
            default: fatalError("bad directions: \(dir0), \(dir1)")
            }
        }
    }

    struct Grid: Equatable, CustomStringConvertible {
        let height: Int
        let width: Int
        let grid: [[Cell]]

        init(_ grid: [[Cell]]) {
            self.height = grid.count
            self.width = grid[0].count
            self.grid = grid
        }

        var description: String {
            grid.map { String($0.map(\.pretty)) }.joined(separator: "\n") + "\n"
        }

        func contains(_ pos: Vec2) -> Bool {
            (0..<height).contains(pos.y) && (0..<width).contains(pos.x)
        }

        subscript(_ pos: Vec2) -> Cell {
            guard contains(pos) else { return .obstruction }
            return grid[pos.y][pos.x]
        }

        func infer() -> Grid {
            Grid(
                (0..<height).map { y in
                    (0..<width).map { x in
                        let pos = Vec2(x: x, y: y)
                        let content = self[pos]
                        guard content == .unknown else { return content }
                        let mandated = Dir.allCases.filter { dir in
                            self[pos + dir.delta()].connectionPref(to: dir.opposite()) == .mandated
                        }
                        if mandated.count == 2 {
                            return Cell(mandated[0], mandated[1])
                        }
                        let possible = Dir.allCases.filter { dir in
                            self[pos + dir.delta()].connectionPref(to: dir.opposite()) >= .possible
                        }
                        if possible.count == 2 {
                            return Cell(possible[0], possible[1])
                        }
                        return .unknown
                    }
                }
            )
        }

        func multiInfer() -> Grid {
            let newGrid = infer()
            if self == newGrid { return self }
            return newGrid.multiInfer()
        }

        func cost() -> Int {
            (0..<height).sum { y in
                (0..<width).sum { x in
                    let base = self[Vec2(x: x, y: y)].cost()
                    let posFactor = y + 1000 * x + 1
                    return base * posFactor
                }
            }
        }

        func findHamiltonCycle(start: Vec2) -> [Dir]? {
            let targetVisitCount = grid.sum { $0.count { $0 != .obstruction } }

            var bestVisited = 0
            defer { print(bestVisited) }

            func loop(pos: Vec2, visited: Set<Vec2>) -> [Dir]? {
                if visited.count > 0 && pos == start {
                    return visited.count < targetVisitCount ? nil : []
                }
                guard self.contains(pos), !visited.contains(pos) else { return nil }
                let visited = visited.union([pos])
                bestVisited = max(bestVisited, visited.count)
                for dir in self[pos].dirs() {
                    if self[pos + dir.delta()].connectionPref(to: dir.opposite()) >= .possible,
                       let cycle = loop(pos: pos + dir.delta(), visited: visited)
                    {
                        return cycle + [dir]
                    }
                }
                return nil
            }
            return loop(pos: start, visited: [])?.reversed()
        }

        consuming func consumeCycle(incoming: Dir, pos: Vec2, cycle: ArraySlice<Dir>) -> Grid {
            guard let outgoing = cycle.first else { return self }
            var grid = grid
            grid[pos.y][pos.x] = Cell(incoming.opposite(), outgoing)
            return Grid(grid).consumeCycle(incoming: outgoing, pos: pos + outgoing.delta(), cycle: cycle.dropFirst())
        }

        func findStart() -> Vec2 {
            for y in 0..<height {
                for x in 0..<width {
                    if grid[y][x] != .obstruction {
                        return Vec2(x: x, y: y)
                    }
                }
            }
            fatalError("Oops, all obstruction")
        }

        final class Noodle: Hashable {
            let positions: [Vec2]
            init(pos: Vec2) {
                self.positions = [pos]
            }
            init(left: Noodle, right: Noodle) {
                precondition(left.positions.last == right.positions.first)
                self.positions = left.positions + right.positions.dropFirst()
            }

            func hash(into hasher: inout Hasher) {
                ObjectIdentifier(self).hash(into: &hasher)
            }

            static func == (lhs: Day09.Grid.Noodle, rhs: Day09.Grid.Noodle) -> Bool { lhs === rhs }

        }

        func trace() -> NoodleGraph {
            var rawNoodles: [Noodle] =
                (0..<height).flatMap { y in
                    (0..<width).compactMap { x in
                        grid[y][x] == .obstruction ? nil : Noodle(pos: Vec2(x: x, y: y))
                    }
                }
            var inNoodles: [Vec2: Noodle] = [:]
            var outNoodles: [Vec2: Noodle] = [:]
            for noodle in rawNoodles {
                inNoodles[noodle.positions.first!] = noodle
                outNoodles[noodle.positions.last!] = noodle
            }

            for y in 0..<height {
                for x in 0..<width {
                    let pos = Vec2(x: x, y: y)
                    switch self[pos] {
                    case .unknown, .obstruction: ()
                    default:
                        if let noodle = inNoodles[pos] {
                            for dir in
                        }
                    }
                }
            }

            print(fwdNoodles)
            fatalError()
        }
    }

    struct NoodleGraph {
        let vertices: [Vec2]
        let edges: (start: Vec2, end: Vec2, path: [Vec2])
        let fwdEdges: [Int: (vertIndex: Int, edgeIndex: Int)]
        let revEdges: [Int: (vertIndex: Int, edgeIndex: Int)]
    }

    func parse(_ lines: [String]) -> Grid {
        Grid(lines.map { $0.map { Cell.init(rawValue: $0)! } })
    }

    func part0(lines: [String], extra: Void) throws -> Int {
        return parse(lines).multiInfer().cost()
    }

    func part1(lines: [String], extra: Void) throws -> Int {
        let grid = parse(lines).multiInfer()

        print(grid)
        grid.trace()

        let start = grid.findStart()
        guard let cycle = grid.findHamiltonCycle(start: start) else { return 0 }
        let filledGrid = grid.consumeCycle(incoming: cycle.last!, pos: start, cycle: cycle[...])
        print(filledGrid)
        return filledGrid.cost()
    }

    func main() -> [Bool] {
        [
            check("day-09/input/ex0.txt", 290521, 662985),
            // check("day-09/input/ex1.txt", 1853455, 2663193),
            // check("day-09/input/real0.txt", 8008943636, -1),
        ]
    }
}
