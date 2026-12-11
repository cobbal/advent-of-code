private let n: Int8 = 0b00001
private let e: Int8 = 0b00010
private let s: Int8 = 0b00100
private let w: Int8 = 0b01000

struct Day09: Day {
    func number() -> Int { 9 }

    static func delta(dir: Int8) -> Vec2 {
        switch dir {
        case n: Vec2(x: 0, y: -1)
        case e: Vec2(x: 1, y: 0)
        case s: Vec2(x: 0, y: 1)
        case w: Vec2(x: -1, y: 0)
        default: fatalError("bad dir")
        }
    }

    static func opposite(dir: Int8) -> Int8 {
        switch dir {
        case n: s
        case e: w
        case s: n
        case w: e
        default: fatalError("bad dir")
        }
    }

    struct Cell: OptionSet {
        let rawValue: Int8

        static let ns = Cell(rawValue: n | s)
        static let ew = Cell(rawValue: e | w)
        static let se = Cell(rawValue: s | e)
        static let sw = Cell(rawValue: s | w)
        static let ne = Cell(rawValue: n | e)
        static let nw = Cell(rawValue: n | w)
        static let unknown: Cell = []
        static let obstruction = Cell(rawValue: 0b10000)

        static func parse(_ char: Character) -> Cell {
            switch char {
            case "|": .ns
            case "-": .ew
            case "F": .se
            case "7": .sw
            case "L": .ne
            case "J": .nw
            case ".": .unknown
            case "#": .obstruction
            default: fatalError("can't parse \(char)")
            }
        }

        func pretty() -> Character {
            switch self {
            case .ns: "┃"
            case .ew: "━"
            case .se: "┏"
            case .sw: "┓"
            case .ne: "┗"
            case .nw: "┛"
            case .unknown: "⋅"
            case .obstruction: "#"

            case .init(rawValue: n): "╵"
            case .init(rawValue: e): "╶"
            case .init(rawValue: s): "╷"
            case .init(rawValue: w): "╴"
            default: "!" // fatalError("bad cell \(self)")
            }
        }

        func isConnectable(from: Int8?) -> Bool {
            if self == .obstruction { return false }
            if let from = from, contains(Cell(rawValue: from)) { return true }
            return rawValue.nonzeroBitCount < 2
        }

        func cost() -> Int {
            switch self {
            case .ns: 2
            case .ew: 3
            case .se: 5
            case .sw: 7
            case .ne: 11
            case .nw: 13
            default: 0
            }
        }

        func isLoneDir() -> Bool {
            switch rawValue {
            case n, e, s, w: true
            default: false
            }
        }
    }

    struct Grid: Equatable {
        let height: Int
        let width: Int
        let grid: [[Cell]]

        init(_ grid: [[Cell]]) {
            self.height = grid.count
            self.width = grid[0].count
            self.grid = grid
        }

        func pretty() -> String {
            grid.map { String($0.map { $0.pretty() }) }.joined(separator: "\n") + "\n"
        }

        func contains(_ pos: Vec2) -> Bool {
            (0..<height).contains(pos.y) && (0..<width).contains(pos.x)
        }

        subscript(_ pos: Vec2) -> Cell {
            get {
                guard contains(pos) else { return .obstruction }
                return grid[pos.y][pos.x]
            }
            // _modify {
            //     yield &grid[pos.y][pos.x]
            // }
        }

        func indices() -> some Sequence<Vec2> {
            (0..<height).lazy.flatMap { y in
                (0..<width).lazy.map { x in
                    Vec2(x: x, y: y)
                }
            }
        }

        func infer() -> Grid {
            func phase0(_ grid: Grid) -> Grid {
                Grid(
                    (0..<grid.height).map { y in
                        (0..<grid.width).map { x -> Cell in
                            let pos = Vec2(x: x, y: y)
                            let content = grid[pos]
                            guard content.isConnectable(from: nil) else { return content }
                            return [n, e, s, w].reduce(content) { content, dir in
                                let neighbor = grid[pos + delta(dir: dir)]
                                if neighbor.contains(Cell(rawValue: opposite(dir: dir))) {
                                    return content.union(Cell(rawValue: dir))
                                } else {
                                    return content
                                }
                            }
                        }
                    }
                )
            }

            func phase1(_ grid: Grid) -> Grid {
                Grid(
                    (0..<grid.height).map { y in
                        (0..<grid.width).map { x -> Cell in
                            let pos = Vec2(x: x, y: y)
                            let content = grid[pos]
                            guard content.isConnectable(from: nil) else { return content }
                            let openNeighbors = [n, e, s, w].reduce(Cell.unknown) { openNeighbors, dir in
                                let neighbor = grid[pos + delta(dir: dir)]
                                if neighbor.isConnectable(from: opposite(dir: dir)) {
                                    return openNeighbors.union(Cell(rawValue: dir))
                                } else {
                                    return openNeighbors
                                }
                            }
                            if openNeighbors.rawValue.nonzeroBitCount == 2 {
                                return openNeighbors
                            }
                            return content
                        }
                    }
                )
            }

            return phase1(phase0(self))
        }

        func multiInfer() -> Grid {
            let newGrid = infer()
            if self == newGrid { return self }
            return newGrid.multiInfer()
        }

        func cost() -> Int {
            indices().sum { pos in
                let base = self[pos].cost()
                let posFactor = pos.y + 1000 * pos.x + 1
                return base * posFactor
            }
        }

        consuming func mapWithPos(body: (Vec2, Cell) -> Cell) -> Grid {
            Grid(
                (0..<height).map { y in
                    (0..<width).map { x in
                        body(Vec2(x: x, y: y), grid[y][x])
                    }
                }
            )
        }

        func noodles() -> [[Vec2]] {
            func trace(_ pos: Vec2, from: Int8?, acc: [Vec2]) -> [Vec2] {
                let cell = self[pos]
                let acc = acc + [pos]
                let to: Int8
                if let from = from {
                    if cell.isLoneDir() { return acc }
                    to = cell.subtracting(Cell(rawValue: from)).rawValue
                } else {
                    precondition(cell.isLoneDir())
                    to = cell.rawValue
                }
                return trace(pos + delta(dir: to), from: opposite(dir: to), acc: acc)
            }

            func loop(ends: [Vec2], acc: [[Vec2]]) -> [[Vec2]] {
                guard let start = ends.first else { return acc }
                let noodle = trace(start, from: nil, acc: [])
                let ends = ends.filter { $0 != noodle.first && $0 != noodle.last }
                return loop(ends: ends, acc: acc + [noodle])
            }
            return loop(ends: indices().filter { self[$0].isLoneDir() }, acc: [])
        }

        func weldNoodles1() -> Grid {
            func loop(noodles: [[Vec2]], grid: Grid, i: Int) -> Grid {
                guard i < noodles.count else { return grid }
                for (iNoodle) in [noodles[i], noodles[i].reversed()] {
                    let (start, end) = (iNoodle.first!, iNoodle.last!)
                    let joinableDirections = [n, e, s, w].filter { dir in
                        // guard grid[end].rawValue != dir else { return false }
                        let pos = end + delta(dir: dir)
                        return pos != start && grid[pos].isConnectable(from: nil)
                    }
                    guard joinableDirections.count == 1 else {
                        continue
                    }
                    let dir = joinableDirections[0]
                    let pos = end + delta(dir: dir)
                    let grid = grid.mapWithPos { mapPos, content in
                        if mapPos == end {
                            content.union(Cell(rawValue: dir))
                        } else if mapPos == pos {
                            content.union(Cell(rawValue: opposite(dir: dir)))
                        } else {
                            content
                        }
                    }
                    let jNoodles = noodles.enumerated().compactMap {
                        if $0.element.first == pos {
                            return $0
                        } else if $0.element.last == pos {
                            return ($0.offset, $0.element.reversed())
                        }
                        return nil
                    }
                    guard let (j, jNoodle) = jNoodles.first else {
                        return loop(noodles: noodles, grid: grid, i: i + 1)
                    }
                    precondition(i != j)
                    let noodles = noodles.enumerated().compactMap { (k, kNoodle) in
                        if i == k {
                            return iNoodle + jNoodle
                        } else if j == k {
                            return nil
                        } else {
                            return kNoodle
                        }
                    }
                    return loop(noodles: noodles, grid: grid, i: i)
                }
                return loop(noodles: noodles, grid: grid, i: i + 1)
            }
            return loop(noodles: noodles(), grid: self, i: 0)
        }

        func multiWeld() -> Grid {
            let newGrid = weldNoodles1()
            if self == newGrid { return self }
            return newGrid.multiInfer().multiWeld()
        }
    }

    func parse(_ lines: [String]) -> Grid {
        Grid(lines.map { $0.map { Cell.parse($0) } })
    }

    func part0(lines: [String], extra: Void) throws -> Int {
        let grid = parse(lines)
        let inferred = grid.multiInfer()
        return inferred.cost()
    }

    func part1(lines: [String], extra: Void) throws -> Int {
        let grid = parse(lines)
        let inferred = grid.multiInfer()
        let welded = inferred.multiWeld()
        return welded.cost()
    }

    func main() -> [Bool] {
        [
            check("day-09/input/ex0.txt", 290521, 662985),
            check("day-09/input/ex1.txt", 1853455, 2663193),
            check("day-09/input/real0.txt", 8008943636, 8781517763),
        ]
    }
}
