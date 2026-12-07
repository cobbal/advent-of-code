struct Day07: Day {
    func number() -> Int { 7 }

    enum Clue {
        case at(String, Vec2)
        case rel(String, Vec2, String)
        case between(String, String, String)

        func names() -> Set<String> {
            switch self {
            case .at: []
            case .rel(let loc0, _, let loc1): [loc0, loc1]
            case .between(let mid, let left, let right): [mid, left, right]
            }
        }
    }

    func parseLine(_ line: String) -> Clue {
        let words = line.split(separator: " ").map(String.init)

        func parseVec(_ word: String) -> Vec2 {
            let words = word.split(separator: ",").map { $0.trimmingPrefix("+") }
            precondition(words.count == 2)
            return Vec2(x: Int(words[0])!, y: Int(words[1])!)
        }

        if words[2] == "at" {
            return .at(words[0], parseVec(words[3]))
        } else if words[2] == "between" {
            return .between(words[0], words[3], words[5])
        } else {
            precondition(words[3] == "from")
            return .rel(words[0], parseVec(words[2]), words[4])
        }
    }

    func makeRow(clue: Clue, names: [String]) -> [Double] {
        switch clue {
        case let .at(loc, vec):
            // loc = vec
            // loc - vec = 0
            return names.map { $0 == loc ? 1 : 0 } + [-Double(vec.x), -Double(vec.y)]
        case let .rel(loc0, vec, loc1):
            precondition(loc0 != loc1)
            // loc0 = loc1 + vec
            // loc0 - loc1 - vec = 0
            return names.map { $0 == loc0 ? 1 : ($0 == loc1 ? -1 : 0) } + [-Double(vec.x), -Double(vec.y)]
        case let .between(mid, left, right):
            // mid = (left + right) / 2
            // mid - left / 2 - right / 2 = 0
            precondition(mid != left && left != right && right != mid)
            return names.map { $0 == mid ? 1 : ($0 == left || $0 == right ? -0.5 : 0) } + [0, 0]
        }
    }

    // https://en.wikipedia.org/wiki/Gaussian_elimination#Pseudocode
    func rref(matrix: [[Double]], maxColPivot: Int) -> [[Double]] {
        let m = matrix.count
        // print("\(m)x\(n) matrix rref")
        func loop(row: Int, col: Int, matrix: consuming [[Double]]) -> [[Double]] {
            guard row < m && col < maxColPivot else { return matrix }
            // find the pivot in column col
            let bestPivot = ((row + 1)..<m).reduce((row: row, abs: matrix[row][col])) { bestPivot, i in
                abs(matrix[i][col]) > bestPivot.abs ? (i, abs(matrix[i][col])) : bestPivot
            }
            if bestPivot.abs == 0 {
                return loop(row: row, col: col + 1, matrix: matrix)
            }
            let pivotRow = matrix[bestPivot.row]
            let matrix = matrix
                .swappedAt(row, bestPivot.row)
                .enumerated().map {
                    let (i, matrixRow) = $0
                    guard i > row else { return matrixRow }
                    let f = matrixRow[col] / pivotRow[col]
                    return matrixRow.enumerated().map {
                        $0.offset <= col ? 0 : $0.element - pivotRow[$0.offset] * f
                    }
                }
            return loop(row: row + 1, col: col + 1, matrix: matrix)
        }
        return loop(row: 0, col: 0, matrix: matrix)
    }

    func backSubst(_ matrix: [[Double]]) -> [Double] {
        let initialResult = Array(repeating: Double.nan, count: matrix[0].count - 1)
        let res = matrix.reversed().reduce(initialResult) { result, row in
            let entries = row.dropLast().enumerated().filter { $0.element != 0 }
            let constant = row.last!
            guard let (target, targetCoeff) = entries.first else { return result }
            let value = -entries.dropFirst().map { $0.element * result[$0.offset] }.reduce(constant, +) / targetCoeff
            return result.updating(target, to: value)
        }
        return res
    }

    func filter(clues: [Clue], target: String) -> [Clue] {
        let edges = clues.flatMap { clue in
            let names = clue.names()
            return names.flatMap { name0 in
                names.compactMap { name1 in
                    name0 == name1 ? nil : (name0, name1)
                }
            }
        }
        let graph = Dictionary(grouping: edges, by: \.0).mapValues { Set($0.map(\.1)) }

        func dfs(seen: Set<String>, from: String) -> Set<String> {
            if seen.contains(from) { return seen }
            return graph[from, default: []].reduce(seen.union([from]), dfs)
        }
        let seen = dfs(seen: [], from: target)
        return clues.filter { $0.names().isSubset(of: seen) }
    }

    func partCommon(lines: [String], target: String) -> String {
        let clues = filter(clues: lines.map(parseLine), target: target)
        let names = Set(clues.flatMap { $0.names() }).sorted()

        guard let targetIndex = names.firstIndex(of: target) else { return "<not found>" }

        // All the coefficients between the x system and the y system are the same, just different constants
        // Put them together into 1 matrix to row-reduce. Then separate them back out to back substitute.
        let matrix = clues.map { makeRow(clue: $0, names: names) }
        let reduced = rref(matrix: matrix, maxColPivot: matrix[0].count - 2)
        let xMatrix = reduced.map { Array($0.dropLast()) } // drop y constant column
        let yMatrix = reduced.map { Array($0.dropLast(2)) + [$0.last!] } // drop x constant column
        let x = backSubst(xMatrix)[targetIndex]
        let y = backSubst(yMatrix)[targetIndex]

        return "\(Int(x.rounded())),\(Int(y.rounded()))"
    }

    func part0(lines: [String], extra: Void) throws -> String {
        return partCommon(lines: lines, target: "SHOVEL")
    }

    func part1(lines: [String], extra: Void) throws -> String {
        return partCommon(lines: lines, target: "X")
    }

    func main() -> [Bool] {
        [
            check("day-07/input/ex0.txt", "10185,13797", "<not found>"),
            check("day-07/input/real0.txt", "16477,15111", "15797,15050"),
        ]
    }
}
