private let path = ".".utf8.first!
private let crystal = "#".utf8.first!
private let robot = "@".utf8.first!
private let shelter = "S".utf8.first!

struct Day10: Day {
    func number() -> Int { 10 }

    struct DFA<Alphabet: Hashable & CaseIterable> {
        let transitions: [[Alphabet: Int]]
        let accepting: Set<Int>

        func match(_ seq: any Sequence<Alphabet>) -> Bool {
            fatalError("oddly enough, not sure I need this function")
        }

        func intesecting(_ other: DFA) -> DFA {
            let width = other.transitions.count
            let height = self.transitions.count
            func newState(_ selfState: Int, _ otherState: Int) -> Int {
                width * selfState + otherState
            }
            let newTransitions = (0..<height).flatMap { selfState in
                (0..<width).map { otherState in
                    [Alphabet: Int](
                        uniqueKeysWithValues: Alphabet.allCases.compactMap { c in
                            guard
                                let selfTo = self.transitions[selfState][c],
                                let otherTo = other.transitions[otherState][c]
                            else { return nil }
                            return (c, newState(selfTo, otherTo))
                        }
                    )
                }
            }
            let newAccepting = Set(
                self.accepting.flatMap { selfState in
                    other.accepting.map { otherState in
                        newState(selfState, otherState)
                    }
                }
            )
            print("\(width * height) states")
            return DFA(transitions: newTransitions, accepting: newAccepting)
        }

        func pruned() -> DFA {
            var reachable: Set<Int> = []
            var stack = [0]
            while let state = stack.popLast() {
                if reachable.contains(state) { continue }
                reachable.insert(state)
                stack.append(contentsOf: transitions[state].values)
            }
            print("pruned \(transitions.count) -> \(reachable.count)")
            guard reachable.count < transitions.count else { return self }
            let stateMap = reachable.sorted()
            let revStateMap = Dictionary(
                uniqueKeysWithValues: stateMap.enumerated().map { ($0.element, $0.offset) }
            )
            let newTransisions = stateMap.map { oldStateFrom in
                transitions[oldStateFrom].mapValues { oldStateTo in revStateMap[oldStateTo]! }
            }
            let newAccepting = Set(accepting.compactMap { oldState in revStateMap[oldState] })
            return DFA(transitions: newTransisions, accepting: newAccepting)
        }

        func minLengthMatch() -> [Alphabet] {
            var seen: Set<Int> = [0]
            var queue = [(0, [Alphabet]())]
            while let (state, trace) = queue.first {
                queue.remove(at: 0)
                for (c, next) in transitions[state] {
                    if accepting.contains(next) {
                        return trace + [c]
                    }
                    if !seen.contains(next) {
                        seen.insert(next)
                        queue.append((next, trace + [c]))
                    }
                }
            }
            fatalError("not found")
        }
    }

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

        func bfs(start: Vec2) -> Int {
            var seen: Set<Vec2> = [start]
            var queue = [(start, 0)]
            while let (pos, dist) = queue.first {
                queue.remove(at: 0)
                for dir in Dir.allCases {
                    let next = pos + dir.delta()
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

        func dfa(start: Vec2) -> DFA<Dir> {
            var states: [Vec2: Int] = [:]
            var transitions: [[Dir: Int]] = []
            func dfs(pos: Vec2) -> Int {
                if let index = states[pos] { return index }
                let index = transitions.count
                states[pos] = index
                transitions.append([:])

                for dir in Dir.allCases {
                    let next = pos + dir.delta()
                    switch self[next] {
                    case shelter, path, robot:
                        transitions[index][dir] = dfs(pos: next)
                    default:
                        transitions[index][dir] = index
                    }
                }
                return index
            }
            _ = dfs(pos: start)
            let accepting = Set(states.keys.compactMap { self[$0] == shelter ? states[$0] : nil })
            return DFA(transitions: transitions, accepting: accepting)
        }
    }

    func part0(lines: [String], extra: Void) throws -> Int {
        func solve(region: [String]) -> Int {
            let grid = Grid(region.map { Array($0.utf8) })
            return grid.indices().filter { grid[$0] == robot }.sum { start in
                grid.dfa(start: start).minLengthMatch().count
            }
        }
        return lines.split(separator: "").map { solve(region: Array($0)) }.reduce(1, *)
    }

    func part1(lines: [String], extra: Void) throws -> Int {
        func solve(region: [String]) -> Int {
            let grid = Grid(region.map { Array($0.utf8) })

            let dfas = grid.indices().filter { grid[$0] == robot }.map { start in
                grid.dfa(start: start)
            }
            let combinedDFA = dfas.dropFirst().reduce(dfas.first!) { lhs, rhs in
                lhs.intesecting(rhs).pruned()
            }
            return combinedDFA.minLengthMatch().count
        }
        return lines.split(separator: "").map { solve(region: Array($0)) }.reduce(1, *)
    }

    func main() -> [Bool] {
        [
            check("day-10/input/ex0.txt", 48384, 11424),
            check("day-10/input/real0.txt", 41844940800, -1),
        ]
    }
}
