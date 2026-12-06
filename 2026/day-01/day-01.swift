struct Day01: Day {
    func number() -> Int { 1 }

    func part0(lines: [String], extra: Void) throws -> Int {
        let ints = lines.compactMap(Int.init)
        let counts = ints.reduce(FunDict<Int, Int>.empty()) { acc, next in
            acc.update(next) { ($0 ?? 0) + 1 }
        }
        return counts.sorted { $0.value > $1.value }.map(\.key).prefix(3).reduce(1, *)
    }

    func part1(lines: [String], extra: Void) throws -> Int {
        let ints = lines.compactMap(Int.init)
        let counts = ints.reduce(FunDict<Int, Int>.empty()) { acc, next in
            acc.update(next) { ($0 ?? 0) + 1 }
        }
        return counts.sorted { $0.value < $1.value }.map(\.key).prefix(3).reduce(1, *)
    }

    func main() -> [Bool] {
        [
            check("day-01/input/ex0.txt", 186276, 193050),
            check("day-01/input/real0.txt", 164978112, 115458408),
        ]
    }
}
