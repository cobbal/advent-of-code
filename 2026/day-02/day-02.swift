struct Day02: Day {
    func number() -> Int { 2 }

    let order = Array("roygbv")

    func dist(_ c0: Character, _ c1: Character) -> Int {
        let o0 = order.firstIndex(of: c0)!
        let o1 = order.firstIndex(of: c1)!
        return ((o1 - o0) + 5) % 6 + 1
    }

    func part0(lines: [String], extra: Void) throws -> Int {
        let distances = zip("r" + lines[0], lines[0]).map { dist($0.0, $0.1) }
        return distances.reduce(0, +)
    }

    func part1(lines: [String], extra: Void) throws -> Int {
        let counts = lines[0].reduce(FunDict<Character, Int>.empty()) { acc, next in
            acc.update(next) { ($0 ?? 0) + 1 }
        }

        func loop(pos: Character, remaining: [Character], acc: Int) -> Int {
            guard let next = remaining.max(by: { dist(pos, $0) < dist(pos, $1) }) else { return acc }
            return loop(
                pos: next,
                remaining: remaining.filter { $0 != next },
                acc: acc + dist(pos, next) + (counts.lookup(next)! - 1) * 6
            )
        }

        return loop(pos: "r", remaining: counts.map(\.key), acc: 0)
    }

    func main() -> [Bool] {
        [
            check("day-02/input/ex0.txt", 16, 25),
            check("day-02/input/ex1.txt", 16, 32),
            check("day-02/input/ex2.txt", 21, 33),
            check("day-02/input/ex3.txt", 37, 55),
            check("day-02/input/ex4.txt", 23, 103),
            check("day-02/input/real0.txt", 3529, 5815),
        ]
    }
}
