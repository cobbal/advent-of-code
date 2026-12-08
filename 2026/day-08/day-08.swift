struct Day08: Day {
    func number() -> Int { 8 }

    func parse(lines: [String]) -> (seed: [Character], start: Int64, length: Int64) {
        let words = lines.map { $0.split(separator: " ").last! }
        return (Array(words[0]), Int64(words[1])! - 1, Int64(words[2])!)
    }

    func triangle(_ n: Int64) -> Int64 {
        n * (n + 1) / 2
    }

    func detriangle(_ tri: Int64) -> Int64 {
        // tri = n * (n + 1) / 2
        // n^2 + n - 2*tri = 0
        Int64((-1.0 + Double(1 + 8 * tri).squareRoot()) / 2.0)
    }

    func lookup(seed: [Character], i: Int64) -> Character {
        if i < seed.count {
            return seed[Int(i)]
        }
        let generation = detriangle(i - Int64(seed.count))
        let genStart = Int64(seed.count) + triangle(generation)
        let revPos = i - genStart
        let srcPos = 2 * generation - revPos
        return lookup(seed: seed, i: srcPos)
    }

    func common(lines: [String], offset: Int64) -> String {
        let input = parse(lines: lines)
        let startPos = input.start + offset
        return String(
            (startPos..<(startPos + input.length)).map { i in
                lookup(seed: input.seed, i: i)
            }
        )
    }

    func part0(lines: [String], extra: Void) throws -> String {
        return common(lines: lines, offset: 0)
    }

    func part1(lines: [String], extra: Void) throws -> String {
        return common(lines: lines, offset: 100_000_000_000_000)
    }

    func main() -> [Bool] {
        [
            check("day-08/input/ex0.txt", "dceacbed", "edebcaac"),
            check("day-08/input/real0.txt", "vgqwghpqwmbhpqvq", "mbqpqvgmbhpwqvgm"),
        ]
    }
}
