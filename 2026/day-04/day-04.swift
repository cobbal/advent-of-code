struct Day04: Day {
    func number() -> Int { 3 }

    func compatible(_ chars: [Character]) -> Bool {
        Set(chars).subtracting(["?"]).count <= 1
    }

    func check(line: String) -> Int {
        let line = Array(line)
        return (1..<line.count).first { chunkSize in
            let chunks = (0..<((line.count + chunkSize - 1) / chunkSize)).map { i in
                Array(line[(chunkSize * i)..<min(line.count, chunkSize * i + chunkSize)])
            }
            let trChunks = transpose(chunks, fill: "?")
            return trChunks.allSatisfy(compatible)
        } ?? line.count
    }

    func part0(lines: [String], extra: Void) throws -> Int {
        lines.sum(by: check(line:))
    }

    func part1(lines: [String], extra: Void) throws -> Int {
        check(line: lines.joined())
    }

    func main() -> [Bool] {
        [
            check("day-04/input/ex0.txt", 16, 29),
            check("day-04/input/ex1.txt", 31, 16),
            check("day-04/input/real0.txt", 8027, 1696),
        ]
    }
}
