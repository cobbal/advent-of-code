struct Day05: Day {
    func number() -> Int { 5 }

    enum Button {
        case digit(Int)
        case mul(Int)
        case div(Int)
        case replace(Int, Int)
        case oct
    }

    func parseButton(_ str: [Character]) -> Button {
        switch (str[1], str[2], str[safe: 3], str[safe: 4]) {
        case let (digit, "]", nil, nil): return .digit(Int(String(digit))!)
        case let ("*", digit, "]", nil): return .mul(Int(String(digit))!)
        case let ("/", digit, "]", nil): return .div(Int(String(digit))!)
        case let (from, "-", ">", .some(to)): return .replace(Int(String(from))!, Int(String(to))!)
        case ("o", "c", "t", "]"): return .oct
        case ("b", "k", "s", "p"): return .div(10)
        default: fatalError("can't parse `\(String(str))'")
        }
    }

    func press(_ value: Int, _ button: Button) -> Int {
        switch button {
        case .digit(let num): value * 10 + num
        case .mul(let num): value * num
        case .div(let num): value / num
        case .replace(let from, let to):
            Int(String(value).replacingOccurrences(of: String(from), with: String(to)))!
        case .oct:
            Int(String(value, radix: 8))!
        }
    }

    func pressAll(_ values: Set<Int>, _ buttons: [Button]) -> Set<Int> {
        Set(
            values.flatMap {value in
                buttons.map {button in
                    press(value, button)
                }
            }.filter { $0 < 10000 }
        )
    }

    func part0(lines: [String], extra: Void) throws -> Int {
        let buttons = lines[0].split(separator: " ").map { parseButton(Array($0)) }

        let values = (0..<3).reduce(Set([0])) { values, _ in
            values.union(pressAll(values, buttons))
        }
        return values.sum(by: \.self)
    }

    func part1(lines: [String], extra: Void) throws -> Int {
        let buttons = lines[0].split(separator: " ").map { parseButton(Array($0)) }

        func loop(fresh: Set<Int>, old: Set<Int>) -> Set<Int> {
            if fresh.isEmpty { return old }
            let newPossibilities = pressAll(fresh, buttons).subtracting(old)
            return loop(fresh: newPossibilities, old: old.union(fresh))
        }
        return loop(fresh: [0], old: []).sum(by: \.self)
    }

    func main() -> [Bool] {
        [
            check("day-05/input/ex0.txt", 4268, 35332647),
            check("day-05/input/real0.txt", 17925, 41404222),
        ]
    }
}
