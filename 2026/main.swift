import Foundation

#if canImport(Glibc)
import Glibc
#endif

let days: [any Day] = [
    // Day01(),
    // Day02(),
    // Day03(),
    // Day04(),
    // Day05(),
    // Day06(),
    // Day07(),
    // Day08(),
    // Day09(),
    Day10(),
    // Day11(),
    // Day12(),
]

extension Result {
    func asOption() -> Success? {
        if case .success(let value) = self { value } else { nil }
    }
}

extension StringProtocol {
    func leftPad(_ pad: String, _ toCount: Int) -> String {
        let padLen = Swift.max(0, toCount - unicodeScalars.count)
        return String(repeating: pad, count: padLen) + self
    }

    func rightPad(_ pad: String, _ toCount: Int) -> String {
        let padLen = Swift.max(0, toCount - unicodeScalars.count)
        return self + String(repeating: pad, count: padLen)
    }
}

protocol Day {
    associatedtype PartExtra = Void

    func number() -> Int
    func main() -> [Bool]
    associatedtype R0: Equatable = Int
    associatedtype R1: Equatable = R0
    func part0(lines: [String], extra: PartExtra) throws -> R0
    func part1(lines: [String], extra: PartExtra) throws -> R1
}

extension Day {
    func name() -> String {
        return "day-" + "\(number())".leftPad("0", 2)
    }

    func check(_ path: String, extra: PartExtra, _ expected0: R0, _ expected1: R1) -> Bool {
        let contents: String
        do {
            contents = try String(contentsOf: URL(fileURLWithPath: path), encoding: .utf8)
        } catch {
            print("error while reading \(path): \(error)")
            return false
        }
        let lines = contents
            .trimmingCharacters(in: .newlines)
            .split(omittingEmptySubsequences: false, whereSeparator: \.isNewline)
            .map(String.init)
        let result0 = Result { try part0(lines: lines, extra: extra) }
        let result1 = Result { try part1(lines: lines, extra: extra) }
        let good0 = result0.asOption() == expected0
        let good1 = result1.asOption() == expected1
        let goodStr = { $0 ? "\u{2705} good" : "\u{274c} bad " }
        func describe<T>(_ res: Result<T, any Error>) -> String {
            switch res {
            case .success(let value): return "\(value)"
            case .failure(let error):
                print(error)
                return "<ERROR>"
            }
        }
        print(
            (path + ":").rightPad(" ", 25),
            describe(result0).leftPad(" ", 20),
            goodStr(good0),
            describe(result1).leftPad(" ", 20),
            goodStr(good1),
        )

        return good0 && good1
    }
}

extension Day where PartExtra == Void {
    func check(_ path: String, _ expected0: R0, _ expected1: R1) -> Bool {
        check(path, extra: (), expected0, expected1)
    }
}

func time<R>(message: String = "time", _ body: () throws -> R) rethrows -> R {
    let start = Date()
    let result = try body()
    let end = Date()
    print("\(message): \(Int((end.timeIntervalSince(start) * 1000).rounded()))ms")
    print()
    return result
}

let failures = time(message: "total time") {
    days.compactMap { day in
        print("=== \(day.name()) ===")
        let result = time { day.main().allSatisfy(\.self) ? nil : day.number() }
        return result
    }
}

print("\(failures.count) days failed: \(failures)")
exit(failures.isEmpty ? 0 : 1)
