enum Cond {
    case accLt(Int)
    case accGt(Int)
}

enum Inst {
    case addAcc(Int)
    case subAcc(Int)
}
typealias Op = (inst: Inst, cond: Cond?)

struct CountedSet<Element: Hashable>: ExpressibleByArrayLiteral {
    let counts: [Element: Int]

    func flatMap<C: Collection>(body: (Element) throws -> C) rethrows -> CountedSet<C.Element> where C: Sequence {
        let newCounts = [C.Element: Int](
            try counts.flatMap {
                let (element, count) = $0
                return try body(element).map { ($0, count) }
            }, uniquingKeysWith: +)
        return CountedSet<C.Element>(counts: newCounts)
    }

    func filter(body: (Element) throws -> Bool) rethrows -> CountedSet {
        try CountedSet(counts: counts.filter { try body($0.key) })
    }

    init(arrayLiteral elements: Element...) {
        self.init(counts: Dictionary(elements.map { ($0, 1) }, uniquingKeysWith: +))
    }

    init(counts: [Element: Int]) {
        self.counts = counts
    }
}

struct Day11: Day {
    func number() -> Int { 11 }

    fileprivate func parse(line: String) -> Op {
        let words = line.split(separator: " ").map(String.init)
        let inst: Inst
        let cond: Cond?
        if words[3] == "+" {
            inst = .addAcc(Int(words[4])!)
        } else {
            precondition(words[3] == "-")
            inst = .subAcc(Int(words[2])!)
        }
        if words[safe: 5] == nil {
            cond = nil
        } else if words[7] == "<" {
            cond = .accLt(Int(words[8])!)
        } else {
            precondition(words[7] == ">")
            cond = .accGt(Int(words[8])!)
        }
        return (inst, cond)
    }

    func step(acc: Int, op: Op) -> Int {
        switch op.cond {
        case .accLt(let bound) where acc >= bound:
            return acc
        case .accGt(let bound) where acc <= bound:
            return acc
        default: ()
        }
        switch op.inst {
        case .addAcc(let x):
            return acc + x
        case .subAcc(let x):
            return x - acc
        }
    }

    func revStep(postAcc: Int, op: Op) -> [Int] {
        let preAcc: Int
        switch op.inst {
        case .addAcc(let x):
            preAcc = postAcc - x
        case .subAcc(let x):
            preAcc = x - postAcc
        }
        return [preAcc, postAcc].filter { step(acc: $0, op: op) == postAcc }
    }

    struct IntRange: Hashable {
        // both inclusive
        let lo: Int?
        let hi: Int?

        init(_ lo: Int?, _ hi: Int?) {
            if let lo, let hi { precondition(lo <= hi) }
            self.lo = lo
            self.hi = hi
        }

        func iLo() -> Int { lo ?? .min }
        func iHi() -> Int { hi ?? .max }

        func contains(_ x: Int) -> Bool {
            (iLo()...iHi()).contains(x)
        }
    }

    func absStep(accRange: IntRange, op: Op) -> [IntRange] {
        func doInst(_ range: IntRange) -> IntRange {
            switch op.inst {
            case .addAcc(let x):
                return IntRange(range.lo.map { $0 + x }, range.hi.map { $0 + x })
            case .subAcc(let x):
                return IntRange(range.hi.map { x - $0 }, range.lo.map { x - $0 })
            }
        }
        switch op.cond {
        case .none:
            return [doInst(accRange)]
        case .accLt(let bound):
            if accRange.iHi() < bound  { // all yes
                return [doInst(accRange)]
            } else if accRange.iLo() >= bound { // all no
                return [accRange]
            } else {
                let yesRange = IntRange(accRange.lo, bound - 1)
                let noRange = IntRange(bound, accRange.hi)
                return [doInst(yesRange), noRange]
            }
        case .accGt(let bound):
            if accRange.iLo() > bound { // all yes
                return [doInst(accRange)]
            } else if accRange.iHi() <= bound { // all no
                return [accRange]
            } else {
                let noRange = IntRange(accRange.lo, bound)
                let yesRange = IntRange(bound + 1, accRange.hi)
                return [noRange, doInst(yesRange)]
            }
        }
    }

    func part0(lines: [String], extra: Void) throws -> Int {
        lines.map(parse).reduce(2026, step)
    }

    func part1(lines: [String], extra: Void) throws -> Int {
        let ops = lines.map(parse)

        func loop(_ i: Int, _ accs: CountedSet<IntRange>) -> CountedSet<IntRange> {
            // print("\(i) / \(ops.count): \(accs.counts)")
            guard i < ops.count else { return accs }
            return loop(i + 1, accs.flatMap { absStep(accRange: $0, op: ops[i]) })
        }
        let ranges = loop(0, [IntRange(nil, nil)]).filter { $0.contains(2026) }
        return ranges.counts.values.sum(by: \.self)
    }

    func main() -> [Bool] {
        [
            check("day-11/input/ex0.txt", 3545, 40),
            check("day-11/input/real0.txt", 19499804, 133737155209166),
        ]
    }
}
