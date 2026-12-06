struct Day03: Day {
    func number() -> Int { 3 }

    struct Pos: Hashable {
        let y: Int
        let x: Int
    }

    func common(_ lines: [String], dyRange: any RangeExpression<Int>) -> Int {
        let trees = lines.enumerated().flatMap { yLine in
            yLine.1.enumerated().compactMap { xChar in
                xChar.1 == "#" ? Pos(y: yLine.0, x: xChar.0) : nil
            }
        }
        let treeSet = Set(trees)

        return trees.enumerated().sum {
            let (i, t0) = $0
            return trees[(i + 1)...].count { t1 in
                let dy = t1.y - t0.y
                let dx = t1.x - t0.x
                // Count each square only once by filtering to a quadrant
                guard dx > 0, dyRange.contains(dy) else { return false }
                let t2 = Pos(y: t1.y + dx, x: t1.x - dy)
                let t3 = Pos(y: t2.y - dy, x: t2.x - dx)
                return treeSet.contains(t2) && treeSet.contains(t3)
            }
        }
    }

    func part0(lines: [String], extra: Void) throws -> Int {
        common(lines, dyRange: 0...0)
    }

    func part1(lines: [String], extra: Void) throws -> Int {
        common(lines, dyRange: 0...)
    }

    func main() -> [Bool] {
        [
            check("day-03/input/ex0.txt", 5, 6),
            check("day-03/input/ex1.txt", 1, 5),
            check("day-03/input/real0.txt", 384, 1785),
        ]
    }
}
