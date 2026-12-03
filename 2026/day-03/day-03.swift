struct Day03: Day {
    let number = 3

    func part0(lines: [String]) throws -> Int {
        let grid = lines.map { $0.map { $0 == "#" } }
        let width = grid.count
        grid.forEach { precondition($0.count == width) }

        return (0..<width-1).sum { y in
            (0..<width - 1).sum { x in
                guard grid[y][x] else { return 0 }
                return (1..<(width - max(y, x))).sum { dx in
                    guard grid[y][x + dx],
                          grid[y + dx][x + dx],
                          grid[y + dx][x]
                    else { return 0 }
                    return 1
                }
            }
        }
    }

    struct Pos: Hashable {
        let y: Int
        let x: Int
    }

    func part1(lines: [String]) throws -> Int {
        let trees = Set(
            lines.enumerated().flatMap {
                let (y, line) = $0
                return line.enumerated().compactMap {
                    let (x, char) = $0
                    return char == "#" ? Pos(y: y, x: x) : nil
                }
            }
        )
        return trees.sum { t0 in
            trees.sum { t1 in
                let dy = t1.y - t0.y
                let dx = t1.x - t0.x
                guard dx > 0, dy >= 0 else { return 0 }
                let t2 = Pos(y: t1.y + dx, x: t1.x - dy)
                let t3 = Pos(y: t2.y - dy, x: t2.x - dx)
                return trees.contains(t2) && trees.contains(t3) ? 1 : 0
            }
        }
    }

    func main() -> [Bool] {
        [
            check("day-03/input-ex0.txt", 5, 6),
            check("day-03/input-ex1.txt", 1, 5),
            check("day-03/input-real0.txt", 384, 1785),
        ]
    }
}
