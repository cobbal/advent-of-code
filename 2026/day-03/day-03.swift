struct Day03: Day {
    let number = 3

    func part0(lines: [String]) throws -> Int {
        let grid = lines.map { $0.map { $0 == "#" } }
        let height = grid.count
        let width = grid[0].count
        grid.forEach { precondition($0.count == width) }

        return (0..<height-1).sum { y in
            (0..<width - 1).sum { x in
                guard grid[y][x] else { return 0 }
                return (1..<(min(height - y, width - x))).count { dx in
                    grid[y][x + dx] &&
                        grid[y + dx][x + dx] &&
                        grid[y + dx][x]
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
            trees.count { t1 in
                let dy = t1.y - t0.y
                let dx = t1.x - t0.x
                // Count each square only once by filtering to a quadrant. Also excludes 0-size squares.
                guard dx > 0, dy >= 0 else { return false }
                let t2 = Pos(y: t1.y + dx, x: t1.x - dy)
                let t3 = Pos(y: t2.y - dy, x: t2.x - dx)
                return trees.contains(t2) && trees.contains(t3)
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
