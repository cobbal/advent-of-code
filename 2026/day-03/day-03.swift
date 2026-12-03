struct Day03: Day {
    let number = 3

    func isSquare(_ grid: [[Bool]], y: Int, x: Int, dy: Int, dx: Int) -> Bool {
        true &&
            grid[y][x] &&
            grid[y + dy][x + dx] &&
            grid[y + dy + dx][x + dx - dy] &&
            grid[y + dx][x - dy]
    }

    func part0(lines: [String]) throws -> Int {
        let grid = lines.map { $0.map { $0 == "#" } }
        let width = grid.count
        grid.forEach { precondition($0.count == width) }

        return (0..<width-1).sum { y in
            (0..<width - 1).sum { x in
                (1..<(width - max(y, x))).sum { dx in
                    isSquare(grid, y: y, x: x, dy: 0, dx: dx) ? 1 : 0
                }
            }
        }
    }

    func part1(lines: [String]) throws -> Int {
        let grid = lines.map { $0.map { $0 == "#" } }
        let width = grid.count
        grid.forEach { precondition($0.count == width) }

        return (0..<width-1).sum { y in
            (0..<width - 1).sum { x in
                (1..<(width - max(y, x))).sum { dx in
                    (0..<min(x + 1, width - y - dx)).sum { dy in
                        isSquare(grid, y: y, x: x, dy: dy, dx: dx) ? 1 : 0
                    }
                }
            }
        }
    }

    func main() -> [Bool] {
        [
            check("day-03/input-ex0.txt", 5, 6),
            check("day-03/input-ex1.txt", 1, 5),
            check("day-03/input-real0.txt", 384, -1),
        ]
    }
}
