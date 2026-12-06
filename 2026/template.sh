#!/usr/bin/env bash
set -euo pipefail

iDay=$(( $1 ))
decDay=$(printf "%02d" "$iDay")
hexDay=$(printf "%02x" "$iDay")

echo "templating day-$decDay"
mkdir -p "day-$decDay/input"

cat >"day-${decDay}/day-${decDay}.swift" <<EOF
struct Day${decDay}: Day {
    func number() -> Int { ${iDay} }

    func part0(lines: [String], extra: Void) throws -> Int {
        return 0
    }

    func part1(lines: [String], extra: Void) throws -> Int {
        return 0
    }

    func main() -> [Bool] {
        [
            check("day-${decDay}/input/ex0.txt", -1, -1),
            check("day-${decDay}/input/real0.txt", -1, -1),
        ]
    }
}
EOF

touch "day-$decDay/input/ex0.txt"
touch "day-$decDay/input/real0.txt"
