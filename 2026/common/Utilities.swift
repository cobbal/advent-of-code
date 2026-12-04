extension Sequence {
    func sum(by collector: (Element) -> Int) -> Int {
        reduce(0) { $0 + collector($1) }
    }
}

extension Collection {
    subscript(safe index: Index) -> Element? {
        indices.contains(index) ? self[index] : nil
    }
}

func transpose<E>(_ arr: [[E]], fill: @autoclosure () -> E) -> [[E]] {
    let height = arr.count
    let width = arr.map(\.count).max() ?? 0
    return (0..<width).map { x in
        (0..<height).map { y in
            arr[y][safe: x] ?? fill()
        }
    }
}
