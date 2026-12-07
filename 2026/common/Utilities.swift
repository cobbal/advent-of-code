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

extension Array {
    consuming func swappedAt(
        _ i: Self.Index,
        _ j: Self.Index
    ) -> Self {
        if i == j { return self }
        let elemI = self[i]
        let elemJ = self[j]
        return enumerated().map {
            $0.offset == i ? elemJ : $0.offset == j ? elemI : $0.element
        }
    }

    consuming func updating(_ index: Index, to element: Element) -> Self {
        enumerated().map { $0.offset == index ? element : $0.element }
    }
}
