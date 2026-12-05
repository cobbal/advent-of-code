struct FunSet<Element: Comparable> {
    private let dict: FunDict<Element, ()>
}

extension FunSet {
    static func empty() -> FunSet { FunSet(dict: .empty()) }

    func contains(_ element: Element) -> Bool {
        dict.lookup(element) != nil
    }

    func insert(_ element: Element) -> FunSet {
        FunSet(dict: dict.set(element, ()))
    }

    func remove(_ element: Element) -> FunSet {
        FunSet(dict: dict.delete(key: element))
    }
}

extension FunSet: Sequence {
    func toArray() -> [Element] {
        dict.toArray().map(\.key)
    }

    func makeIterator() -> [Element].Iterator {
        toArray().makeIterator()
    }
}

extension FunSet: ExpressibleByArrayLiteral {
    init<S: Sequence>(_ sequence: S) where S.Element == Element {
        self = sequence.reduce(.empty()) { $0.insert($1) }
    }

    init(arrayLiteral elements: Element...) {
        self = FunSet(elements)
    }
}
