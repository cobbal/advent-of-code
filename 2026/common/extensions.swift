extension Sequence {
    func sum(by collector: (Element) -> Int) -> Int {
        reduce(0) { $0 + collector($1) }
    }
}
