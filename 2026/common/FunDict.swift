/// Okasaki's red-black trees
struct FunDict<Key: Comparable, Value> {
    struct Element {
        let key: Key
        let value: Value
    }
    fileprivate enum Color { case red, blk }
    fileprivate enum Tree {
        case empty
        indirect case node(Color, Tree, Element, Tree)
    }
    fileprivate enum ExtColor { case red, blk, doubleBlack }
    fileprivate enum ExtTree {
        case blackLeaf
        case doubleBlackLeaf
        case node(ExtColor, Tree, Element, Tree)
    }

    fileprivate let tree: Tree
}

extension FunDict {
    static func empty() -> FunDict { .init(tree: .empty) }

    func lookup(_ key: Key) -> Value? {
        tree.lookup(key)
    }
}

extension FunDict.Tree {
    func lookup(_ key: Key) -> Value? {
        switch self {
        case .empty: return nil
        case let .node(_, left, kv, right):
            if key == kv.key {
                return kv.value
            } else if key < kv.key {
                return left.lookup(key)
            } else {
                return right.lookup(key)
            }
        }
    }

    func blackened() -> FunDict.Tree {
        guard case let .node(.red, left, kv, right) = self else { return self }
        return .node(.blk, left, kv, right)
    }

    func color() -> FunDict.Color {
        switch self {
        case .empty: return .blk
        case let .node(color, _, _, _): return color
        }
    }
}

extension FunDict {
    fileprivate static func balance(_ color: Color, _ left: Tree, _ kv: Element, _ right: Tree) -> Tree {
        switch (color, left, kv, right) {
        case let (.blk, .node(.red, .node(.red, a, x, b), y, c), z, d),
             let (.blk, .node(.red, a, x, .node(.red, b, y, c)), z, d),
             let (.blk, a, x, .node(.red, .node(.red, b, y, c), z, d)),
             let (.blk, a, x, .node(.red, b, y, .node(.red, c, z, d))):
            return .node(.red, .node(.blk, a, x, b), y, .node(.blk, c, z, d))
        default:
            return .node(color, left, kv, right)
        }
    }

    func update(_ key: Key, updater: (Value?) -> Value) -> FunDict {
        func upd(_ tree: Tree) -> Tree {
            switch tree {
            case .empty: return .node(.red, .empty, Element(key: key, value: updater(nil)), .empty)
            case let .node(color, a, y, b):
                if key == y.key {
                    return .node(color, a, Element(key: key, value: updater(y.value)), b)
                } else if key < y.key {
                    return FunDict.balance(color, upd(a), y, b)
                } else {
                    return FunDict.balance(color, a, y, upd(b))
                }
            }
        }
        let tree = upd(self.tree)
        return FunDict(tree: tree.blackened())
    }

    func set(_ key: Key, _ value: Value) -> FunDict {
        update(key) { _ in value }
    }

    func toArray() -> [Element] {
        func arr(_ tree: Tree) -> [Element] {
            switch tree {
            case .empty: return []
            case let .node(_, left, kv, right): return arr(left) + [kv] + arr(right)
            }
        }
        return arr(tree)
    }
}

extension FunDict: Sequence {
    func makeIterator() -> [Element].Iterator {
        toArray().makeIterator()
    }
}


// Deletion. See https://matt.might.net/papers/germane2014deletion.pdf
extension FunDict.Tree {
    fileprivate func deleteMin() -> (FunDict.Element, FunDict.ExtTree)? {
        switch self {
        case .empty:
            return nil
        case let .node(.red, .empty, x, .empty):
            return (x, .blackLeaf)
        case let .node(.blk, .empty, x, .empty):
            return (x, .doubleBlackLeaf)
        case let .node(.blk, .empty, x, .node(.red, a, y, b)):
            return (x, .node(.blk, a, y, b))
        case let .node(color, a, x, b):
            let (min, newA) = a.deleteMin()!
            return (min, FunDict.rotate(color, newA, x, .init(b)))
        }
    }
}

extension FunDict.ExtTree {
    func isDoubleBlack() -> Bool {
        switch self {
        case .doubleBlackLeaf, .node(.doubleBlack, _, _, _): return true
        default: return false
        }
    }

    func unDoubleBlack() -> FunDict.Tree {
        switch self {
        case .doubleBlackLeaf: return .empty
        case let .node(.doubleBlack, left, kv, right): return .node(.blk, left, kv, right)
        default: fatalError("FunDict: internal inconsistency")
        }
    }
}

extension FunDict {
    func pop(key: Key) -> (FunDict, Element)? {
        tree.redden().del(key).map { (FunDict(tree: $0.0.asTree()!), $0.1) }
    }

    func delete(key: Key) -> FunDict {
        pop(key: key)?.0 ?? self
    }

    fileprivate static func extBalance(_ color: ExtColor, _ left: Tree, _ kv: Element, _ right: Tree) -> ExtTree {
        switch (color, left, kv, right) {
        case let (.blk, .node(.red, .node(.red, a, x, b), y, c), z, d),
             let (.blk, .node(.red, a, x, .node(.red, b, y, c)), z, d),
             let (.blk, a, x, .node(.red, .node(.red, b, y, c), z, d)),
             let (.blk, a, x, .node(.red, b, y, .node(.red, c, z, d))):
            return .node(.red, .node(.blk, a, x, b), y, .node(.blk, c, z, d))
        case let (.doubleBlack, .node(.red, a, x, .node(.red, b, y, c)), z, d),
             let (.doubleBlack, a, x, .node(.red, .node(.red, b, y, c), z, d)):
            return .node(.blk, .node(.blk, a, x, b), y, .node(.blk, c, z, d))
        default:
            return .node(.blk, left, kv, right)
        }
    }

    fileprivate static func rotate(
        _ color: Color,
        _ left: ExtTree,
        _ kv: Element,
        _ right: ExtTree
    ) -> ExtTree {
        switch (color, left, kv, right) {
        case let (.red, axb, y, .node(.blk, c, z, d)) where axb.isDoubleBlack():
            return extBalance(.blk, .node(.red, axb.unDoubleBlack(), y, c), z, d)
        case let (.red, .node(.blk, a, x, b), y, czd) where czd.isDoubleBlack():
            return extBalance(.blk, a, x, .node(.red, b, y, czd.unDoubleBlack()))
        case let (.blk, axb, y, .node(.blk, c, z, d)) where axb.isDoubleBlack():
            return extBalance(.doubleBlack, .node(.red, axb.unDoubleBlack(), y, c), z, d)
        case let (.blk, .node(.blk, a, x, b), y, czd) where czd.isDoubleBlack():
            return extBalance(.doubleBlack, a, x, .node(.red, b, y, czd.unDoubleBlack()))
        case let (.blk, awb, x, .node(.red, .node(.blk, c, y, d), z, e)) where awb.isDoubleBlack():
            return .node(.blk, balance(.blk, .node(.red, awb.unDoubleBlack(), x, c), y, d), z, e)
        case let (.blk, .node(.red, a, w, .node(.blk, b, x, c)), y, dze) where dze.isDoubleBlack():
            return .node(.blk, a, w, balance(.blk, b, x, .node(.red, c, y, dze.unDoubleBlack())))
        default:
            return .node(.init(color), left.asTree()!, kv, right.asTree()!)
        }
    }
}

extension FunDict.ExtColor {
    init(_ color: FunDict.Color) {
        switch color {
        case .red: self = .red
        case .blk: self = .blk
        }
    }
}

extension FunDict.ExtTree {
    init(_ tree: FunDict.Tree) {
        switch tree {
        case .empty: self = .blackLeaf
        case let .node(color, left, kv, right): self = .node(.init(color), left, kv, right)
        }
    }

    func asTree() -> FunDict.Tree? {
        switch self {
        case .blackLeaf: return .empty
        case let .node(.red, left, kv, right): return .node(.red, left, kv, right)
        case let .node(.blk, left, kv, right): return .node(.blk, left, kv, right)
        case .doubleBlackLeaf: return nil
        case .node(.doubleBlack, _, _, _): return nil
        }
    }
}

extension FunDict.Tree {
    fileprivate func del(_ key: Key) -> (FunDict.ExtTree, FunDict.Element)? {
        switch self {
        case .empty:
            return nil
        case let .node(.red, .empty, kv, .empty) where kv.key == key:
            return (.blackLeaf, kv)
        case let .node(.blk, .node(.red, a, x, b), kv, .empty) where kv.key == key:
            return (.node(.blk, a, x, b), kv)
        case let .node(.blk, .empty, kv, .empty) where kv.key == key:
            return (.doubleBlackLeaf, kv)
        case let .node(color, left, kv, right):
            if kv.key == key {
                let (newKV, newRight) = right.deleteMin()!
                return (FunDict.rotate(color, .init(left), newKV, newRight), kv)
            } else if kv.key < key {
                guard let (newLeft, element) = left.del(key) else { return nil }
                return (FunDict.rotate(color, newLeft, kv, .init(right)), element)
            } else {
                guard let (newRight, element) = right.del(key) else { return nil }
                return (FunDict.rotate(color, .init(left), kv, newRight), element)
            }
        }
    }

    func redden() -> FunDict.Tree {
        switch self {
        case let .node(.blk, a, kv, b) where a.color() == .blk && b.color() == .blk:
            return .node(.red, a, kv, b)
        default:
            return self
        }
    }
}
