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

    fileprivate let tree: Tree
}

extension FunDict {
    static var empty: Self { .init(tree: .empty) }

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

    var blackened: Self {
        guard case let .node(.red, left, kv, right) = self else { return self }
        return .node(.blk, left, kv, right)
    }
}

extension FunDict {
    fileprivate static func balance(_ color: Color, _ left: Tree, _ kv: Element, _ right: Tree) -> Tree {
        switch (color, left, kv, right) {
        case let (.blk, .node(.red, .node(.red, a, x, b), y, c), z, d):
            return .node(.red, .node(.blk, a, x, b), y, .node(.blk, c, z, d))
        case let (.blk, .node(.red, a, x, .node(.red, b, y, c)), z, d):
            return .node(.red, .node(.blk, a, x, b), y, .node(.blk, c, z, d))
        case let (.blk, a, x, .node(.red, .node(.red, b, y, c), z, d)):
            return .node(.red, .node(.blk, a, x, b), y, .node(.blk, c, z, d))
        case let (.blk, a, x, .node(.red, b, y, .node(.red, c, z, d))):
            return .node(.red, .node(.blk, a, x, b), y, .node(.blk, c, z, d))
        default:
            return .node(color, left, kv, right)
        }
    }

    func update(_ key: Key, updater: (Value?) -> Value) -> Self {
        func upd(_ tree: Tree) -> Tree {
            switch tree {
            case .empty: return .node(.red, .empty, Element(key: key, value: updater(nil)), .empty)
            case let .node(color, a, y, b):
                if key == y.key {
                    return .node(color, a, Element(key: key, value: updater(y.value)), b)
                } else if key < y.key {
                    return Self.balance(color, upd(a), y, b)
                } else {
                    return Self.balance(color, a, y, upd(b))
                }
            }
        }
        let tree = upd(self.tree)
        return FunDict(tree: tree.blackened)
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
