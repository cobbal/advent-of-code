struct Vec2: Hashable {
    let x: Int
    let y: Int
    static func + (lhs: Vec2, rhs: Vec2) -> Vec2 {
        Vec2(x: lhs.x + rhs.x, y: lhs.y + rhs.y)
    }
    static func - (lhs: Vec2, rhs: Vec2) -> Vec2 {
        Vec2(x: lhs.x - rhs.x, y: lhs.y - rhs.y)
    }
    static func * (lhs: Int, rhs: Vec2) -> Vec2 {
        Vec2(x: lhs * rhs.x, y: lhs * rhs.y)
    }
    static func zero() -> Vec2 {
        return Vec2(x: 0, y: 0)
    }
}

extension Vec2: CustomStringConvertible {
    var description: String {
        "\(x),\(y)"
    }
}
