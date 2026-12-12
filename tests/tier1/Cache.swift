public protocol Reader {
    associatedtype Item
    var size: Int { get }
    func read() async throws -> Item
}
public actor Cache {
    public private(set) var size: Int = 0
    private func hidden() {}
    public var hits = 0, misses = 0
    public init() {}
}
public extension Cache {
    func clear() { size = 0 }
}
public enum ResultCode {
    case ok, failed(Int)
}
