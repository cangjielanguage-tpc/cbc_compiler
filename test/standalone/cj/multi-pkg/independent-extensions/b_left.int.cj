package b_left

import a_value.Value

public interface Left<T> {
    operator func +(rhs: T): T
}

extend Value <: Left<Value> {
    public operator func +(rhs: Value): Value { Value(n + rhs.n) }
}

@OverflowThrowing
func add<T>(x: T, y: T): T where T <: Left<T> {
    x + y
}

public func addLeft(): Int64 {
    add(Value(1), Value(2)).n
}
