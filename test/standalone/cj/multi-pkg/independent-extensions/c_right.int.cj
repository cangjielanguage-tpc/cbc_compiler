package c_right

import a_value.Value

public interface Right<T> {
    operator func +(rhs: T): T
}

extend Value <: Right<Value> {
    public operator func +(rhs: Value): Value { Value(n + rhs.n + 100) }
}

@OverflowThrowing
func add<T>(x: T, y: T): T where T <: Right<T> {
    x + y
}

public func addRight(): Int64 {
    add(Value(1), Value(2)).n
}
