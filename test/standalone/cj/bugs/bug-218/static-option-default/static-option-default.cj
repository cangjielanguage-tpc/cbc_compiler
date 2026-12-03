enum MyOption<T> {
    Some(T) | None
}

interface Source<T> {
    static func get(value: T, fallback: MyOption<String>): MyOption<T>

    static func get(value: T): MyOption<T> {
        println("default")
        get(value, MyOption<String>.None)
    }
}

enum Token<T> <: Source<Token<T>> {
    Value

    public static func get(value: Token<T>, fallback: MyOption<String>): MyOption<Token<T>> {
        println("concrete")
        match (fallback) {
            case MyOption.None => MyOption.Some(value)
            case MyOption.Some(_) => MyOption.None
        }
    }
}

main() {
    match (Token<Int64>.get(Token<Int64>.Value)) {
        case MyOption.Some(Token.Value) => println("present")
        case MyOption.None => throw Exception("missing token")
    }
    0
}
