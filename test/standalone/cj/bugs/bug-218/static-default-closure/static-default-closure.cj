interface Source<T> {
    static func emit(): Unit

    static func run() {
        func inner() {
            emit()
        }
        inner()
    }
}

struct Token {
    public static func emit() { println("closure") }
}

extend Token <: Source<Bool> {}

main() {
    Token.run()
    0
}
