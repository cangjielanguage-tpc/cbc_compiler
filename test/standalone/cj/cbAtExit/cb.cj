import std.env.*
import std.collection.*

func register(value: Int64) {
    atExit { println(value) }
}

main() {
    atExit {
        println("Hello CJC")
    }
    register(1)
    register(2)
    let callback = { => println("last") }
    let registerCallback = atExit
    registerCallback(callback)
    println("main")
    return 0
}
