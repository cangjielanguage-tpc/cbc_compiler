import std.convert.*

@OverflowWrapping
func parseValue(text: String): Int64 {
    return Int64.parse(text) + 1
}

@OverflowWrapping
func parseWithHandler(text: String): Int64 {
    try {
        return Int64.parse(text) + 2
    } catch (error: IllegalArgumentException) {
        return -1
    }
}

func checkParse(text: String, valid: Bool): Bool {
    let localResult = parseWithHandler(text)
    if (localResult != (if (valid) { 43 } else { -1 })) {
        return false
    }
    try {
        return parseValue(text) == 42 && valid
    } catch (error: IllegalArgumentException) {
        return !valid
    }
}

@OverflowWrapping
main(): Int64 {
    for (i in 0..300000) {
        let valid = i < 20000 || (i & 1) == 0
        let text = if (valid) { "41" } else { "bad" }
        if (!checkParse(text, valid)) {
            return 1
        }
    }
    println("OK")
    return 0
}
