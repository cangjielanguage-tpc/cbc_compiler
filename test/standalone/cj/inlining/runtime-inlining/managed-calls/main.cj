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

func checkParse(text: String, valid: Bool): (Bool, Bool) {
    let localOK = parseWithHandler(text) == (if (valid) { 43 } else { -1 })
    try {
        return (localOK, parseValue(text) == 42 && valid)
    } catch (error: IllegalArgumentException) {
        return (localOK, !valid)
    }
}

@OverflowWrapping
func runIterations(n: Int64, warmup: Bool): Unit {
    var localFailures = 0
    var escapedFailures = 0
    for (i in 0..n) {
        let valid = warmup || (i & 1) == 0
        let text = if (valid) { "41" } else { "bad" }
        let (localOK, escapedOK) = checkParse(text, valid)
        if (!localOK) {
            localFailures++
        }
        if (!escapedOK) {
            escapedFailures++
        }
    }
    let phase = if (warmup) { "warmup" } else { "main" }
    println("${phase}: local parse failures = ${localFailures}")
    println("${phase}: escaping parse failures = ${escapedFailures}")
}

main(): Int64 {
    runIterations(50000, true)
    sleep(Duration.millisecond * 50)
    runIterations(300000, false)
    return 0
}
