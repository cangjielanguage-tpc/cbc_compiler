class Payload {}

func isPayloadOption(value: Option<Int64>): Bool {
    value is Option<Payload>
}

main() {
    println(isPayloadOption(Some(42)))
}
