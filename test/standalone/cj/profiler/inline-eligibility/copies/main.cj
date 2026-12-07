class Item {
    let value: Int64

    init(value: Int64) {
        this.value = value
    }
}

struct Payload {
    let number: Int64
    let item: Item

    init(number: Int64, item: Item) {
        this.number = number
        this.item = item
    }
}

class Holder {
    var payload: Payload

    init(payload: Payload) {
        this.payload = payload
    }
}

var globalPayload = Payload(0, Item(0))

func copyHeap(dst: Holder, src: Holder) {
    dst.payload = src.payload
}

func copyToGlobal(src: Holder) {
    globalPayload = src.payload
}

func copyFromGlobal(dst: Holder) {
    dst.payload = globalPayload
}

@OverflowWrapping
main(): Int64 {
    let first = Holder(Payload(1, Item(11)))
    let second = Holder(Payload(2, Item(22)))
    let direct = Holder(Payload(0, Item(0)))
    let viaGlobal = Holder(Payload(0, Item(0)))
    for (i in 0..200000) {
        let src = if ((i & 1) == 0) { first } else { second }
        copyHeap(direct, src)
        copyToGlobal(src)
        copyFromGlobal(viaGlobal)
        if (direct.payload.number != src.payload.number ||
            viaGlobal.payload.number != src.payload.number ||
            !refEq(direct.payload.item, src.payload.item) ||
            !refEq(viaGlobal.payload.item, src.payload.item)) {
            return 1
        }
    }
    println("OK")
    return 0
}
