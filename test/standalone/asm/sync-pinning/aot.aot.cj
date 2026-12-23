package aot

import std.collection.*
import std.ref.*
import std.runtime.*

let watched = ArrayList<WeakRef<Object>>()
var garbage = Array<Int64>()

func collect(): Unit {
    // A user-requested GC may run asynchronously even with heavy: true.
    // Wait for completion before comparing the live reference with its snapshot.
    let before = getGCCount()
    gc(heavy: true)
    for (_ in 0..200) {
        if (getGCCount() > before) {
            return
        }
        sleep(Duration.millisecond * 5)
    }
    throw Exception("GC did not complete")
}

func fillRegion(): Unit {
    // fill the current allocation region so a movable object can be evacuated
    for (_ in 0..256) {
        garbage = Array<Int64>(128, repeat: 0)
    }
}

public func watch(obj: Object): Unit {
    watched.add(WeakRef<Object>(obj, CleanupPolicy.EAGER))
    fillRegion()
    collect()
}

public func checkReleased(): Int64 {
    for (_ in 0..3) {
        collect()
        if (watched.size == 4 && watched.all({ w => w.value.isNone() })) {
            watched.clear()
            return 0
        }
    }
    return 6
}
