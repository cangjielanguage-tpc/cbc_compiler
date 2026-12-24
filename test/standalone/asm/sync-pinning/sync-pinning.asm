;strict
@main_type "default"
@aot_deps "aot:cangjie-std-sync"

@aot.direct packageInitLnk = "_CGP3aotiiHv"
@aot.direct watchLnk = "_CN3aot5watchHCNat6ObjectE"
@aot.direct releasedLnk = "_CN3aot13checkReleasedHv"
@method_ref packageInit = aot@aref packageInit()Unit #packageInitLnk
@method_ref watch = aot@aref watch(std.core:Object@aref)Unit [SRET, CJN_AOT] #watchLnk
@method_ref released = aot@aref checkReleased()I64 #releasedLnk

@aot.direct mutexInitLnk = "_CNab5Mutex6<init>Hv"
@aot.direct monitorInitLnk = "_CNab7Monitor6<init>Hv"
@aot.direct queueInitLnk = "_CNab9WaitQueue6<init>Hv"
@method_ref mutexInit = std.sync:Mutex@aref init()Unit [REF_RECEIVER] #mutexInitLnk
@method_ref monitorInit = std.sync:Monitor@aref init()Unit [REF_RECEIVER] #monitorInitLnk
@method_ref queueInit = std.sync:WaitQueue@aref init()Unit [REF_RECEIVER] #queueInitLnk
@method_ref layout = default@ref layout(UAddr,I64,I64)I64
@method_ref moved = default@ref moved(std.core:Object@aref)I64
@method_ref check = default@ref check()I64

; Model the CBC field layout, including Monitor's inherited reference.
; The native payload is supplied by the engine, not by declared fields.
@type std.sync:Mutex
  @super std.core:Object@aref
@end
@type std.sync:ReentrantMutex
  @super std.core:Object@aref
  @field mutex std.sync:Mutex@ref
  @end
@end
@type std.sync:Monitor
  @super std.sync:ReentrantMutex@ref
@end
@type std.sync:WaitQueue
  @super std.core:Object@aref
@end

@type default
  ; Check DYN_TypeInfo before native constructors write into the payload.
  ; IR2 is the expected payload size, IR3 the sync and reference flags.
  @method layout(UAddr,I64,I64)I64
    @code
      @live.prim IR1, IR2, IR3
      ld.raw.32 IR4, IR1, 12 ; instanceSize
      ld.raw.u8 IR5, IR1, 9 ; flag
      andi.64 IR5, IR5, 0x39
      scc.64 NE, IR4, IR4, IR2
      scc.64 NE, IR5, IR5, IR3
      @dead IR1
      or.64 IR1, IR4, IR5
      ret.64 IR1
    @end
  @end

  @method moved(std.core:Object@aref)I64
    @saved_iregs IR11, IR12
    @code
      ; Keep IR11 as a GC root and IR12 as an untraced address snapshot.
      ; Only compare the snapshot, never dereference it after collection.
      @live.ref IR1
      mov.ref IR11, IR1
      mov.ref IR12, IR1
      @dead IR1, IR12
      @live.prim IR12
      call.direct #watch, IRZ, IR11
      @dead IR11
      @live.prim IR11
      scc.64 NE, IR1, IR11, IR12
      ret.64 IR1
    @end
  @end

  @method check()I64
    @saved_iregs IR11
    @code
      newobj std.sync:Mutex@ref
      mov.ref IR11, IR1
      @dead IR1
      call.direct #mutexInit, IR11
      call.direct #moved, IR11
      @dead IR11
      @live.prim IR1
      bcci.64 NE, IR1, 0, failed
      @dead IR1

      newobj std.sync:Monitor@ref
      mov.ref IR11, IR1
      @dead IR1
      call.direct #monitorInit, IR11
      call.direct #moved, IR11
      @dead IR11
      @live.prim IR1
      muli.64 IR1, IR1, 2
      bcci.64 NE, IR1, 0, failed
      @dead IR1

      ; exercise the generic allocation path as well as newobj
      load.type.info IR2, std.sync:WaitQueue@ref
      newobj.g IR2, std.sync:WaitQueue@ref
      mov.ref IR11, IR1
      @dead IR1, IR2
      call.direct #queueInit, IR11
      call.direct #moved, IR11
      @dead IR11
      @live.prim IR1
      muli.64 IR1, IR1, 3
      bcci.64 NE, IR1, 0, failed
      @dead IR1

      movi.64 IR1, 0
failed:
      ret.64 IR1
    @end
  @end

  @method main()I64
    @saved_iregs IR11, IR12
    @code
      call.direct #packageInit
      load.type.info IR1, std.sync:Mutex@ref
      movi.64 IR2, 160
      movi.64 IR3, 0x08
      call.direct #layout, IR1, IR2, IR3
      @dead IR2, IR3
      bcci.64 NE, IR1, 0, badLayout
      @dead IR1

      load.type.info IR2, std.sync:Monitor@ref
      ld.raw.64 IR2, IR2, 16 ; short GCTib: one reference at payload offset zero
      movi.64 IR3, 0x8000000000000001
      scc.64 NE, IR1, IR2, IR3
      @dead IR2, IR3
      bcci.64 NE, IR1, 0, badLayout
      @dead IR1
      load.type.info IR1, std.sync:Monitor@ref
      movi.64 IR2, 160
      movi.64 IR3, 0x11
      call.direct #layout, IR1, IR2, IR3
      @dead IR2, IR3
      bcci.64 NE, IR1, 0, badLayout
      @dead IR1

      load.type.info IR1, std.sync:WaitQueue@ref
      movi.64 IR2, 160
      movi.64 IR3, 0x20
      call.direct #layout, IR1, IR2, IR3
      @dead IR2, IR3
      bcci.64 NE, IR1, 0, badLayout
      @dead IR1

      load.type.info IR1, std.sync:ReentrantMutex@ref
      movi.64 IR2, 8
      movi.64 IR3, 0x01
      call.direct #layout, IR1, IR2, IR3
      @dead IR2, IR3
      bcci.64 NE, IR1, 0, badLayout
      @dead IR1

      movi.64 IR12, 0
      movi.64 IR11, 4
again:
      call.direct #check
      @live.prim IR1
      bcci.64 NE, IR1, 0, done
      @dead IR1
      ; require at least one ordinary wrapper to move across all rounds
      newobj std.sync:ReentrantMutex@ref
      call.direct #moved, IR1
      @dead IR1
      @live.prim IR1
      add.64 IR12, IR12, IR1
      @dead IR1
      call.direct #released
      @live.prim IR1
      bcci.64 NE, IR1, 0, done
      subi.64 IR11, IR11, 1
      @dead IR1
      bcci.64 NE, IR11, 0, again
      scci.64 EQ, IR1, IR12, 0
      muli.64 IR1, IR1, 5
done:
      ret.64 IR1
      @dead IR11, IR12
badLayout:
      movi.64 IR2, 4
      ret.64 IR2
    @end
  @end
@end
