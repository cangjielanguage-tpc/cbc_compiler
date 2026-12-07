; X inherits abstract I.f and implements J, whose default supplies the body.
; A virtual call through I and an interface call through J both return 7.
@main_type "default"
@aot_deps "cangjie-std-core"
@type std.core:Object
  @flags CJN_AOT
@end
@type default:I
  @flags PUBLIC ABSTRACT
  @super std.core:Object@aref
  @method f()I64
    @flags VIRTUAL ABSTRACT
  @end
@end
@type default:J
  @flags PUBLIC INTERFACE
  @method f()I64
    @flags VIRTUAL
    @code
      movi.64 IR1, 7
      ret.64 IR1
    @end
  @end
@end
@type default:X
  @super default:I@ref
  @interfaces default:J@ref
@end
@method_ref f0 = default:I@ref f()I64 [REF_RECEIVER]
@method_ref f1 = default:J@ref f()I64 [REF_RECEIVER]
@type default
  @method main()I64
    @saved_iregs IR11
    @code
      newobj default:X@ref
      mov.ref IR11, IR1
      call.virt #f0, IR1
      @dead IR1
      @live.prim IR1
      bcci.64 NE, IR1, 7, fail
      @dead IR1
      mov.ref IR1, IR11
      call.interf #f1, IR1
      @dead IR1
      @live.prim IR1
      bcci.64 NE, IR1, 7, fail
      @dead IR1
      movi.64 IR1, 0
      ret.64 IR1
      @dead IR1
  fail:
      movi.64 IR1, 1
      ret.64 IR1
    @end
  @end
@end
