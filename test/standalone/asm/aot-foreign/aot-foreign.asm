;strict
; prototype 0: machine code calls a foreign function by name. Foreign calls are
; the one thing in a machine-code body the linker resolves, not the engine.
@main_type "default"

@method_ref default_nativeOnly = default@ref nativeOnly(I64)I64

@foreign_libs "aot-foreign"

@type default {

  @method main()I64
    @code
      @live.prim IR1
      movi.64 IR2, 0xfffffffffffffffb
      call.direct #default_nativeOnly, IR2
      ret.64 IR1
    @end
  @end

  @method nativeOnly(I64)I64
    @flags AOT
    @code
      call.foreign "llabs", IR1
      ret.64 IR1
    @end
  @end
@end
