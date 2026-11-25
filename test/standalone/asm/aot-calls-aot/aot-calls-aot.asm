;strict
; prototype 0: one machine-code body calls another. Both live in the same unit,
; so one pass over the unit's tables wires the call.
@main_type "default"

@method_ref default_nativeOuter = default@ref nativeOuter(I64)I64
@method_ref default_nativeInner = default@ref nativeInner(I64)I64

@foreign_libs "aot-calls-aot"

@type default {

  @method main()I64
    @code
      @live.prim IR1
      movi.64 IR2, 0x15
      call.direct #default_nativeOuter, IR2
      ret.64 IR1
    @end
  @end

  @method nativeOuter(I64)I64
    @flags AOT
    @code
      call.direct #default_nativeInner, IR1
      ret.64 IR1
    @end
  @end

  @method nativeInner(I64)I64
    @flags AOT
    @code
      movi.64 IR1, 0x2a
      ret.64 IR1
    @end
  @end
@end
