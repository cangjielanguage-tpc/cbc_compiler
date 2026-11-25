;strict
; prototype 0: machine code calls back into the unit. A machine-code body has
; no bytecode, so it reaches its callees through the unit's function table.
@main_type "default"

@method_ref default_nativeOnly = default@ref nativeOnly(I64)I64
@method_ref default_double = default@ref double(I64)I64

@foreign_libs "aot-calls"

@type default {

  @method main()I64
    @code
      @live.prim IR1
      movi.64 IR2, 0x15
      call.direct #default_nativeOnly, IR2
      ret.64 IR1
    @end
  @end

  @method nativeOnly(I64)I64
    @flags AOT
    @code
      call.direct #default_double, IR1
      ret.64 IR1
    @end
  @end

  @method double(I64)I64
    @code
      @live.prim IR1
      add.64 IR1, IR1, IR1
      ret.64 IR1
    @end
  @end
@end
