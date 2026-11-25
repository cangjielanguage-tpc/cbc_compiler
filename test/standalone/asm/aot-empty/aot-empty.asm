;strict
; prototype 0: interpreted code calls a method flagged AOT, whose body lives as
; machine code in the linked library. The value proves which side ran.
@main_type "default"

@method_ref default_nativeOnly = default@ref nativeOnly()I64

@foreign_libs "aot-empty"

@type default {

  @method main()I64
    @code
      @live.prim IR1
      call.direct #default_nativeOnly
      ret.64 IR1
    @end
  @end

  @method nativeOnly()I64
    @flags AOT
    @code
      movi.64 IR1, 0x2a
      ret.64 IR1
    @end
  @end
@end
