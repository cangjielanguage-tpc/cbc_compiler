;strict
; prototype 0: a method flagged AOT is emitted as machine code into a linked
; library, and the library's .init_array proves the loader reaches it.
@main_type "default"

@foreign_libs "aot-empty"

@type default {

  @method main()I64
    @code
      movi.64 IR1, 0x0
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