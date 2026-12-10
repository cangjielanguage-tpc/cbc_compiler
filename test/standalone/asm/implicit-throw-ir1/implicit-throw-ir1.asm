;strict
@main_type "default"

@type default
  @method main()I64
    @code
      @exception checked_sub, normal_return, handler
      ; Keep a value live in IR1 across checked subtraction in IR3.
      movi.64 IR1, 42
      movi.64 IR2, 1
      movi.64 IR3, 0x8000000000000000
checked_sub:
      csub.64 IR3, IR3, IR2
normal_return:
      movi.64 IR4, 2
      ret.64 IR4
handler:
      @dead IR2, IR4
      catch IR5
      movi.64 IR2, 42
      bcc.64 EQ, IR1, IR2, ir1_preserved
      movi.64 IR4, 1
      ret.64 IR4
ir1_preserved:
      ret.64 IRZ
    @end
  @end
@end
