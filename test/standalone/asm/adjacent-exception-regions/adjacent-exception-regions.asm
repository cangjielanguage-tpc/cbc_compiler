;strict
@main_type "default"

@type default:ThrowingLambda
  @flags PUBLIC LAMBDA
  @super ()I64

  @field `$gf` I64
    @flags PUBLIC
  @end
  @field `$if` I64
    @flags PUBLIC
  @end

  @method `$g`()Box[I64]
    @flags VIRTUAL SRET HAS_OUTER_TI
    @code
      ret.64 IRZ
    @end
  @end

  @method `$i`()I64
    @flags VIRTUAL
    @code
      movi.64 IR2, 1
      movi.64 IR3, 0x8000000000000000
      csub.64 IR3, IR3, IR2
      ret.64 IR3
    @end
  @end
@end

@type default
  @method main()I64
    @code
      @exception first_region, second_region, first_handler
      @exception second_region, normal_return, second_handler

      new.closure default:ThrowingLambda@ref
first_region:
      load.type.info.obj IR2, IR1
second_region:
      ; With arguments already staged, CALL_CLOSURE is a single RT byte,
      ; so the saved cursor minus one lands exactly on the shared boundary.
      call.closure ()I64, IR1, IR2
normal_return:
      movi.64 IR4, 2
      ret.64 IR4
first_handler:
      @dead IR4
      catch IR5
      movi.64 IR4, 1
      ret.64 IR4
second_handler:
      @dead IR5
      catch IR5
      @dead IR4
      movi.64 IR4, 42
      ret.64 IR4
    @end
  @end
@end
