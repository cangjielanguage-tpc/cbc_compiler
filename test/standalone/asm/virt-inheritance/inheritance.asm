;strict

@main_type "default"

@aot_deps "aot:cangjie-std-core"
@aot.direct qwerty_data = "_CN3aot6qwertyHCNY_1AE"
@aot.direct packageInit = "_CGP3aotiiHv"

@type std.core:Object
  @flags PUBLIC CJN_AOT
@end

@type aot:A
  @flags CJN_AOT
  @super std.core:Object@aref
  @method foo()I64
    @flags CJN_AOT VIRTUAL
    @link "_CN3aot1A3fooHv"
  @end
  @method bar()I64
    @flags CJN_AOT VIRTUAL
    @link "_CN3aot1A3barHv"
  @end
@end

@type default:Child
  @super aot:A@aref
  @method bar()I64
    @flags VIRTUAL
    @code
      movi.64 IR1, 0x20
      ret.64 IR1
    @end
  @end
@end

@method_ref qwerty         = aot:A@aref qwerty(aot:A@aref)I64 #qwerty_data
@method_ref packageInitRef = aot@aref packageInit()Unit #packageInit

@type default
  @method main()I64
    @code
      call.direct #packageInitRef

      newobj default:Child@ref
      call.direct #qwerty, IR1
      @dead IR1
      @live.prim IR1
      ret.64 IR1
    @end
  @end
@end
