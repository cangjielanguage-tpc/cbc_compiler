# C2 calls

How machine code of an `AOT` method calls another method.

A call has three possible targets: a CBC method, another AOT method, and a
foreign function. The first two are Cangjie methods, and both are called through
a slot, because the address of a Cangjie method is only known at run time. A
foreign function is native code of another shared object, its address is known
to the linker, and it is called directly.

Only *direct* calls are covered. Virtual and interface calls need to pick a
target at run time before they can call it, and they will get their own scheme
built on the same components.

Slot indexes and their relation to the `.cbc` reference pools are in
[AOTUnit.md](AOTUnit.md).

## Call site

A call from machine code loads its arguments and then calls through the slot:

```
mov_args
call [slot_table[s].target]
```

Nothing else. No register carries the slot address, no index is passed, and the
callee sees the ordinary C ABI argument registers.

x86_64 uses one six byte instruction, `FF 15` with a RIP relative displacement,
which reads the slot and calls it without touching a register:

```
call qword ptr [rip + slot_table + 16 * s + 8]
```

aarch64 has no indirect call through memory. It builds the slot address, loads
it and calls it, four instructions:

```
adrp  x16, slot_table
add   x16, x16, :lo12:slot_table
ldr   x16, [x16, #(16 * s + 8)]
blr   x16
```

The load takes the slot offset as an unsigned immediate scaled by 8, so it
reaches 32 kB past `slot_table` and the table holds at most 2047 slots.

`x16` is `IP0`, the intra procedure call scratch register. `x9` and `x11` are
mutual scratch registers used by the trampoline below.

The two encodings live in `Fixups.FuhSlot` of `amd64` and of `arm64`.

## Slot

```c
struct Slot {
  FunctionHandle* fuh;   // handle of the callee
  void*           target;  // what the call site calls
};
```

`target` is the only field a call site touches. It holds zero until the call
site can be used, then the address of a trampoline stub, then the address of the
body once the call site has healed, so the call site itself never changes.
`fuh` and `target` are both written by the runtime before any call to that slot
can run.

The two fields sit together on purpose: the trampoline reads the handle and the
address of `target` through one base register.

## Registration

The unit is registered from its `.init_array` entry. `cbc_init` calls
`engine_register_aot_unit`, which publishes the unit in the registry. Nothing
else happens: `slot_table` is in `.bss`, so every slot starts at zero, and a
registered unit that is never called leaves it that way.

Slots are not filled for the whole unit at registration. They are filled per
call site, lazily, when the AOT method that owns the call site is prepared for
its first call. See [Preparation](#preparation).

## Stub

`tramp_table[s]` puts its own index where the shared code expects it and jumps:

```
tramp_table[s]:
  mov  eax, s
  jmp  universal_trampoline
```

On aarch64:

```
tramp_table[s]:
  movz x9, #s
  b    universal_trampoline
```

The stub is `TRAMP_SIZE` bytes, which is 10 on x86_64 and 8 on aarch64, so
`tramp_table + TRAMP_SIZE * s` needs no table of strides.

## Universal trampoline

One per unit, a local symbol in the unit's own `.text`. It is not shared with
`libcbcengine`, because it names the `slot_table` of the unit.

```
universal_trampoline:            // eax = s
  lea  r11, [rip + slot_table]
  shl  rax, 4                    // rax = 16 * s
  add  r11, rax                  // r11 = &slot_table[s]
  mov  rax, [r11]                // rax = slot_table[s].fuh
  jmp  [rax + FUNCTION_HANDLE_CODE_ADDR_OFFSET]
```

The index is scaled by a shift rather than by the scale field of `lea`, which
only encodes 1, 2, 4 and 8.

On aarch64:

```
universal_trampoline:            // x9 = s
  adrp x11, slot_table
  add  x11, x11, :lo12:slot_table
  add  x11, x11, x9, lsl #4      // x11 = &slot_table[s]
  ldr  x9, [x11]                 // x9 = slot_table[s].fuh
  ldr  x10, [x9, #FUNCTION_HANDLE_CODE_ADDR_OFFSET]
  br   x10
```

It reads the handle and jumps. The handle is always there: a method runs only
after it is prepared, and preparation fills the handles of the call sites of
that method. See [Preparation](#preparation).

`r11` still holds `&slot_table[s]` and `rax` the handle at the jump, which is
what [C2 self-healing wrapper](#c2-self-healing-wrapper) patches through; the
C2 call adapter and the body ignore both. On aarch64 the same two registers
are `x11` and `x9`.

## Function handle

```c
struct FunctionHandle {
  void* base;
  void* c2call;    // entered by a direct call from the interpreter
  void* bytecode;  // null for an AOT method
  void* codeAddr;  // entered by a call site through a slot
};
```

Offsets of these fields are the `FUNCTION_HANDLE_*` constants.

Both fields start as the C2 call adapter of the method signature, so whichever
way the method is entered, the first entry prepares it.

`c2call` is what the interpreter jumps to when it calls the method directly. For
an interpreted method it stays the C2 call adapter; for an AOT method preparation
replaces it with the body address, so an interpreted caller reaches machine code
with one jump.

`codeAddr` is what a slot call jumps to:

| callee | before preparation | after preparation |
| --- | --- | --- |
| interpreted method | C2 call adapter | unchanged |
| AOT method | C2 call adapter | `c2call_self_healing` |

## C2 call adapter

One adapter per signature, generated by the runtime. It prepares the method on
its slow path, which is the only trigger of preparation:

```
c2_call_adapter:                 // rax = fuh, arguments in the argument registers
  push  rbp
  mov   rbp, rsp                 // room for the argument registers, the handle stays in it
  mov   rdi, [rax + FUNCTION_HANDLE_BYTECODE_OFFSET]
  test  rdi, rdi
  jz    .Lprepare
.Lready:
  ...                            // interpreted call, or tail jump into the AOT body
.Lprepare:
  lea   rdi, [rsp + fuh_slot]    // &fuh
  call  engine_prepare_fuh
  mov   rdi, [rsp + fuh_slot]    // the handle may have been replaced
  cmp   qword ptr [rdi + FUNCTION_HANDLE_BYTECODE_OFFSET], 0
  jne   .Lready
  mov   rax, [rdi + FUNCTION_HANDLE_C2CALL_OFFSET]
  ...                            // restore the callee saved registers and the arguments
  jmp   rax
```

`engine_prepare_fuh` takes the address of the handle rather than the handle,
because a resolution failure replaces the handle, and the replacement has to land
where the caller reads it. The adapter reloads the handle after the call and
works with whatever it finds.

An interpreted method keeps both fields and the adapter runs the bytecode it has
just prepared. An AOT method has no bytecode, so the adapter tail jumps to
`c2call`, where preparation has put the body. A substituted error handle takes
the same tail jump and raises when entered.

Preparation is entered from the adapter of the callee, never from the preparation
of a caller, so it does not recurse.

## Preparation

A method is prepared before it can run. Preparation fills what the method needs
to be entered, and for every call site of that method it fills the slot the call
site uses:

```
slot_table[s].fuh    = handle of the callee
slot_table[s].target = tramp_table + TRAMP_SIZE * s
```

This is the only place a slot is filled, and it runs right before the method
becomes callable, which is why a compile time index is enough and the unit needs
no loop over its slots. The only later write to a slot is `target`, done by the
wrapper below.

Preparation is reached from the first call that enters the method, through the
[C2 call adapter](#c2-call-adapter) that occupies `c2call` and `codeAddr` until
then.

Two statements follow from this and hold for the whole scheme:

- if a method can run, it is prepared;
- if a method is prepared, every slot of its call sites has a non-null `fuh`.

That is why no code between the call site and the callee tests anything, and why
the universal trampoline has no slow path.

For an interpreted method preparation fills `bytecode`. For an AOT method it
writes the body address into `c2call` and `c2call_self_healing` into
`codeAddr`.

Failure is implicit. Preparation substitutes an error handle and stores it where
the caller reads the handle, whether that is a slot or an interpreter frame. The
code around assumes that everything succeeded, continues with the substituted
handle, and raises when it enters it.

## C2 self-healing wrapper

Preparing an AOT method puts `c2call_self_healing` into `codeAddr`, so the next
call through a slot enters the wrapper instead of the C2 call adapter. The
wrapper runs once per call site and then removes itself:

```
c2call_self_healing:             // rax = fuh, r11 = &slot_table[s]
  mov  r10, [rax + FUNCTION_HANDLE_C2CALL_OFFSET]   // r10 = body
  mov  [r11 + 8], r10            // slot_table[s].target = body
  jmp  r10
```

The store is the point: the next call at this call site goes through
`call [slot_table[s].target]` straight into the body, and the stub, the
universal trampoline and the handle are all skipped.

The wrapper lives in `libcbcengine` and is shared by every unit. It touches
`r10` and `r11` only, and both are volatile and carry no arguments, so the
arguments reach the body untouched. On aarch64 the same code uses `x9` for the
handle, `x11` for the slot and `x10` for the body.

## Call sequence

```mermaid
sequenceDiagram
    participant C as AOT caller
    participant S as slot target
    participant T as stub and trampoline
    participant H as fuh
    participant A as C2 call adapter
    participant W as C2 self-healing wrapper
    participant B as AOT body

    C->>S: call, first time
    S->>T: target holds tramp_table[s]
    T->>H: read
    H->>A: codeAddr
    Note over A: engine_prepare_fuh fills the slots of the callee call sites
    A->>H: c2call = body, codeAddr = wrapper
    A->>B: jmp
    C->>S: call, second time
    S->>T: target still holds tramp_table[s]
    T->>H: read
    H->>W: codeAddr
    W->>S: target = body
    W->>B: jmp
    C->>S: call, later
    S->>B: target holds body
```

## Foreign calls

A foreign call is a direct call to a linker symbol, resolved when the object is
linked:

```
call symbol_name
```

There is no slot, no handle and no preparation, because there is nothing to
resolve at run time: the callee is native code in another shared object and the
linker already knows it. The object still names it as an undefined global
symbol, so `ld` records the dependency.

### Limitations

TODO: this call is not GC safe. Interpreted code reaches a foreign function
through `engine_i2n_stub`, which saves the C2N context, enters the GC safe
region, calls the callee and re-raises a pending exception afterwards. Machine
code goes straight to the symbol, so a collection during a foreign call sees no
boundary it can account for, and an exception raised by the callee is lost. A
wrapper between the call site and the callee is needed, and it should be
`engine_i2n_stub`: the stub restores the C argument registers immediately
before the callee runs and takes the callee and the thread local data in two
registers of its own, so machine code can enter it with its arguments already
in place, without an ectype and without `engine_c_abi_adapter`.

TODO: arguments are integers only, at most four, and are never passed by
value. `MachineEmitter` moves CBC registers into the C argument registers and
stops there, so a foreign function that takes a struct or an array by value
cannot be called. The interpreter has the machinery for it,
`CallStager::StageForeignStructArg` and `CallStager::StageForeignStructRet`,
and the I2N thunk carries a note to support structs passed by value.

## Thread safety

Slot writes are single, aligned, eight byte stores:

- `slot_table[s].fuh` by preparation,
- `slot_table[s].target` by the wrapper,
- `c2call` and `codeAddr` by preparation.

Concurrent calls see either the old or the new value, and both are correct. No
two writers store different values, so no compare and swap is needed and no lock
is taken on a call path.
