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
it and calls it, three instructions:

```
adrp  x16, slot_table
ldr   x16, [x16, #(16 * s + 8 + :lo12:slot_table)]
blr   x16
```

The low 12 bits of `slot_table` fold into the load because that immediate is 12
bits scaled by 8, which covers a window of 32 kB. The sum above has to be below
that limit; when it is not, the address is built in two steps instead:

```
adrp  x16, slot_table
add   x16, x16, :lo12:slot_table
ldr   x16, [x16, #(16 * s + 8)]
blr   x16
```

`x16` is `IP0`, the intra procedure call scratch register. `x9` and `x11` are
mutual scratch registers used by the trampoline below.

The two encodings live in `AotSlotAmd64` and `AotSlotArm64`.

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
  mov  w9, #s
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
  shl  rax, 4                    // 16 bytes per slot
  add  r11, rax                  // r11 = &slot_table[s]
  mov  rax, [r11]                // rax = slot_table[s].fuh
  jmp  [rax + FUNCTION_HANDLE_CODE_ADDR_OFFSET]
```

It reads the handle and jumps. The handle is always there: a method runs only
after it is prepared, and preparation fills the handles of the call sites of
that method. See [Preparation](#preparation).

`r11` still holds `&slot_table[s]` at the jump. The call site healing below uses
it, and the c2 entry ignores it.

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

`c2call` is what the interpreter jumps to when it calls the method directly. For
an interpreted method it is the c2 entry; for an AOT method it is the body
address, so an interpreted caller reaches machine code with one jump.

`codeAddr` is what a slot call jumps to:

| callee | `codeAddr` |
| --- | --- |
| interpreted method | c2 entry |
| AOT method, not yet called from any slot | `self_healing_wrapper` |
| AOT method after any slot call | `self_healing_wrapper`, unchanged |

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

Two statements follow from this and hold for the whole scheme:

- if a method can run, it is prepared;
- if a method is prepared, every slot of its call sites has a non-null `fuh`.

That is why no code between the call site and the callee tests anything, and why
the universal trampoline has no slow path.

For an interpreted method preparation fills `bytecode`. For an AOT method it
writes the body address into `c2call` and `self_healing_wrapper` into
`codeAddr`.

Failure is implicit. Preparation substitutes an error handle and stores it where
the caller reads the handle, whether that is a slot or an interpreter frame. The
code around assumes that everything succeeded, continues with the substituted
handle, and raises when it enters it.

## Self healing

`self_healing_wrapper` runs once per call site and then removes itself:

```
self_healing_wrapper:            // rax = fuh, r11 = &slot_table[s]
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
handle, `x16` for the slot and `x10` for the body.

## Call sequence

```mermaid
sequenceDiagram
    participant C as AOT caller
    participant S as slot target
    participant T as stub and trampoline
    participant H as fuh
    participant W as self healing wrapper
    participant B as AOT body

    C->>S: call, first time
    S->>T: target holds tramp_table[s]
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

## Thread safety

Slot writes are single, aligned, eight byte stores:

- `slot_table[s].fuh` by preparation,
- `slot_table[s].target` by the wrapper,
- `c2call` and `codeAddr` by preparation.

Concurrent calls see either the old or the new value, and both are correct. No
two writers store different values, so no compare and swap is needed and no lock
is taken on a call path.
