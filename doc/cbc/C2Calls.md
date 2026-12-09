# C2 calls

How compiled machine code calls a Cangjie method, and how the same call is
reached from the interpreter.

This document describes the scheme we want. It covers every call that is not a
foreign call. Foreign calls are a plain `call` to a linker symbol and never
touch a table; see the last section.

The layout of the object file itself is in [AOTUnit.md](AOTUnit.md).

## Vocabulary

- **unit**: one `.cbc` file and the object file written beside it. The object
  holds the machine code of the unit's `AOT` methods and the tables below.
- **slot index** `s`: the number of one callee inside one unit. A call site is
  bound to `s` when the unit is written, not when it runs.
- **slot table**: the unit's table of 16 byte entries, one per `s`.
- **fuh**: a function handle. It is the interpreter's object for one method and
  is where the method's address lives.
- **c2 entry**: the assembly code that turns a C ABI call into an interpreter
  call. On master this is `engine_c2i_call`, entered through a trampoline pool.
- **c2 call**: the same thing after the rename, entered from either a
  trampoline pool or a unit's slot.

## The call site

A call from machine code loads its arguments and then calls through the slot:

```
mov_args
call [slot_table[s].target]
```

Nothing else. No register is loaded with the slot address, no index is passed,
and the callee sees the ordinary C ABI argument registers.

x86_64 uses one six byte instruction, `FF 15` plus a RIP relative displacement,
which reads the slot and calls it and clobbers no registers:

```
call qword ptr [rip + slot_table + 16 * s + 8]
```

aarch64 has no indirect call through memory, so it builds the slot address and
loads it, three instructions plus the call:

```
adrp  x16, slot_table
add   x16, x16, :lo12:slot_table
ldr   x16, [x16, #(16 * s + 8)]
blr   x16
```

`x16` is `IP0`, the intra procedure call scratch register, and `x9` below is
`IP1`. On x86_64 the scheme uses `rax` and `r11`. These registers are volatile
and carry no arguments, which is why they are free here.

The two arch specific encodings live in `AotSlotAmd64` and `AotSlotArm64`.

## A slot is a pair

```
struct Slot {
  FunctionHandle* fuh;     // +0
  void*           target;  // +8, what the call site calls
};
```

`target` is the only field the call site touches. It starts as a trampoline and
later becomes the address of the callee's body, so the call site never changes.
`fuh` is filled by the runtime the first time the slot is prepared.

The two fields sit together on purpose. The trampoline needs the handle and the
address of `target` at the same time, and one base register reaches both.

## Load time

The unit's `.init_array` entry, `cbc_init`, fills every `target` with the
address of its trampoline stub:

```
slot_table[s].target = tramp_table + TRAMP_SIZE * s   for every s
```

`slot_table` is in `.bss`, so the unit starts with zeroes and the loader writes
nothing. `tramp_table` is in `.text` and holds one stub per slot. `cbc_init`
also hands the descriptor to `engine_register_aot_unit`, as it does today.

After this step a call site is callable, and the runtime knows nothing about the
unit yet.

## The stub

`t[s]` puts its own index where the shared code expects it and jumps:

```
t[s]:
  mov  eax, s
  jmp  universal_trampoline
  nop  ...                       // padded to TRAMP_SIZE = 16
```

aarch64:

```
t[s]:
  mov  w9, #s
  b    universal_trampoline
  nop                            // padded to 16
```

The stub is a constant size on both arches, so `tramp_table + 16 * s` needs no
table of strides. Sixteen bytes is more than the ten and eight above, and the
padding is what buys the constant.

## The universal trampoline

One per unit, a local symbol in the unit's own `.text`. It is not shared with
`libcbcengine`, because it names the unit's `slot_table`.

```
universal_trampoline:            // eax = s
  lea  r11, [rip + slot_table]
  shl  rax, 4                    // 16 bytes per slot
  add  r11, rax                  // r11 = &slot_table[s]
  mov  rax, [r11]                // rax = slot_table[s].fuh, may be zero
  test rax, rax
  jz   .Lprepare
  jmp  [rax + FUNCTION_HANDLE_C2CALL_SELF_HEALING_OFFSET]

.Lprepare:                      // r11 is volatile, keep it across the call
  push r11
  mov  rdi, r11                  // the slot, which is also &slot.fuh
  call engine_prepare_fuh
  pop  r11
  mov  rax, [r11]
  jmp  [rax + FUNCTION_HANDLE_C2CALL_SELF_HEALING_OFFSET]
```

Entering `.Lprepare` means this unit has never called this callee before. The
runtime resolves it, creates the handle, stores it into `slot_table[s].fuh` and
sets the two handle fields described next. On every later call the first five
instructions are all that runs.

`engine_prepare_fuh` receives `&slot_table[s].fuh`. Because a slot is 16 bytes
and its handle is its first field, the runtime can recover both the slot index
and, from the address range, the unit that owns it.

## The two function handle fields

```
struct FunctionHandle {   // offsets from FUNCTION_HANDLE_* in asm_export.h
  void* base;             // +0
  void* c2call;           // +8   patched by preparation for AOT methods
  void* bytecode;         // +16  null for AOT methods
  void* selfHealing;      // +24  new
};
```

`c2call` already exists. It is what a direct call from the interpreter jumps to.
For an interpreted method it stays the c2 entry. For an AOT method preparation
writes the body address into it, so interpreted callers reach machine code with
no extra step and no second field.

`selfHealing` is new and exists only for calls that come from a unit's slot. It
holds one of two things:

| state | `selfHealing` holds |
| --- | --- |
| just created | the c2 entry |
| interpreted method, prepared | the c2 entry, unchanged |
| AOT method, prepared | `self_healing_wrapper` |

## Preparing

`engine_prepare_fuh` replaces `engine_prepare_bytecode`. It keeps the same job
and changes two things: it takes the address of the handle rather than the
handle, and it returns nothing.

```
void engine_prepare_fuh(FunctionHandle** fuh);
```

Taking the address is what makes the slot form work. Resolution failures already
produce a substitute handle rather than a return code, and with the address the
runtime can write the substitute into the same place the caller reads from.
That place is a slot table entry for machine code calls, and the interpreter
frame for interpreter calls.

The three outcomes:

- **interpreted method**: `bytecode` is filled in, `c2call` and `selfHealing`
  are left as they are, and the caller proceeds into the interpreter.
- **AOT method**: `c2call` is set to the body address and `selfHealing` is set
  to `self_healing_wrapper`. The caller jumps.
- **failure**: the substitute handle is written through the double pointer, the
  way resolution already reports errors, and the caller jumps through it.

## Self healing

After the first call to an AOT method, `slot_table[s].fuh` points at the handle
and `selfHealing` is `self_healing_wrapper`, which runs once per call site and
then removes itself:

```
self_healing_wrapper:            // rax = fuh, r11 = &slot_table[s]
  mov  rax, [rax + FUNCTION_HANDLE_C2CALL_OFFSET]   // rax = body
  mov  [r11 + 8], rax            // slot_table[s].target = body
  jmp  rax
```

The store is what matters: the next call at this call site uses
`call [slot_table[s].target]` and lands in the body directly. The stub, the
universal trampoline and the handle are all skipped.

The wrapper lives in `libcbcengine` and is shared by every unit, so it costs
each unit nothing beyond the one call. It touches `rax` and `r11` only, and both
are volatile and carry no arguments, so the arguments reach the body untouched.

On aarch64 the same code uses `x9` for the handle and `x11` for the slot:

```
self_healing_wrapper:
  ldr  x10, [x9, #FUNCTION_HANDLE_C2CALL_OFFSET]
  str  x10, [x11, #8]
  br   x10
```

## First call and later calls

```mermaid
sequenceDiagram
    participant C as AOT caller
    participant S as slot target
    participant T as stub and trampoline
    participant H as fuh
    participant W as self healing wrapper
    participant B as AOT body

    C->>S: call, first time
    S->>T: target holds t[s]
    T->>H: jump selfHealing
    H->>H: prepare, c2call = body
    H->>W: selfHealing is wrapper
    W->>S: target = body
    W->>B: jmp c2call
    C->>S: call, second time
    S->>B: target holds body
```

The state of one slot:

```mermaid
stateDiagram-v2
    [*] --> Stub
    Stub --> Prepared
    Prepared --> Body
    Body --> Body
    note right of Stub: cbc_init wrote tramp_table plus 16 times s
    note right of Prepared: the runtime resolved the handle
    note right of Body: the wrapper stored the address
```

## Calls that start in the interpreter

A direct call from the interpreter already indexes a pool of trampolines and
ends in `jmp [fuh + c2call]`. That path does not change in shape. Because
preparation writes the body into `c2call`, an interpreted caller reaches AOT
code through exactly the same jump it uses for any other method, and the
`engine_aot_entry` stub and the separate body field from the earlier design are
no longer needed.

The one change is that the pool entry also hands over the address of its own
handle slot, so that a resolution failure can be written back there too:

```
engine_universal_direct_call:    // eax = trampoline index
  lea  r11, [rip + engine_universal_direct_function_handles]
  lea  r11, [r11 + rax * 8]
  mov  rax, [r11]
  jmp  [rax + FUNCTION_HANDLE_C2CALL_OFFSET]
```

## Foreign calls

A foreign call is not part of this scheme. It is a direct call to a linker
symbol, resolved when the object is linked:

```
call symbol_name
```

There is no slot, no handle, and no preparation, because there is nothing to
resolve at run time: the callee is native code in another shared object and the
linker already knows it. The object still names it as an undefined global
symbol, so `ld` records the dependency.

## Failures

Preparation can fail, for instance when the unit declares a callee that its
`.cbc` does not contain. The runtime substitutes an error handle, and because
`engine_prepare_fuh` receives the address of the place the handle is read from,
the substitute is stored there. A machine code call site therefore keeps
calling the error handle, which raises, instead of calling the stub again and
resolving again.

## Thread safety

All three writes in this scheme are single, aligned, eight byte stores:

- `slot_table[s].fuh` by preparation,
- `slot_table[s].target` by the wrapper,
- `c2call` by preparation.

Concurrent calls can therefore see either the old or the new value, and both
are correct. No two threads write different values, so no compare and swap is
needed, and no lock is taken on a call path.

## What it costs

Per slot: 16 bytes in `.bss` for the pair, 16 bytes in `.text` for the stub.
Per unit: one universal trampoline in `.text`, and the loop in `cbc_init`.

Per call: one indirect call when the target is already resolved. One additional
jump through the handle on the very first call at each call site, and the work
of preparation once per callee.
