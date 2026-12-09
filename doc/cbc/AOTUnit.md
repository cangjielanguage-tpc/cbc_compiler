# The AOT unit

The object file that accompanies a `.cbc` and carries the machine code of the
unit's `AOT` methods.

This document describes the layout we want. It covers sections, their contents,
the tables inside them, and the descriptor that ties them together. How a call
from one of these methods reaches another method is described separately, in
[C2Calls.md](C2Calls.md).

## What a unit is

A Cangjie unit is compiled to a `.cbc` file. Methods carrying the `AOT` flag
have no bytecode in that file: their bodies are machine code, and they are
written to an object file whose name has the same stem:

```
foo.cbc      interpreted methods, symbolic references, the descriptor's name
foo.o        machine code of the AOT methods, and the tables that reach it
```

Both files are written from the same in-memory file, one after the other, and
neither is usable alone. The object references the interpreter by one undefined
symbol, `engine_register_aot_unit`, so it has to be linked against
`libcbcengine.so`.

The unit names itself by the **fingerprint** it declares in the `.cbc` header.
The descriptor repeats it. The runtime matches a registered unit to the loaded
file by that string, so a `.cbc` can be renamed on disk without breaking
anything.

## Sections

| section | class | contents |
| --- | --- | --- |
| `.text` | code | `def_table`, method bodies, trampoline stubs, the universal trampoline, `cbc_init` |
| `.bss` | zero | `slot_table`, `gv_table`, `type_table`, the registration node |
| `.cbc_info` | read only data | the descriptor, then the fingerprint |
| `.init_array` | absolute pointers | one entry, the address of `cbc_init` |

Nothing is written to `.data`, and the object has no writable data section, so
loading it creates no copy on write pages.

## `.text`

Laid out in this order, every part aligned to 16 bytes:

```
+------------------+  def_table, 4 * defCount bytes
| def_table        |
+------------------+
| body 0           |  machine code of AOT method 0
+------------------+
| body 1           |
+------------------+
| ...              |
+------------------+
| tramp_table      |  TRAMP_SIZE * funcCount bytes
|  t[0] ... t[n]   |
+------------------+
| universal_tramp  |  one, local to the unit
+------------------+
| cbc_init         |  the init_array entry
+------------------+
```

**`def_table`** holds one 32 bit entry per AOT method, in the order the `.cbc`
serialises methods. The entry is the offset of the body from the start of
`def_table`, which is an intra section difference and needs no relocation. The
interpreter uses it to find a body by method index.

**Bodies** are appended verbatim, in the same order. Each is reached by exactly
one entry of `def_table`, and by its address, once a call site has healed.

**`tramp_table`** holds one stub per slot index, 16 bytes each. See
[C2Calls.md](C2Calls.md) for their contents.

**`universal_trampoline`** is a single local symbol, referenced by every stub.
It is one per unit and not shared, because it names this unit's `slot_table`.

**`cbc_init`** is described under the init array below.

## `.bss`

Laid out in this order:

```
+------------------+  slot_table, 16 * funcCount bytes
| slot_table       |
|  s = 0           |  { FunctionHandle* fuh; void* target; }
|  s = 1           |
|  ...             |
+------------------+  gv_table, 8 * gvCount bytes
+------------------+  type_table, 8 * typeCount bytes
+------------------+  registration node, 16 bytes
```

Both tables and the node are zero at load, which is exactly their empty state,
so the object has no initialization data for them.

**`slot_table`** is the table of call slots. Entry `s` describes one callee:
the handle the runtime created for it, and the address the call site calls.
`funcCount` is the number of distinct callees the machine code of this unit
refers to, numbered by first use, in method definition order and fixup position
order. It is independent of the `.cbc` reference pools; the `.cbc` carries the
mapping between the two numberings as a list of pairs, one per table, in each
AOT method's metadata.

**`slot_table` must be the first thing in `.bss`**, at offset zero. The call
site encoding bakes the slot offset relative to the `slot_table` symbol, and
the object writer subtracts the symbol's own offset from it, which is only
correct while that symbol sits at offset zero.

**`gv_table`** and **`type_table`** are the tables of global variables and of
types referenced from machine code. They are written at their real size and are
empty in the current state of the work.

**The registration node** is a `CbcAotLink { descriptor; next; }`. `cbc_init`
passes its address to the registrar, which links the unit into the runtime's
registry by storing into `next`, so registration needs no allocation and no
storage in the runtime.

## `.cbc_info`

The descriptor, followed by the fingerprint.

```c
struct CbcAotDescriptor {
  int32_t  name;         // +0   offset to the fingerprint, inlined behind
  int32_t  defTable;     // +4   offset to def_table
  int32_t  slotTable;    // +8   offset to slot_table
  int32_t  trampTable;   // +12  offset to tramp_table
  int32_t  gvTable;      // +16  offset to gv_table
  int32_t  typeTable;    // +20  offset to type_table
  uint32_t defCount;     // +24  entries in def_table
  uint32_t funcCount;    // +28  entries in slot_table and tramp_table
  uint32_t gvCount;      // +32
  uint32_t typeCount;    // +36
};                       // 40 bytes, the fingerprint follows at +40
```

Every table field is an **offset from the start of the descriptor**, not an
address. Absolute addresses would force `DT_TEXTREL` in a position independent
shared object, while a difference between symbols is resolved by the linker and
stays constant wherever the object is loaded.

The offsets are emitted as `R_X86_64_PC32` on x86_64 and `R_AARCH64_PREL32` on
aarch64. Both are signed, so a table may sit before or after the descriptor in
the linked image; the fields are `int32_t` for that reason.

The section is read only and has no relocations at run time.

## The init array

One entry, an absolute pointer to `cbc_init`. The loader walks the array and
calls what it points at, so the entry is an address and carries a
`R_X86_64_64` or `R_AARCH64_ABS64` relocation.

`cbc_init` does two things:

1. fills `slot_table[s].target` with `tramp_table + TRAMP_SIZE * s`, for every
   `s`;
2. hands the descriptor and the registration node to
   `engine_register_aot_unit`.

It keeps the C ABI and returns without a value. It must be cheap: it runs once
per unit, at load, on the loading thread.

## How the parts relate

```mermaid
flowchart TB
    subgraph text[text section]
        DT["def_table"]
        B0["body 0"]
        B1["body 1"]
        TT["tramp_table"]
        UT["universal_trampoline"]
        CI["cbc_init"]
    end

    subgraph bss[bss section, zero filled]
        ST["slot_table"]
        GV["gv_table"]
        TY["type_table"]
        LN["registration node"]
    end

    subgraph info[cbc_info section, read only]
        DS["descriptor"]
        FP["fingerprint"]
    end

    IA["init_array"]

    IA -->|"absolute pointer"| CI
    DS -->|"defTable offset"| DT
    DS -->|"slotTable offset"| ST
    DS -->|"trampTable offset"| TT
    DS -->|"gvTable offset"| GV
    DS -->|"typeTable offset"| TY
    DS -->|"name offset"| FP
    DT -->|"32 bit offsets"| B0
    DT -->|"32 bit offsets"| B1
    CI -->|"writes every target"| ST
    CI -->|"registers, with node address"| LN
    LN -->|"descriptor pointer"| DS
    TT -->|"stub jumps"| UT
    UT -->|"reads fuh"| ST
    B0 -->|"call slot"| ST
    B1 -->|"call slot"| ST
```

## Symbols

The object defines and references these symbols:

| symbol | binding | defined in | meaning |
| --- | --- | --- | --- |
| `text` | local | `.text` | section anchor |
| `def_table` | local | `.text` | table of body offsets |
| `cbc_init` | local | `.text` | the init array target |
| `tramp_table` | local | `.text` | the stubs |
| `slot_table` | local | `.bss` | the slot table |
| `cbc_link` | local | `.bss` | the registration node |
| `cbc_desc` | local | `.cbc_info` | the descriptor |
| `engine_register_aot_unit` | undefined | not defined | the registrar |

Every symbol of the object is local, so two units never collide in a program
that links many of them. The only exported name is the registrar, which is
imported.

## Relocations

| kind | where | count |
| --- | --- | --- |
| `PC32` in `.rela.cbc_info` | the six table fields of the descriptor | 6 |
| `ABS64` in `.rela.init_array` | the single init array entry | 1 |
| `PC32` at every slot call site | the slot displacement in `.text` | per call site |
| `PC32` around `adrp` and `add` in aarch64 slots | the slot table address | per call site |

No relocation targets `.bss`, and nothing in the object needs a dynamic
relocation. Linking the object into a shared object therefore adds no run time
relocation cost.

## Linking

The object is linked into a shared object that the Cangjie loader then loads:

```
clang -shared -fPIC -o libfoo.so foo.o -L$SDK/tools/lib -lcbcengine
```

The dependency on `libcbcengine.so` is recorded in `DT_NEEDED`, and the
interpreter is found through the normal search path. The object carries no
rpath.

Loading that shared object runs `cbc_init`, which registers the unit. From then
on an interpreted caller reaches the unit's AOT methods through `c2call`, and a
call between AOT methods reaches them through the slot table.

## What machine code may assume

The ABI of a body is the C ABI of the platform:

- up to four arguments, in `rdi`, `rsi`, `rdx`, `rcx` on x86_64 and `x0` to
  `x3` on aarch64, with floating point in `xmm0` to `xmm3` and `d0` to `d3`;
- the return value in `rax` or `xmm0`, `x0` or `d0`;
- no structure return, and no hidden argument;
- no callee saved register of the callee's own: a body preserves everything the
  C ABI calls callee saved, which the prologue and epilogue do;
- `rax`, `r11`, `x9`, `x10` and the rest of the volatile set are free to
  clobber, which the call scheme relies on.

A body never assumes anything about the unit's own tables beyond the slot
encoding, because `.bss` is zero at the time the body is first reachable.

## Current state

The sections, the descriptor, the init array and the registration node are
already written this way. Two parts of the layout above are still to be built:

- `slot_table` and `tramp_table` replace the separate `func_table` and
  `fuh_table` of the current writer, and `cbc_init` gains the loop that fills
  every `target`;
- `gv_table` and `type_table` are written at their real size but are always
  empty, since nothing numbers their entries yet.

The healing described in [C2Calls.md](C2Calls.md) does not exist in the
runtime yet either.
