# AOT unit

The object file that accompanies a `.cbc` and carries machine code of the
unit's `AOT` methods.

It covers sections, the tables inside them, and the descriptor that ties them
together. How machine code calls a method is described separately, in
[C2Calls.md](C2Calls.md).

## Compilation unit

A Cangjie unit is compiled to a `.cbc` file. Methods carrying the `AOT` flag
have no bytecode in that file: their bodies are machine code, and they are
written to an object file whose name has the same stem:

```
foo.cbc      interpreted methods, symbolic references, the unit fingerprint
foo.o        machine code of the AOT methods, and the tables that reach it
```

Both files are written from the same in-memory file, one after the other, and
neither is usable alone. The object refers to the interpreter by one undefined
symbol, `engine_register_aot_unit`, so it is linked against `libcbcengine.so`.

The unit names itself by the **fingerprint** it declares in the `.cbc` header.
The descriptor repeats that string. The runtime matches a registered unit to the
loaded file by it, so a `.cbc` may be renamed on disk.

## Sections

| section | class | contents |
| --- | --- | --- |
| `.text` | code | `def_table`, method bodies, trampoline stubs, universal trampoline, `cbc_init` |
| `.bss` | zero | `slot_table`, `gv_table`, `type_table`, registration node |
| `.cbc_info` | read only data | descriptor and fingerprint |
| `.init_array` | absolute pointers | one entry, address of `cbc_init` |

The object has no `.data`.

### .text

Parts follow each other in this order, each aligned to 16 bytes.

```
    +------------------------------+
    |  def_table                   |
    |    [0] offs32 body 0         |
    |    [1] offs32 body 1         |
    +------------------------------+
    |  body 0                      |
    +------------------------------+
    |  body 1                      |
    +------------------------------+
    |  tramp_table                 |
    |    [0]  [1]  ...  [n]        |
    +------------------------------+
    |  universal_trampoline        |
    +------------------------------+
    |  cbc_init                    |
    +------------------------------+
```

`def_table` holds one 32 bit entry per AOT method, in the order the `.cbc`
serialises methods. Entry `i` is the offset of the body of method `i` from the
start of `def_table`, so `[0]` points at `body 0` and `[1]` at `body 1`. That is
an offset inside one section and needs no relocation. The interpreter finds a
body by method index through this table.

Bodies are appended verbatim, in the same order. A body is reached by its entry
in `def_table`, and by its address once a call site has healed.

`tramp_table` holds one stub per slot index, `TRAMP_SIZE` bytes each, which is
10 on x86_64 and 8 on aarch64. Contents are in [C2Calls.md](C2Calls.md).

`universal_trampoline` is a single local symbol that every stub jumps to. There
is one per unit and it is not shared, because it references the `slot_table` of
this unit.

`cbc_init` is described under the init array below.

### .bss

| symbol | entries | entry size | contents |
| --- | --- | --- | --- |
| `slot_table` | `funcCount` | 16 | `{ FunctionHandle* fuh; void* target; }` |
| `gv_table` | `gvCount` | 8 | global variable reference |
| `type_table` | `typeCount` | 8 | type reference |
| `cbc_link` | 1 | 16 | `{ descriptor; next; }` |

All of it is zero at load, which is exactly the empty state of every entry, so
the object carries no initialization data for these symbols.

`slot_table` is the table of call slots. Entry `s` describes one callee: the
handle the runtime created for it, and the address a call site calls. `funcCount`
is the number of distinct callees the machine code of this unit refers to.

`slot_table` must start at offset zero of `.bss`. The call site encoding bakes in
the slot offset relative to the `slot_table` symbol, and the writer subtracts
the offset of that symbol itself, which is only correct while the symbol sits at
zero.

`gv_table` and `type_table` hold global variable and type references that
machine code uses. Both are written at their real size and stay empty until
those references are numbered.

`cbc_link` is the node through which the unit enters the runtime registry.
`cbc_init` passes its address to the register function, which links the unit by
storing into `next`, so registration needs no allocation and no storage on the
runtime side.

### .cbc_info

```c
struct CbcAotDescriptor {
  int32_t  fingerprint;  // offset to the fingerprint string
  int32_t  defTable;     // offset to def_table
  int32_t  slotTable;    // offset to slot_table
  int32_t  trampTable;   // offset to tramp_table
  int32_t  gvTable;      // offset to gv_table
  int32_t  typeTable;    // offset to type_table
  uint32_t defCount;     // entries in def_table
  uint32_t funcCount;    // entries in slot_table and tramp_table
  uint32_t gvCount;      // entries in gv_table
  uint32_t typeCount;    // entries in type_table
};
```

Every field of the descriptor holds an offset relative to the start of the
descriptor, not an address. Absolute addresses would force `DT_TEXTREL` in a
position independent shared object, while a relative offset is resolved by the
linker and stays valid wherever the image is loaded.

The offsets are emitted as `R_X86_64_PC32` on x86_64 and `R_AARCH64_PREL32` on
aarch64. Both are signed, so a table may sit before or after the descriptor in
the linked image. That is why the fields are `int32_t`.

The section is read only and needs no adjustment at load time.

### .init_array

One entry, an absolute pointer to `cbc_init`. The loader walks the array and
calls what the entry points at.

`cbc_init` passes the descriptor and the registration node to
`engine_register_aot_unit` and returns. That function publishes the unit in the
registry and does nothing else: bodies cannot run yet, and the slots are still
zero. They are filled later, one call site at a time, when a method is prepared
for its first call. See [C2Calls.md](C2Calls.md).

## Unit map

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
        LN["cbc_link"]
    end

    subgraph info[cbc_info section, read only]
        DS["descriptor"]
        FP["fingerprint"]
    end

    IA["init_array"]

    IA -->|"absolute pointer"| CI
    CI -->|"descriptor, link node"| REG["engine_register_aot_unit"]
    REG -->|"publishes"| LN
    DS -->|"defTable"| DT
    DS -->|"slotTable"| ST
    DS -->|"trampTable"| TT
    DS -->|"gvTable"| GV
    DS -->|"typeTable"| TY
    DS -->|"fingerprint"| FP
    DT -->|"body offsets"| B0
    DT -->|"body offsets"| B1
    LN -->|"descriptor pointer"| DS
    TT -->|"stub jumps"| UT
    UT -->|"reads fuh"| ST
    B0 -->|"call slot"| ST
    B1 -->|"call slot"| ST
```

## Tables and indexes

Each table has its own index space, and each index identifies one entity.

| index | table | entry | entity |
| --- | --- | --- | --- |
| method index | `def_table` | 32 bit body offset | AOT method of this unit, counted in `.cbc` method definition order |
| slot index `s` | `slot_table`, `tramp_table` | 16 byte pair, stub | callee of this unit, counted in order of first use |
| global variable index | `gv_table` | pointer | global variable referenced from machine code |
| type index | `type_table` | pointer | type referenced from machine code |

A native index is minted the first time a reference is used, walking AOT methods
in definition order and fixups in position order. It is independent of the
`.cbc` reference pools: those keep their own numbering and are unchanged.

The tables hold every entry the bodies of the unit refer to, and nothing else.
Each entry corresponds to an entity of the `.cbc`, which is what fills it:

| table | CBC entity that fills the entry |
| --- | --- |
| `slot_table` | method reference, that is the method to call and its fuh |
| `gv_table` | field reference of the global variable |
| `type_table` | type term, either a pointer to the type info or the term itself |

Every AOT method has a record in the `.cbc` that lists the slots its body needs
and the CBC entities through which those slots have to be filled. That record is
the `(cbc reference, native index)` list above, one list per table, in the
metadata of the method, and it is what the runtime walks when it prepares the
method.

## Symbols

| symbol | binding | defined in | meaning |
| --- | --- | --- | --- |
| `text` | local | `.text` | section anchor |
| `def_table` | local | `.text` | body offsets |
| `tramp_table` | local | `.text` | stubs |
| `cbc_init` | local | `.text` | init array target |
| `slot_table` | local | `.bss` | call slots |
| `gv_table` | local | `.bss` | global variable references |
| `type_table` | local | `.bss` | type references |
| `cbc_link` | local | `.bss` | registration node |
| `cbc_desc` | local | `.cbc_info` | descriptor |
| `engine_register_aot_unit` | undefined | not defined | register function |

Every symbol the object defines is local, so two units never collide in a
program that links many of them. The only name the object needs from outside is
the register function.

## Relocations

The descriptor holds offsets relative to its own start, and `def_table` holds
offsets relative to its own start, so the linker resolves them and nothing is
adjusted at load time. Slot references inside `.text` are offsets relative to
`slot_table` and are resolved the same way.

The only absolute address in the object is the `.init_array` entry, which the
loader adjusts because it points at code. That is the whole load time cost of
the unit.

## Function ABI

A body follows the C ABI of the platform:

- up to four arguments, in `rdi`, `rsi`, `rdx`, `rcx` on x86_64 and `x0` to `x3`
  on aarch64, floating point in `xmm0` to `xmm3` and `d0` to `d3`;
- return value in `rax` or `xmm0`, `x0` or `d0`;
- no structure return and no hidden argument;
- callee saved registers are preserved, which the prologue and epilogue do;
- the volatile set is free to clobber, which the call scheme relies on.

Beyond the slot encoding a body assumes nothing about the tables.

## Linking

The object is linked into a shared object that the Cangjie loader then loads:

```
clang -shared -fPIC -o libfoo.so foo.o -L$SDK/tools/lib -lcbcengine
```

The dependency on `libcbcengine.so` is recorded in `DT_NEEDED` and the
interpreter is found through the normal search path. The object carries no
rpath.

Loading that shared object runs `cbc_init`, which registers the unit. From then
on an interpreted caller reaches an AOT method through `c2call`, and a call
between AOT methods reaches it through `slot_table`.
