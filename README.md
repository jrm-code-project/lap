# LAP — Lisp Assembly Program

LAP is a Common Lisp toolchain for x86-64. Programs are written as S-expressions and can be assembled, optimized, wrapped in COFF objects, linked into Windows PE32+ executables, and disassembled or dumped, all from a Lisp image with no external assembler or linker.

```lisp
(:data :ascii :title "LAP Assembly\0")
(:data :ascii :message "Hello from LAP, Boss! Pure Lisp-generated machine code.\0")

(:label :main)
  (sub :rsp 40)                          ; shadow space + alignment
  (xor :ecx :ecx)
  (lea :rdx (@ (+ :rip :message)))
  (lea :r8  (@ (+ :rip :title)))
  (xor :r9d :r9d)
  (call (@ (+ :rip :__iat_messageboxa)))
  (xor :ecx :ecx)
  (call (@ (+ :rip :__iat_exitprocess)))
  (add :rsp 40)
  (ret)
```

The full language (registers, `(@ ...)` memory operands, directives) is specified in [`lap-grammar.md`](lap-grammar.md).

## Requirements

- A Common Lisp implementation with ASDF and Quicklisp
- Libraries: `alexandria`, `fold`, `function`, `named-let`, `series`; `fiveam` for tests

## Loading and testing

```lisp
(asdf:load-system "lap")          ; library; everything lives in package LAP
(asdf:test-system "lap-test")     ; FiveAM suite LAP::LAP-SUITE
(fiveam:run! 'lap::memory-operands) ; run a single test
```

## Modules and entry points

All exported symbols are in package `LAP` (see `package.lisp`).

### Assembler — `lap-assembler.lisp`, `lap-assembler-core.lisp`, `lap-assembler-table.lisp`

A two-pass assembler: pass 1 iterates layout until label addresses stabilize (branches only grow, so it terminates); pass 2 emits bytes. Encoding templates are *derived from the disassembler's tables*, so the instruction set is defined in one place.

Operand classification and template definitions live in `lap-assembler-core.lisp`, separate from the probes in `lap-assembler-table.lisp`. A cross-compiler can ship the assembler with precomputed templates without bringing the disassembler to its target.

| Function | Purpose |
| --- | --- |
| `(assemble program &key origin enforce-pic externs relocatable)` | Returns a byte vector and a label alist. |
| `(assemble-to-file program pathname &key origin if-exists)` | Writes raw machine code (e.g. a flat binary); returns pathname and labels. |

```lisp
(lap:assemble '((:label :top) (inc :eax) (jmp :top)))
```

Condition: `assembly-error`. Data directives include `(:data :byte|:dword|... )`, `(:data :ascii label "text")`, `:asciz`, `:zero`, `:align`, and label differences `(:diff :b :a)` / `(:rel :x)`.

#### Macros, integer expressions, and aliases

Define reusable macros, constants, and aliases in Common Lisp, outside the quoted LAP program. Use `def` and `alias` inside the program for names local to that assembly.

```lisp
(lap:deflapconstant element-size (ash 1 2))
(lap:deflapalias :result :eax)
(lap:deflapmacro load-element (dest base index)
  `(mov ,dest (@ (+ ,base (* ,index element-size) header-size))))

(lap:assemble '((def header-size (* 2 element-size))
                (alias :array :rdi)
                (load-element :result :array :rcx)
                (ret)))
;; Equivalent to ((mov :eax (@ (+ :rdi (* :rcx 4) 8))) (ret))
```

- **Macros** receive unevaluated arguments and return one item, a list of items, `(:splice ...)`, `(:progn ...)`, or `nil` for no output. LAP recursively expands macro calls before resolving aliases.
- **Constants** use non-keyword names. `def`, `:def`, `equ`, and `:equ` are equivalent. Integer expressions work in immediates, displacements, index scales, numeric `:data` values, and `:zero` counts. For example, `(:data :word (1- (ash 1 16)))` emits `#xFF #xFF`.
- **Labels** use keywords. An uninterned symbol also names a label, unless it names a constant, so a program that generates code can use `(gensym)` instead of filling the `KEYWORD` package. In an object file, labels are found by name, so no two of them can have the same one.
- **Aliases** use symbols or keywords. `alias` and `:alias` can name a register, another alias, or an entire operand such as `(alias slot (@ (+ :rsp 8)))`. Local definitions apply across sections and do not change the global definitions.

Use `(lap:expand-lap-macros program)` to inspect the expanded items after alias substitution but before constant folding. See the [grammar](lap-grammar.md#8-assembler) for evaluation order and scope.

Use `(symbol-value name)` to read a host Lisp integer without evaluating a Lisp expression. Supply the symbol directly, without an extra quote:

```lisp
(defparameter *header-bytes* 16)
(lap:assemble '((mov :eax (@ (+ :rcx (symbol-value *header-bytes*))))))
```

**Only assemble trusted source.** `(lisp-value form)` runs host Common Lisp code with `cl:eval` wherever a constant expression is allowed. For example, `(def page-size (lisp-value (expt 2 12)))` defines `page-size` as `4096`. The result must be an integer.

### Disassembler — `lap-disassembler*.lisp`

Decodes legacy, system, VEX and EVEX (AVX-512) instructions back into LAP S-expressions.

| Function | Purpose |
| --- | --- |
| `(disassemble bytes &optional offset end)` | Returns a list of LAP items. Branch targets become `:L-<hex>` labels; undecodable bytes become `(:data :byte n)`. |
| `(map-instructions function bytes &optional offset end)` | Calls *function* on each instruction, its start, its end and its branch target (or `nil`), for callers that need addresses. |

```lisp
(lap:disassemble (coerce '(#x48 #x83 #xEC #x20 #xC3) '(vector (unsigned-byte 8))))
;; => ((sub :rsp 32) (ret))
```

Note that `LAP:DISASSEMBLE` shadows `CL:DISASSEMBLE`.

### Peephole optimizer — `lap-peephole.lisp`

| Function | Purpose |
| --- | --- |
| `(peephole program)` | Returns an equivalent program that assembles to fewer or equal bytes. Flag-changing rewrites fire only when flags are provably dead. |

```lisp
(lap:assemble (lap:peephole program))
```

### COFF object writer & sections — `lap-coff.lisp`, `lap-sections.lisp`

| Function | Purpose |
| --- | --- |
| `(assemble-to-object program pathname &key code-align)` | Assemble a program (with `:section`, `:global`, `:local`, `:type`, `:bss` directives) into an AMD64 COFF `.obj`. |
| `(emit-coff-object stream-or-pathname &key code-bytes code-align symbols relocations data-bytes)` | Low-level writer for already-assembled bytes plus symbols and relocations (`:rel32`, `:addr64`, `:addr32`). |
| `(program-coff-symbols program labels)` | Derive COFF symbols from a program and its label alist. |

### PE imports & executables — `lap-pe-imports.lisp`, `lap-pe.lisp`

| Function | Purpose |
| --- | --- |
| `(read-lap-program source)` | Read LAP items from a string, pathname or stream, with C-style string escapes (`\0`). |
| `(build-import-section imports base-rva)` | Build `.idata` bytes and IAT symbol RVAs. |
| `(assemble-pe-executable program imports pathname &key entry image-base subsystem)` | Assemble and write a PE32+ executable. `subsystem` is `:gui`, `:console` or `:efi-application`; default entry is `:main`. |

Imports are described as `(:dll "NAME.DLL" :functions (("Function" :iat-symbol) ...))`, and the program calls through the IAT symbol:

```lisp
(lap:assemble-pe-executable
 (lap:read-lap-program #p"hello.lap")
 '((:dll "USER32.DLL"   :functions (("MessageBoxA"  :__iat_messageboxa)))
   (:dll "KERNEL32.DLL" :functions (("ExitProcess" :__iat_exitprocess))))
 #p"hello.exe")
```

### Linker — `lap-linker.lisp`

Links COFF objects (from `assemble-to-object` or a C compiler) into a PE32+ executable. Supports ADDR64, ADDR32, ADDR32NB and REL32 relocations; fixed image base.

| Function | Purpose |
| --- | --- |
| `(read-coff-object pathname)` | Parse an AMD64 COFF object. |
| `(link-objects objects pathname &key imports entry image-base subsystem)` | Link objects (pathnames or parsed objects); unresolved symbols are looked up in `imports`. Returns pathname and `(symbol . rva)` alist. |

### Dumper — `lap-dump.lisp`

| Function | Purpose |
| --- | --- |
| `(dump-coff-file pathname &key stream disassemble hex-limit)` | `dumpbin`/`objdump`-style report for a COFF object or PE image: headers, sections, relocations, symbols, imports/exports, disassembled code, hex-dumped data. |

```lisp
(lap:dump-coff-file #p"hello.exe")
```

## Typical workflow

```lisp
(let ((imports '((:dll "USER32.DLL"   :functions (("MessageBoxA"  :__iat_messageboxa)))
                 (:dll "KERNEL32.DLL" :functions (("ExitProcess" :__iat_exitprocess)))))
      (program (lap:peephole (lap:read-lap-program #p"hello.lap"))))
  ;; Objects export symbols with :global; the linker's entry symbol is :main.
  (lap:assemble-to-object (cons '(:global :main) program) #p"hello.obj")
  (lap:link-objects '(#p"hello.obj") #p"hello.exe" :imports imports))
(lap:dump-coff-file #p"hello.exe")                        ; inspect the result
```

## License

MIT — see [`LICENSE`](LICENSE). Copyright (c) 2026 Joe Marshall.

## Contributions

Contributions and bugfixes are always welcome.

