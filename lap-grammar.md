# LAP (Lisp Assembly Program) Grammar & AST Specification (x86-64)
**Version:** 1.0  
**Target Architecture:** x86-64  
**Notation:** Extended Backus-Naur Form (EBNF) with S-expression semantics.

---

## 1. Lexical Conventions & Primitives

All symbols and keywords are case-insensitive. By convention, keywords (prefixed with `:`) are used for registers, size qualifiers, and directives.

```ebnf
digit             = "0" | "1" | ... | "9" ;
hex_digit         = digit | "a" | ... | "f" | "A" | ... | "F" ;
integer           = [ "+" | "-" ] , digit , { digit } ;
hex_integer       = "#x" , hex_digit , { hex_digit } ;
integer_literal   = integer | hex_integer ;

symbol_char       = "A"..."Z" | "a"..."z" | "0"..."9" | "-" | "_" | "?" | "!" | "$" ;
label_symbol      = ":" , symbol_char , { symbol_char }   (* or an uninterned symbol that names no constant *) ;

constant_name     = symbol_char , { symbol_char } ;  (* non-keyword symbol *)
constant_form     = integer_literal | constant_name | lisp_value | symbol_value
                  | "(" , constant_operator , { constant_form } , ")" ;
symbol_value      = "(" , ( "SYMBOL-VALUE" | ":SYMBOL-VALUE" ) , host_symbol , ")" ;
host_symbol       = ? any Common Lisp symbol, including *name* and +name+ ? ;
lisp_value        = "(" , ( "LISP-VALUE" | ":LISP-VALUE" | ":EVAL" ) , form , ")" ;
constant_operator = "+" | "-" | "*" | "/" | "FLOOR" | "CEILING" | "ROUND"
                  | "TRUNCATE" | "MOD" | "REM" | "1+" | "1-" | "ASH"
                  | "LOGAND" | "LOGIOR" | "LOGXOR" | "LOGNOT" ;
scale_factor      = constant_form ;  (* must evaluate to 1, 2, 4 or 8 *)
```

Constant expressions use the Common Lisp arity and primary result of each listed operator. Every intermediate result must be an integer: `(/ 8 2)` is valid, but `(/ 7 2)` is not. Use `(floor 7 2)` for a quotient of `3`. Registers, segment registers, and labels are not constants.

`(symbol-value name)` reads the current dynamic or global binding of a single unquoted host symbol via `cl:symbol-value`. It does not evaluate the argument, substitute LAP aliases, or look up LAP constants or lexical variables. For example, `(+ (symbol-value *base-offset*) 16)` adds 16 to the host variable's value. Malformed references, unbound symbols, and non-integer values signal `assembly-error`.

**Trusted source only:** `(lisp-value form)` runs arbitrary host code via `cl:eval` in the current dynamic environment and a null lexical environment. LAP does not substitute aliases inside `form`. The wrapper requires exactly one form whose primary result is an integer; otherwise LAP signals `assembly-error`. For example, `(+ 1 (lisp-value (expt 2 8)))` evaluates to `257`. Layout can revisit expressions, so use a `def` to share a computed value across layout passes.

---

## 2. Register Table & Intrinsic Widths

Every hardware register is a self-evaluating keyword with an intrinsic width attribute:

| Width Keyword | Bit Width | Valid Register Keywords |
| :--- | :--- | :--- |
| `:QWORD` | 64 | `:RAX`, `:RCX`, `:RDX`, `:RBX`, `:RSP`, `:RBP`, `:RSI`, `:RDI`, `:R8`, `:R9`, `:R10`, `:R11`, `:R12`, `:R13`, `:R14`, `:R15`, `:RIP` |
| `:DWORD` | 32 | `:EAX`, `:ECX`, `:EDX`, `:EBX`, `:ESP`, `:EBP`, `:ESI`, `:EDI`, `:R8D`, `:R9D`, `:R10D`, `:R11D`, `:R12D`, `:R13D`, `:R14D`, `:R15D` |
| `:WORD` | 16 | `:AX`, `:CX`, `:DX`, `:BX`, `:SP`, `:BP`, `:SI`, `:DI`, `:R8W`, `:R9W`, `:R10W`, `:R11W`, `:R12W`, `:R13W`, `:R14W`, `:R15W` |
| `:BYTE` | 8 | `:AL`, `:CL`, `:DL`, `:BL`, `:SPL`, `:BPL`, `:SIL`, `:DIL`, `:R8B`, `:R9B`, `:R10B`, `:R11B`, `:R12B`, `:R13B`, `:R14B`, `:R15B`, `:AH`, `:CH`, `:DH`, `:BH` |
| `:XMMWORD` | 128 | `:XMM0` ... `:XMM15` |
| `:YMMWORD` | 256 | `:YMM0` ... `:YMM31` (`:YMM16`-`:YMM31` need EVEX) |
| `:ZMMWORD` | 512 | `:ZMM0` ... `:ZMM31` (EVEX only) |
| `:MASK` | 64 | `:K0` ... `:K7` (AVX-512 opmask registers) |
| `:MMWORD` | 64 | `:MM0` ... `:MM7` (MMX) |

Segment registers (`:ES :CS :SS :DS :FS :GS`) appear as the first element of a segment-qualified memory operand, and `:FS`/`:GS` as the operand of `PUSH`/`POP`. Control registers `:CR0`-`:CR15`, debug registers `:DR0`-`:DR15` and AMX tiles `:TMM0`-`:TMM7` appear in `MOV` and the AMX instructions.

`:AH`, `:CH`, `:DH`, `:BH` are the legacy high-byte registers (encodings 4-7); they are only encodable when the instruction has no REX prefix, where those encodings otherwise denote `:SPL`, `:BPL`, `:SIL`, `:DIL`.

```ebnf
register = reg_qword | reg_dword | reg_word | reg_byte ;
```

---

## 3. Effective Memory Addressing (`@` Operator)

Memory references are explicitly marked by the `@` list operator. The interior expression denotes an address computation corresponding to standard x86-64 base + (index * scale) + displacement addressing modes.

```ebnf
memory_operand = "(" , "@" , [ segment_register ] , address_expression , ")" ;

segment_register = ":ES" | ":CS" | ":SS" | ":DS" | ":FS" | ":GS" ;  (* e.g. (@ :FS (+ 0 40)) *)

address_expression = address_term ;

add_expression = "(" , "+" , address_term , address_term , { address_term } , ")" ;
sub_expression = "(" , "-" , address_term , address_term , { address_term } , ")" ;

address_term =
      register
    | constant_form
    | label_symbol
    | scaled_index
    | add_expression
    | sub_expression ;

scaled_index =
      "(" , "*" , register , scale_factor , ")"
    | "(" , "*" , scale_factor , register , ")" ;
```

### Addressing Mode Semantics & Canonicalization:
A conforming disassembler/assembler folds and canonicalizes the contents of an `(@ ...)` form into:
$$\text{Effective Address} = \text{Base} + (\text{Index} \times \text{Scale}) + \text{Displacement}$$

1. **Base:** At most one 64-bit base register (or `:RIP` for PC-relative addressing).
2. **Index:** At most one 64-bit index register (excluding `:RSP`), or, for VSIB gathers and scatters, one `:XMM`/`:YMM`/`:ZMM` vector register.
3. **Scale:** One of `{1, 2, 4, 8}`. Defaults to `1` if omitted.
4. **Displacement:** Signed integer sum of all constants and symbolic label offsets. Negative displacements from `(- ...)` expressions subtract from the displacement accumulator.

#### Canonical Examples:
- `(@ :RAX)` -> `[RAX]`
- `(@ (+ :RSP 8))` -> `[RSP + 8]`
- `(@ (- :RSP 16))` -> `[RSP - 16]`
- `(@ (+ :RBP (* :RAX 8) 32))` -> `[RBP + RAX*8 + 32]`
- `(@ (+ :RBX (* :RCX (ASH 1 2)) (- (* 1024 1024) 1)))` -> `[RBX + RCX*4 + 1048575]`
- `(@ (+ :RIP :LABEL))` -> `[RIP + LABEL]` (RIP-relative)

---

## 4. Operands & Sizes

```ebnf
size_specifier = ":BYTE" | ":WORD" | ":DWORD" | ":QWORD" ;

immediate = constant_form | "(" , ":OFFSET" , label_symbol , ")" ;

operand = register | memory_operand | immediate | label_symbol ;
```

---

## 5. Instruction Forms & Directives

```ebnf
program_item = instruction | label_definition | directive | macro_call ;

macro_call = "(" , macro_name , { form } , ")" ;
macro_name = symbol ;  (* registered by DEFLAPMACRO *)
form = atom | "(" , { form } , ")" ;  (* Common Lisp S-expression *)

label_definition =
      label_symbol
    | "(" , ":LABEL" , label_symbol , ")" ;

directive =
      "(" , ":ALIGN" , integer , ")"
    | "(" , ":GLOBAL" , label_symbol , ")"
    | "(" , ":DATA" , size_specifier , { data_value } , ")"
    | "(" , ":DATA" , ":ZERO" , constant_form , ")"
    | constant_definition
    | alias_definition ;

data_value = immediate | label_symbol | string ;  (* strings only for :BYTE *)
constant_definition = "(" , ( "DEF" | ":DEF" | "EQU" | ":EQU" ) ,
                      constant_name , constant_form , ")" ;
alias_definition = "(" , ( "ALIAS" | ":ALIAS" ) , symbol , form , ")" ;
symbol = constant_name | label_symbol ;  (* includes keywords *)

instruction =
      nullary_instruction
    | unary_instruction
    | binary_instruction
    | ternary_instruction
    | vector_instruction
    | vector_nullary
    | string_instruction
    | repeated_string
    | extension_instruction ;

nullary_instruction = "(" , opcode , ")" ;
unary_instruction   = "(" , opcode , [ size_specifier ] , operand , ")" ;
binary_instruction  = "(" , opcode , [ size_specifier ] , operand , operand , ")" ;

(* Three-operand IMUL: destination, source (register or memory), immediate. *)
ternary_instruction = "(" , "IMUL" , [ size_specifier ] , register , operand , immediate , ")" ;

(* SSE/AVX: two to four operands.  Operands are vector registers, general
   registers, memory operands or immediates.  Memory operand widths are implied by
   the opcode and never carry a size_specifier, except as noted in section 6. *)
vector_instruction  = "(" , vector_opcode , operand , operand , { operand } , ")" ;
vector_nullary      = "(" , ( "VZEROUPPER" | "VZEROALL" ) , ")" ;

(* String instructions take only a size, and may be wrapped in a repeat prefix. *)
string_opcode       = "MOVS" | "CMPS" | "STOS" | "LODS" | "SCAS" ;
string_instruction  = "(" , string_opcode , size_specifier , ")" ;
repeated_string     = "(" , ( "REP" | "REPE" | "REPNE" ) , string_instruction , ")" ;

(* LOCK wraps one instruction that has a memory operand and a lockable opcode
   (ADD OR ADC SBB AND SUB XOR INC DEC NOT NEG XCHG XADD CMPXCHG BTS BTR BTC). *)
locked_instruction  = "(" , "LOCK" , instruction , ")" ;

(* EVEX (AVX-512) instructions are vector_instructions that may end with one
   decoration list.  :MASK names the opmask register, :ZERO is zeroing-masking,
   :BROADCAST gives the element size broadcast from a memory operand, :ROUNDING is
   one of :RN :RD :RU :RZ (embedded rounding, which also forces the full vector
   length), and :SAE marks suppress-all-exceptions on instructions that only
   take SAE.  Opmask instructions (KMOVW, KANDW, ...) take :K registers. *)
evex_decoration     = "(" , ":EVEX" , { ":MASK" , mask_register | ":ZERO" , "T"
                                       | ":BROADCAST" , ( ":WORD" | ":DWORD" | ":QWORD" )
                                       | ":ROUNDING" , rounding_mode | ":SAE" , "T" } , ")" ;
mask_register       = ":K1" | ":K2" | ":K3" | ":K4" | ":K5" | ":K6" | ":K7" ;
rounding_mode       = ":RN" | ":RD" | ":RU" | ":RZ" ;

(* VSIB gathers and scatters.  The memory operand's index is a vector register
   (:XMM/:YMM/:ZMM) whose width follows the index size.  VEX gathers (VPGATHER*,
   VGATHER*) are (opcode destination memory mask_vector); EVEX gathers take their
   opmask in the evex_decoration instead; EVEX scatters (VPSCATTER*, VSCATTER*) are
   (opcode memory source decoration).
     (VPGATHERDD :XMM1 (@ (+ :RAX (* :XMM3 4))) :XMM2)
     (VPSCATTERQQ (@ (+ :RAX (* :ZMM3 4))) :ZMM1 (:EVEX :MASK :K1)) *)

(* General-purpose instructions: BMI1/BMI2 (ANDN BEXTR BLSI BLSMSK BLSR BZHI MULX
   PDEP PEXT RORX SARX SHLX SHRX), CRC32, MOVBE and the ADX pair ADCX/ADOX.
   CRC32 takes a size specifier for a memory source: (CRC32 :EAX :BYTE (@ :RCX)).
   The legacy blends (PBLENDVB BLENDVPS BLENDVPD) and SHA256RNDS2 list their
   implicit :XMM0 operand last: (PBLENDVB :XMM1 :XMM3 :XMM0). *)

(* Gather/scatter prefetches (VGATHERPF0/1{DPS,DPD,QPS,QPD}, VSCATTERPF0/1...)
   are (opcode memory decoration):
     (VGATHERPF0DPS (@ (+ :RAX (* :ZMM3 4))) (:EVEX :MASK :K1))
   VPBROADCASTMB2Q and VPBROADCASTMW2D are (opcode vector mask_register).
   Shadow-stack writes are (WRSSD|WRSSQ|WRUSSD|WRUSSQ memory register):
     (WRSSD (@ :RCX) :EAX)
   Narrowing conversions (VCVTPD2PS, VCVTQQ2PS, VCVTPD2DQ, ...) decode with a
   narrower destination, e.g. (VCVTPD2PS :YMM1 :ZMM3); a memory source of a
   narrowing conversion is preceded by the source width:
     (VCVTPD2PS :XMM0 :YMMWORD (@ :RAX)) *)

(* MMX/SSE conversion mixes use (CVTPI2PS xmm mm|mem) and (CVTPS2PI mm xmm|mem);
   likewise CVTPI2PD, CVTPD2PI, CVTTPS2PI and CVTTPD2PI.
   VEX and EVEX encodings are validated: a non-zero vvvv on an instruction that
   does not use it, the wrong VEX.L/EVEX.W, a register operand on a memory-only
   instruction (and vice versa), and opmask instructions under EVEX are emitted
   as data.  Verified against iced-x86: no VEX over-acceptance remains.

   System and legacy instructions: segment push/pop are (PUSH :FS) / (POP :GS);
   control and debug registers are :CR0-:CR15 and :DR0-:DR15 ((MOV :RAX :CR0));
   AMX tile registers are :TMM0-:TMM7.  Opaque-size memory operands carry no size
   specifier (SGDT SIDT LGDT LIDT FXSAVE FXSAVE64 XSAVE* XRSTOR* CLFLUSH ...), e.g.
   (SGDT (@ :RAX)).  LAR/LSL are (LAR :EAX :WORD (@ :RAX)) or (LAR :EAX :CX).
   MOVDIR64B, ENQCMD(S), INVEPT, INVVPID and INVPCID are (op :QWORD-REGISTER memory).
   EXTRQ is (EXTRQ xmm imm imm) or (EXTRQ xmm xmm); INSERTQ adds a second xmm.
   (BND instruction) wraps a direct CALL/JMP/Jcc/RET carrying the F2 prefix.
   AMX: (TDPBSSD :TMM2 :TMM1 :TMM0) (all distinct), (TILELOADD :TMM5 memory),
   (TILESTORED memory :TMM0), (LDTILECFG memory), (TILEZERO :TMM0), (TILERELEASE).
   VPERMIL2PS/PD end with the 4-bit match immediate: (VPERMIL2PS x0 x3 x1 x10 1).

   Policy: redundant 66/F2/F3 prefixes that a CPU or iced tolerates but that
   change nothing are not decoded; the whole instruction is emitted as data so
   that re-assembly stays byte-exact.

   Also decoded: Knights Mill 4FMAPS/4VNNIW, VIA PadLock (only with ModRM rm=0,
   e.g. (REP (XCRYPTECB))), PREFETCH-RESERVED (0F 0D /4-7), indirect (BND CALL/JMP ...).

   One-byte legacy forms: x87 (name size mem) or (name :ST0 :ST3) with registers
   :ST0-:ST7 and size :TWORD for 80-bit operands, e.g. (FLD :TWORD (@ :RAX)),
   (FNSTSW :AX); (IN :AL 1), (OUT :DX :EAX), (INS :BYTE), (OUTS :DWORD); (ENTER n m),
   (INT n), (RET n), (RETF), (RETFQ), (IRETD), (IRETQ), (PUSHFQ), (POPFQ), (HLT),
   (CMC), (CLC), (STC), (CLI), (STI), (CLD), (STD), (SAHF), (LAHF), (FWAIT), (XLAT);
   (MOV :EAX :DS) and (MOV :DS :EAX) segment moves; (MOVABS :AL (@ (+ 0 addr)));
   (CALLF width mem), (JMPF width mem); (XCHG :ECX :EAX); (POP :QWORD mem);
   (LOOP label), (JRCXZ label).

   Address-size prefix 67: memory operands use 32-bit bases, and RIP becomes :EIP.
   Implicit-address instructions (MOVS CMPS STOS LODS SCAS INS OUTS XLAT LOOP* MOVABS
   MASKMOVQ MASKMOVDQU) are wrapped as (ADDR32 instruction); JRCXZ becomes JECXZ.
   A 67 prefix on anything else is emitted as data.

   Policy: prefixes that are redundant or meaningless for the instruction (66/F2/F3
   on instructions that ignore them, segment prefixes without a memory operand,
   XACQUIRE/XRELEASE, BND on conditional jumps) are emitted as data so that decoding
   remains round-trip exact.  LOCK is accepted only when the memory operand is the
   destination (or for XCHG). *)

(* Zero/Sign Extension Instructions with Smart Size Ingestion *)
extension_opcode    = "MOVZX" | "MOVSX" | "MOVSXD" ;
extension_instruction =
    "(" , extension_opcode , dest_reg , [ src_size ] , src_operand , ")" ;

dest_reg            = register ;
src_size            = size_specifier ; (* Required if src_operand is memory, omitted if register *)
src_operand         = register | memory_operand ;
```

---

## 6. Size Resolution & Validation Semantics (Normative)

Every instruction operates on a resolved operand width ($W_{op} \in \{\text{:BYTE}, \text{:WORD}, \text{:DWORD}, \text{:QWORD}\}$). The disassembler must emit, and the assembler must validate, size annotations according to these exact rules:

1. **Standard Instructions (Non-Extension):**
   - **Explicit Size Present:**
     - If an explicit `size_specifier` is provided, $W_{op}$ is set to that specifier.
     - **Validation Error:** If any register operand in the instruction has an intrinsic width $W_{reg} \neq W_{op}$, raise a **Static Type Mismatch Error**.
       - *Invalid:* `(MOV :BYTE :RAX 0)` -> Error: `:RAX` is `:QWORD`, does not match `:BYTE`.
       - *Valid:* `(MOV :QWORD (@ :RSP) 0)` -> Memory destination receives 64-bit immediate 0.
   - **Explicit Size Omitted:**
     - If `size_specifier` is omitted:
       - If at least one register operand is present, $W_{op}$ is inferred from the register's intrinsic width.
       - If multiple registers are present, their widths must match; otherwise, raise a **Static Type Mismatch Error**.
       - *Valid (Inferred):* `(MOV :RAX (@ :RSP))` -> Inferred `:QWORD`.
       - *Valid (Inferred):* `(ADD :ECX 1)` -> Inferred `:DWORD`.
     - **Ambiguity Error:** If the instruction contains **no register operands** (e.g., memory-to-immediate or unary memory operations), the size cannot be inferred. Omitting the size specifier in this case is a fatal **Ambiguous Operand Size Error**.
       - *Invalid:* `(MOV (@ :RSP) 0)` -> Error: Ambiguous operand size.
       - *Invalid:* `(INC (@ :RSP))` -> Error: Ambiguous operand size.
       - *Valid:* `(MOV :QWORD (@ :RSP) 0)`
       - *Valid:* `(INC :DWORD (@ :RSP))`

2. **Shift/Rotate Count Exemption (`ROL`, `ROR`, `RCL`, `RCR`, `SHL`, `SHR`, `SAL`, `SAR`):**
   - The count operand is always 8-bit. When the count is the register `:CL`, it is **ignored** for width inference and width validation; $W_{op}$ is determined solely by the destination operand (or the explicit `size_specifier`).
   - If the destination is memory, the size specifier is required (the `:CL` count does not make the width inferable).
   - An immediate count (e.g. `1`, `5`) is unaffected.
     - *Valid:* `(SHL :RAX :CL)`, `(SHR :EDX :CL)`
     - *Valid:* `(SHL :QWORD (@ :RSP) :CL)`
     - *Invalid:* `(SHL (@ :RSP) :CL)` -> Ambiguous Operand Size Error.
     - *Invalid:* `(SHL :BYTE :RAX :CL)` -> Static Type Mismatch Error (destination `:RAX` is not `:BYTE`).

3. **Smart Extension Instructions (`MOVZX`, `MOVSX`, `MOVSXD`):**
   - **Destination Width ($W_{dst}$):** Inferred strictly from `dest_reg`.
   - **Source Register:** If `src_operand` is a register, $W_{src}$ is inferred directly from it. Providing an explicit `src_size` is an error or redundant.
     - *Valid:* `(MOVZX :RAX :AL)`
     - *Valid:* `(MOVSX :RAX :EAX)`
   - **Source Memory:** If `src_operand` is a `memory_operand`, `src_size` **must** be provided immediately before it to specify the read width.
     - *Valid:* `(MOVZX :RAX :BYTE (@ (+ :RSI 1)))`
     - *Valid:* `(MOVSX :RAX :DWORD (@ (+ :RSI 4)))`
   - **Width Invariant:** $W_{dst} > W_{src}$ must hold.

4. **Vector (SSE/AVX), String and Three-Operand IMUL Instructions:**
   - **Vector instructions** do not use width inference or matching: operand widths are determined by the opcode, so `:XMM`/`:YMM` registers may be mixed with general registers (`(CVTSI2SD :XMM0 :RAX)`, `(MOVD :XMM0 :EAX)`) and with memory operands of any width (`(ADDSD :XMM0 (@ :RAX))` reads 64 bits). No `size_specifier` is emitted. The one exception is `CVTSI2SS`/`CVTSI2SD` (and `VCVTSI2SS`/`VCVTSI2SD`) with a memory source, which must carry `:DWORD` or `:QWORD` immediately before the memory operand: `(CVTSI2SD :XMM0 :DWORD (@ :RAX))`.
   - **VEX (AVX) forms** are named with a `V` prefix. Non-destructive forms list the destination first, then the extra source, then the remaining operands: `(VADDPS :YMM0 :YMM1 :YMM2)`, `(VFMADD231PS :XMM0 :XMM1 :XMM2)`, `(VPSRLD :XMM0 :XMM1 3)`. Register class (`:XMM`/`:YMM`) follows VEX.L.
   - **`MOVD`/`MOVQ`** (66-prefixed `0F 6E`/`0F 7E`) is `MOVQ` when the general register is 64-bit.
   - **String instructions** take only a size (`:BYTE` = opcode byte even, otherwise `:WORD`/`:DWORD`/`:QWORD` from prefixes): `(MOVS :QWORD)`. A repeat prefix wraps the instruction: `(REP (MOVS :QWORD))`, `(REPE (CMPS :BYTE))`, `(REPNE (SCAS :BYTE))`. `REP` is used for `MOVS`/`STOS`/`LODS`; `REPE`/`REPNE` for `CMPS`/`SCAS`. The implicit operands (`RSI`, `RDI`, `RAX`, `RCX`) are not written.
   - **Three-operand `IMUL`** obeys rule 1: the destination register determines the width, and the (register or memory) source may omit the size. `(IMUL :EAX :ECX 5)`, `(IMUL :EAX (@ :RSP) 8)`. The immediate is sign-extended from 8 bits (`6B`) or 16/32 bits (`69`).

5. **Disassembler Emission Invariant:**
   - When emitting LAP from raw binary bytes:
     - Omit `size_specifier` if an operand register already unambiguously implies the instruction width.
     - Always emit `size_specifier` immediately after the opcode if the instruction operands are memory-only, memory-and-immediate, or if the source operand of an extension instruction is memory.

---

## 7. Canonical Disassembly Example

Given machine code for a Cheney continuation dispatch, a conforming disassembler emits:

```lisp
(:LABEL :CHENEY-DISPATCH)
  (CMP :RSP (@ (+ :RIP :STACK-LIMIT)))
  (JBE :TRIGGER-CHENEY-COPY)
  (SUB :RSP 32)
  (MOV :QWORD (@ :RSP) 0)
  (MOV (@ (+ :RSP 8)) :RDI)
  (MOVZX :RAX :BYTE (@ (+ :RSI 1)))
  (JMP (@ (+ :RDI 8)))
```

---

## 8. Assembler

`(assemble program &key origin)` takes a list of program items as defined above and returns the code as an `(unsigned-byte 8)` vector plus an alist of `(label . address)`. `(assemble-to-file program pathname &key origin if-exists)` writes the same bytes to a file and returns the pathname and the alist. Errors signal `assembly-error`.

### Source expansion and scope

`deflapmacro`, `deflapalias`, and `deflapconstant` are Common Lisp definition forms, not LAP directives. Names are looked up by symbol identity (`eq`): use the same package for a non-keyword name and its references. Program-local aliases and constants can shadow global definitions, apply across sections, and emit no bytes. They do not persist after assembly.

1. **Expand macros.** `(deflapmacro name lambda-list body...)` registers a Lisp expander that receives the unevaluated arguments of a program item. It may return one item, `nil` (no items), a list whose first element is itself a list, or `(:splice item...)` / `(:progn item...)`. LAP recursively expands the resulting items in order. Use an explicit wrapper when the first item is a bare label. Expansion precedes section splitting, so a macro can emit section directives and definitions.
2. **Substitute aliases.** `(deflapalias name target)` stores a literal target. LAP collects all local `alias` and `:alias` definitions from the expanded program before substitution, so forward references work. An alias can replace a symbol or keyword with another symbol, an integer, or a whole form. Substitution follows chains and descends into nested operands. For example, `(alias slot (@ (+ :arg0 8)))` and `(alias :arg0 :rdi)` turn `(mov :eax slot)` into `(mov :eax (@ (+ :rdi 8)))`. A circular reference encountered during substitution signals `assembly-error`. Operand and address rules apply to the substituted forms.
3. **Evaluate constants.** `(deflapconstant name expression)` evaluates a global constant when the Lisp definition runs. Local `def` and `equ` definitions are evaluated in source order, so a definition may use earlier constants. The resulting bindings are available throughout the program before layout. For example, `(def mask (1- (ash 1 16)))` makes `(and :eax mask)` equivalent to `(and :eax #xFFFF)`. Numeric data fields retain their width limits, and `:zero` requires a nonnegative count.

| Lisp helper | Result |
| --- | --- |
| `(lap-macro? symbol)` | Whether the symbol names a registered LAP macro. |
| `(lap-macroexpand-1 item &optional env)` | One expansion and a second value indicating whether a macro ran. |
| `(lap-macroexpand-item item &optional env)` | A flat list of recursively expanded items. |
| `(expand-lap-macros program &optional env)` | The expanded program with aliases substituted, before constant evaluation. |
| `(substitute-aliases form &optional alias-table)` | A form with aliases resolved using the supplied table or the active aliases. |
| `(constant-form? form)` | Whether the operators and names are recognized, without performing the arithmetic. |
| `(eval-constant form)` | The integer result, or `assembly-error` for an undefined name, unsupported form, or invalid arithmetic. |

### Layout and encoding

- Two passes: pass 1 lays the program out, iterating until label addresses are stable (branch sizes only grow, so it terminates); pass 2 emits the bytes.
- Encodings are derived from the disassembler, so every instruction the disassembler emits assembles back to an instruction that disassembles identically. The shortest matching encoding is chosen (`jmp`/`jcc` use rel8 when in range, else rel32).
- Operands without a size keyword that match several operand sizes (for example `(mov (@ :rax) 1)`) are an error; write `(mov :dword (@ :rax) 1)`.
- Labels: bare `:label` or `(:label :x)` define; `:x` as a branch operand is relative; `(:offset :x)` is an absolute immediate; `(@ :x)` is an absolute displacement; `(@ (+ :rip :x))` is RIP-relative to the label, while `(@ (+ :rip 16))` is a raw displacement.
- Directives: `(:data :byte|:word|:dword|:qword value...)` (values include integer expressions, labels, `(:offset :x)`, or strings for `:byte`), `(:data :zero count)`, `(:align n [fill])` (fill defaults to `#x90`), `(:global :x)` (no output).
- Wrappers `lock rep repe repne bnd addr32` and segment-qualified memory operands add the corresponding prefix bytes; EVEX decorations select mask, zeroing, broadcast, rounding and SAE.
- Limits: redundant-prefix encodings that the disassembler does not decode cannot be produced, and mnemonic aliases (`jz`, `jnz`, ...) are not accepted; use the names the disassembler emits.

## 9. Peephole optimizer

`(peephole program)` takes a list of LAP items and returns an equivalent, smaller or equal list. It iterates to a fixed point, so it is idempotent.

Window rules: delete `nop`, `mov r,r` (non-dword), shift/rotate by 0, `push r; pop r`, jumps to the next label, and the second of `mov a,b; mov b,a`; drop a `mov` overwritten by the next `mov`; `mov r64,imm` becomes the 32-bit form when the value fits unsigned; `cmp r,0` becomes `test r,r`.

Flag-changing rules (`mov r,0` to `xor`, `add/sub r,±1` to `inc/dec`, `add/or/xor r,0`, `and r,-1` removal) fire only when flags are provably dead, i.e. the next flag writer is reached before any reader.

Whole-program passes: jump threading through `jmp` chains, and removal of instructions after `jmp`/`ret` up to the next label.

Limits: no analysis across labels (flags are assumed live at labels, branches and the end of the program); wrapped instructions (`lock`, `rep`, ...) are left alone; 32-bit operations are never treated as identities since they zero-extend.
