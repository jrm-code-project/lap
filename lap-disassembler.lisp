;;; -*- mode: lisp; -*-

;;; x86-64 disassembler producing LAP (see lap-grammar.md).
;;;
;;; (disassemble bytes &optional offset end) => list of LAP program items.
;;; Branch targets are emitted as labels named :L-<hex offset>; a (:label ...)
;;; item is inserted wherever such a label lands on an instruction boundary
;;; inside the disassembled range.  Bytes that cannot be decoded are emitted as
;;; (:data :byte n).

(in-package "LAP")

(define-condition decode-failure (error) ())

(defun decode-fail ()
  (error 'decode-failure))

(defstruct (cursor (:constructor make-cursor (bytes position end)))
  (bytes nil :read-only t)
  (position 0)
  (end 0 :read-only t))

(defun fetch-byte! (cursor)
  (when (>= (cursor-position cursor) (cursor-end cursor))
    (decode-fail))
  (prog1 (aref (cursor-bytes cursor) (cursor-position cursor))
    (incf (cursor-position cursor))))

(defun fetch-unsigned! (cursor count)
  (let ((value 0))
    (dotimes (i count value)
      (setf value (logior value (ash (fetch-byte! cursor) (* 8 i)))))))

(defun sign-extend (value bits)
  (if (logbitp (1- bits) value)
      (- value (ash 1 bits))
      value))

(defun fetch-signed! (cursor count)
  (sign-extend (fetch-unsigned! cursor count) (* 8 count)))

(defstruct (vex (:constructor make-vex (map vvvv l pp &optional evex? z b aaa r-prime x v-prime)))
  (map 1 :read-only t)
  (vvvv 0 :read-only t)
  (l 0 :read-only t)                    ; VEX.L, or EVEX.L'L
  (pp 0 :read-only t)
  (evex? nil :read-only t)
  (z 0 :read-only t)
  (b 0 :read-only t)
  (aaa 0 :read-only t)
  (r-prime 0 :read-only t)
  (x 0 :read-only t)
  (v-prime 0 :read-only t))

;;; Per-instruction context after prefixes have been consumed.  For VEX/EVEX
;;; instructions REX is synthesized from the inverted VEX bits.
(defstruct (context (:constructor make-context (cursor rex data16? rep vex start
                                                &optional segment)))
  (cursor nil :read-only t)
  (rex nil :read-only t)                ; nil if no REX prefix
  (data16? nil :read-only t)
  (rep nil :read-only t)                ; nil, :f3 or :f2
  (vex nil :read-only t)
  (start 0 :read-only t)
  (segment nil :read-only t))           ; nil or a segment register keyword

(defun rex-bit (context bit)
  (if (and (context-rex context) (logbitp bit (context-rex context))) 1 0))

(defun rex-w (context) (rex-bit context 3))
(defun rex-r (context) (rex-bit context 2))
(defun rex-x (context) (rex-bit context 1))
(defun rex-b (context) (rex-bit context 0))

(defun operand-width (context)
  (cond ((= 1 (rex-w context)) :qword)
        ((context-data16? context) :word)
        (t :dword)))

(defun immediate-bytes (width)
  (if (eq width :word) 2 4))

(defun context-register (context width index)
  (if (and (eq width :byte) (<= 4 index 7) (not (context-rex context)))
      (nth (- index 4) *legacy-high-byte-registers*)
      (register-for width index)))

(defun label-for (offset)
  (intern (format nil "L-~X" offset) "KEYWORD"))

;;; ModRM decoding

(defun build-memory-operand (base index scale displacement)
  (let* ((terms (append (and base (list base))
                        (and index (list (if (= scale 1) index (list '* index scale))))))
         (single (and terms (null (cdr terms)) (car terms))))
    (list '@
          (cond ((and single (zerop displacement) (symbolp single)) single)
                ((and single (< displacement 0))
                 (list '- single (- displacement)))
                ((null terms) (list '+ 0 displacement))
                ((zerop displacement)
                 (if single (list '+ single 0) (cons '+ terms)))
                (t (append (list '+) terms (list displacement)))))))

(defun segmented (context memory)
  (let ((segment (context-segment context)))
    (if segment
        (list '@ segment (second memory))
        memory)))

(defun peek-mod (context)
  (let ((cursor (context-cursor context)))
    (when (>= (cursor-position cursor) (cursor-end cursor))
      (decode-fail))
    (ldb (byte 2 6) (aref (cursor-bytes cursor) (cursor-position cursor)))))

(defvar *vsib-width* nil
  "Vector register width (:xmm :ymm :zmm) of the VSIB index while decoding a gather or scatter.")

(defvar *addr32?* nil
  "True while decoding an instruction that carries the 67 address-size prefix.")

(defun evex-v-prime-extra (context)
  (let ((vex (context-vex context)))
    (if (and vex (vex-evex? vex)) (* 16 (vex-v-prime vex)) 0)))

(defun decode-modrm! (context &optional (disp8-scale 1))
  "Returns (values reg rm memory).  RM is a register number when MEMORY is nil.
DISP8-SCALE is the EVEX compressed-displacement factor."
  (let* ((cursor (context-cursor context))
         (modrm (fetch-byte! cursor))
         (mod (ldb (byte 2 6) modrm))
         (reg (+ (ldb (byte 3 3) modrm) (* 8 (rex-r context))))
         (rm (ldb (byte 3 0) modrm)))
    (when (and *vsib-width* (or (= mod 3) (/= rm 4)))
      (decode-fail))
    (cond
      ((= mod 3) (values reg (+ rm (* 8 (rex-b context))) nil))
      ((and (= mod 0) (= rm 5))
       (values reg nil
               (segmented context (list '@ (list '+ (if *addr32?* :eip :rip)
                                                 (fetch-signed! cursor 4))))))
      (t
       (let ((base nil) (index nil) (scale 1) (displacement 0) (no-base? nil)
             (address-width (if *addr32?* :dword :qword)))
         (if (= rm 4)
             (let* ((sib (fetch-byte! cursor))
                    (index-number (+ (ldb (byte 3 3) sib) (* 8 (rex-x context))))
                    (base-low (ldb (byte 3 0) sib)))
               (setf scale (ash 1 (ldb (byte 2 6) sib)))
               (if *vsib-width*
                   (setf index (register-for *vsib-width*
                                             (+ index-number (evex-v-prime-extra context))))
                   (unless (= index-number 4)
                     (setf index (register-for address-width index-number))))
               (if (and (= base-low 5) (= mod 0))
                   (setf no-base? t)
                   (setf base (register-for address-width (+ base-low (* 8 (rex-b context)))))))
             (setf base (register-for address-width (+ rm (* 8 (rex-b context))))))
         (cond ((= mod 1) (setf displacement (* disp8-scale (fetch-signed! cursor 1))))
               ((or (= mod 2) no-base?) (setf displacement (fetch-signed! cursor 4))))
         (values reg nil
                 (segmented context
                            (build-memory-operand base index scale displacement))))))))

(defun rm-operand (context width rm memory)
  (or memory (context-register context width rm)))

;;; Instruction construction

(defun emit-sized (opcode width operands &optional (determining operands))
  "Omit the size specifier when a register operand implies it."
  (if (some #'register? determining)
      (cons opcode operands)
      (list* opcode width operands)))

;;; Opcode tables

(defparameter *alu-opcodes* #(add or adc sbb and sub xor cmp))
(defparameter *shift-opcodes* #(rol ror rcl rcr shl shr shl sar))
(defparameter *condition-names* #("O" "NO" "B" "AE" "E" "NE" "BE" "A"
                                  "S" "NS" "P" "NP" "L" "GE" "LE" "G"))

(defun condition-opcode (prefix code)
  (intern (concatenate 'string prefix (aref *condition-names* code)) "LAP"))

(defun relative-branch (context opcode size)
  (let* ((cursor (context-cursor context))
         (displacement (fetch-signed! cursor size))
         (target (+ (cursor-position cursor) displacement)))
    (values (list opcode (label-for target)) target)))

(defun decode-group1 (context byte)
  (let ((width (if (= byte #x80) :byte (operand-width context))))
    (multiple-value-bind (reg rm memory) (decode-modrm! context)
      (let* ((cursor (context-cursor context))
             (immediate (if (= byte #x81)
                            (fetch-signed! cursor (immediate-bytes width))
                            (fetch-signed! cursor 1))))
        (emit-sized (aref *alu-opcodes* (logand reg 7)) width
                    (list (rm-operand context width rm memory) immediate))))))

(defun decode-shift (context byte)
  (let ((width (if (evenp byte) :byte (operand-width context))))
    (multiple-value-bind (reg rm memory) (decode-modrm! context)
      (let* ((opcode (or (aref *shift-opcodes* (logand reg 7)) (decode-fail)))
             (destination (rm-operand context width rm memory))
             (count (case byte
                      ((#xC0 #xC1) (fetch-unsigned! (context-cursor context) 1))
                      ((#xD0 #xD1) 1)
                      (t :cl))))
        (emit-sized opcode width (list destination count) (list destination))))))

(defun decode-group3 (context byte)
  (let ((width (if (= byte #xF6) :byte (operand-width context))))
    (multiple-value-bind (reg rm memory) (decode-modrm! context)
      (let ((operand (rm-operand context width rm memory))
            (sub (logand reg 7)))
        (if (< sub 2)
            (emit-sized 'test width
                        (list operand
                              (if (eq width :byte)
                                  (fetch-signed! (context-cursor context) 1)
                                  (fetch-signed! (context-cursor context)
                                                 (immediate-bytes width)))))
            (emit-sized (aref #(nil nil not neg mul imul div idiv) sub)
                        width (list operand)))))))

(defun decode-group4/5 (context byte)
  (let ((width (if (= byte #xFE) :byte (operand-width context))))
    (multiple-value-bind (reg rm memory) (decode-modrm! context)
      (let ((sub (logand reg 7)))
        (case sub
          (0 (emit-sized 'inc width (list (rm-operand context width rm memory))))
          (1 (emit-sized 'dec width (list (rm-operand context width rm memory))))
          ((2 4)
           (when (= byte #xFE) (decode-fail))
           (list (if (= sub 2) 'call 'jmp) (rm-operand context :qword rm memory)))
          ((3 5)
           (when (or (= byte #xFE) (not memory)) (decode-fail))
           (list (if (= sub 3) 'callf 'jmpf) width memory))
          (6
           (when (= byte #xFE) (decode-fail))
           (emit-sized 'push :qword (list (rm-operand context :qword rm memory))))
          (t (decode-fail)))))))

(defun decode-extension (context opcode destination-width source-width)
  (multiple-value-bind (reg rm memory) (decode-modrm! context)
    (let ((destination (context-register context destination-width reg)))
      (if memory
          (list opcode destination source-width memory)
          (list opcode destination (context-register context source-width rm))))))

(defun decode-string-instruction (context byte)
  (let* ((opcode (ecase (logandc2 byte 1)
                   (#x6C 'ins) (#x6E 'outs)
                   (#xA4 'movs) (#xA6 'cmps) (#xAA 'stos) (#xAC 'lods) (#xAE 'scas)))
         (width (cond ((evenp byte) :byte)
                      ((<= #x6C byte #x6F) (if (context-data16? context) :word :dword))
                      (t (operand-width context))))
         (instruction (list opcode width))
         (rep (context-rep context))
         (compares? (member opcode '(cmps scas))))
    (case rep
      ((nil) instruction)
      (:f3 (list (if compares? 'repe 'rep) instruction))
      (t (list 'repne instruction)))))

(defun decode-map2-gpr! (context opcode)
  "CRC32, MOVBE and ADCX/ADOX; NIL when OPCODE is not one of them."
  (let* ((rep (context-rep context))
         (width (operand-width context))
         (gpr-width (if (= 1 (rex-w context)) :qword :dword)))
    (cond
      ((and (member opcode '(#xF0 #xF1)) (eq rep :f2))
       (let ((source-width (if (= opcode #xF0)
                               :byte
                               (case width (:word :word) (:qword :qword) (t :dword)))))
         (multiple-value-bind (reg rm memory) (decode-modrm! context)
           (let ((destination (register-for gpr-width reg)))
             (if memory
                 (list 'crc32 destination source-width memory)
                 (list 'crc32 destination (context-register context source-width rm)))))))
      ((member opcode '(#xF0 #xF1))
       (when rep (decode-fail))
       (multiple-value-bind (reg rm memory) (decode-modrm! context)
         (declare (ignore rm))
         (unless memory (decode-fail))
         (let ((register (context-register context width reg)))
           (if (= opcode #xF0)
               (list 'movbe register memory)
               (list 'movbe memory register)))))
      ((and (= opcode #xF6) (null rep) (not (context-data16? context)))
       (multiple-value-bind (reg rm memory) (decode-modrm! context)
         (declare (ignore rm))
         (unless memory (decode-fail))
         (list (if (= 1 (rex-w context)) 'wrssq 'wrssd) memory (register-for gpr-width reg))))
      ((and (= opcode #xF5) (null rep) (context-data16? context))
       (multiple-value-bind (reg rm memory) (decode-modrm! context)
         (declare (ignore rm))
         (unless memory (decode-fail))
         (list (if (= 1 (rex-w context)) 'wrussq 'wrussd) memory (register-for gpr-width reg))))
      ((and (= opcode #xF6) (or (eq rep :f3) (and (null rep) (context-data16? context))))
       (multiple-value-bind (reg rm memory) (decode-modrm! context)
         (list (if (eq rep :f3) 'adox 'adcx)
               (register-for gpr-width reg)
               (or memory (register-for gpr-width rm)))))
      ((and (= opcode #xFC) (not (and (context-data16? context) rep)))
       (multiple-value-bind (reg rm memory) (decode-modrm! context)
         (declare (ignore rm))
         (unless memory (decode-fail))
         (list (cond ((eq rep :f2) 'aor)
                     ((eq rep :f3) 'axor)
                     ((context-data16? context) 'aand)
                     (t 'aadd))
               memory (register-for gpr-width reg))))
      ((and (= opcode #xF8) (or rep (context-data16? context)) (not (and rep (context-data16? context))))
       (multiple-value-bind (reg rm memory) (decode-modrm! context)
         (declare (ignore rm))
         (unless memory (decode-fail))
         (list (case rep (:f2 'enqcmd) (:f3 'enqcmds) (t 'movdir64b))
               (register-for :qword reg) memory)))
      ((and (= opcode #xF9) (null rep) (not (context-data16? context)))
       (multiple-value-bind (reg rm memory) (decode-modrm! context)
         (declare (ignore rm))
         (unless memory (decode-fail))
         (list 'movdiri memory (register-for gpr-width reg))))
      ((and (member opcode '(#x80 #x81 #x82)) (null rep) (context-data16? context))
       (multiple-value-bind (reg rm memory) (decode-modrm! context)
         (declare (ignore rm))
         (unless memory (decode-fail))
         (list (aref #(invept invvpid invpcid) (- opcode #x80)) (register-for :qword reg) memory)))
      ((and (member opcode '(#xD8 #xDC #xDD #xDE #xDF)) (eq rep :f3) (not (context-data16? context)))
       (multiple-value-bind (reg rm memory) (decode-modrm! context)
         (cond ((and (= opcode #xD8) memory (< (logand reg 7) 4))
                (list (aref #(aesencwide128kl aesdecwide128kl aesencwide256kl aesdecwide256kl)
                            (logand reg 7))
                      memory))
               ((= opcode #xD8) (decode-fail))
               ((and (= opcode #xDC) (not memory))
                (list 'loadiwkey (register-for :xmmword reg) (register-for :xmmword rm)))
               (memory
                (list (aref #(aesenc128kl aesdec128kl aesenc256kl aesdec256kl) (- opcode #xDC))
                      (register-for :xmmword reg) memory))
               (t (decode-fail)))))
      ((and (member opcode '(#xFA #xFB)) (eq rep :f3) (not (context-data16? context)))
       (multiple-value-bind (reg rm memory) (decode-modrm! context)
         (when memory (decode-fail))
         (list (if (= opcode #xFA) 'encodekey128 'encodekey256)
               (register-for :dword reg) (register-for :dword rm))))
      (t nil))))

(defun decode-two-byte (context)
  (let* ((cursor (context-cursor context))
         (byte (fetch-byte! cursor))
         (width (operand-width context)))
    (cond
      ((= byte #x38)
       (let ((opcode (fetch-byte! cursor)))
         (or (decode-map2-gpr! context opcode)
             (decode-vector-op! context 2 opcode))))
      ((= byte #x3A)
       (let ((opcode (fetch-byte! cursor)))
         (if (and (= opcode #xF0) (eq (context-rep context) :f3) (not (context-data16? context)))
             (progn (unless (= (fetch-byte! cursor) #xC0) (decode-fail))
                    (list 'hreset (fetch-unsigned! cursor 1)))
             (decode-vector-op! context 3 opcode))))
      ((and (vector-op-defined? 1 byte)
            (or (context-vex context)
                (not (or (<= #x40 byte #x4F) (<= #x90 byte #x9F) (member byte '(#x78 #x79))
                         (and (context-rep context) (member byte '(#x2B #xD6)))
                         (and (= byte #xF7) (not (context-rep context))
                              (not (context-data16? context)))))))
       (decode-vector-op! context 1 byte))
      ((decode-system-op! context byte))
      ((and (context-rep context) (not (member byte '(#xB8 #xBC #xBD))))
       (decode-fail))
      ((member byte '(#xB8 #xBC #xBD))
       (multiple-value-bind (reg rm memory) (decode-modrm! context)
         (let ((opcode (cond ((= byte #xB8) (if (eq (context-rep context) :f3) 'popcnt (decode-fail)))
                             ((eq (context-rep context) :f3) (if (= byte #xBC) 'tzcnt 'lzcnt))
                             (t (if (= byte #xBC) 'bsf 'bsr)))))
           (list opcode (context-register context width reg)
                 (rm-operand context width rm memory)))))
      ((= byte #x77)
       (when (context-data16? context) (decode-fail))
       (list 'emms))
      ((= byte #x31) (list 'rdtsc))
      ((= byte #xC3)
       (multiple-value-bind (reg rm memory) (decode-modrm! context)
         (declare (ignore rm))
         (when (or (not memory) (context-data16? context)) (decode-fail))
         (list 'movnti memory (context-register context (if (= 1 (rex-w context)) :qword :dword) reg))))
      ((member byte '(#xB0 #xB1 #xC0 #xC1))
       (let ((op-width (if (evenp byte) :byte width)))
         (multiple-value-bind (reg rm memory) (decode-modrm! context)
           (list (if (< byte #xC0) 'cmpxchg 'xadd)
                 (rm-operand context op-width rm memory)
                 (context-register context op-width reg)))))
      ((member byte '(#xA3 #xAB #xB3 #xBB))
       (multiple-value-bind (reg rm memory) (decode-modrm! context)
         (list (ecase byte (#xA3 'bt) (#xAB 'bts) (#xB3 'btr) (#xBB 'btc))
               (rm-operand context width rm memory)
               (context-register context width reg))))
      ((= byte #xBA)
       (multiple-value-bind (reg rm memory) (decode-modrm! context)
         (let ((sub (logand reg 7)))
           (when (< sub 4) (decode-fail))
           (emit-sized (aref #(bt bts btr btc) (- sub 4)) width
                       (list (rm-operand context width rm memory)
                             (fetch-unsigned! cursor 1))))))
      ((member byte '(#xA4 #xA5 #xAC #xAD))
       (multiple-value-bind (reg rm memory) (decode-modrm! context)
         (list (if (< byte #xA8) 'shld 'shrd)
               (rm-operand context width rm memory)
               (context-register context width reg)
               (if (evenp byte) (fetch-unsigned! cursor 1) :cl))))
      ((<= #xC8 byte #xCF)
       (list 'bswap (register-for (if (= 1 (rex-w context)) :qword :dword)
                                  (+ (- byte #xC8) (* 8 (rex-b context))))))
      ((= byte #x05) (list 'syscall))
      ((= byte #x0B) (list 'ud2))
      ((= byte #xA2) (list 'cpuid))
      ((<= #x40 byte #x4F)
       (multiple-value-bind (reg rm memory) (decode-modrm! context)
         (list (condition-opcode "CMOV" (- byte #x40))
               (context-register context width reg)
               (rm-operand context width rm memory))))
      ((<= #x80 byte #x8F)
       (relative-branch context (condition-opcode "J" (- byte #x80)) 4))
      ((<= #x90 byte #x9F)
       (multiple-value-bind (reg rm memory) (decode-modrm! context)
         (declare (ignore reg))
         (emit-sized (condition-opcode "SET" (- byte #x90)) :byte
                     (list (rm-operand context :byte rm memory)))))
      ((= byte #xAF)
       (multiple-value-bind (reg rm memory) (decode-modrm! context)
         (list 'imul (context-register context width reg)
               (rm-operand context width rm memory))))
      ((= byte #xB6) (decode-extension context 'movzx width :byte))
      ((= byte #xB7) (decode-extension context 'movzx width :word))
      ((= byte #xBE) (decode-extension context 'movsx width :byte))
      ((= byte #xBF) (decode-extension context 'movsx width :word))
      (t (decode-fail)))))

(defun decode-one-byte (context byte)
  "Returns (values instruction branch-target-or-nil)."
  (let ((cursor (context-cursor context))
        (width (operand-width context)))
    (flet ((modrm-pair (opcode op-width register-first?)
             (multiple-value-bind (reg rm memory) (decode-modrm! context)
               (let ((r (context-register context op-width reg))
                     (m (rm-operand context op-width rm memory)))
                 (if register-first?
                     (list opcode r m)
                     (list opcode m r))))))
      (cond
        ((and (context-rep context)
              (not (member byte '(#x0F #x90 #x6C #x6D #x6E #x6F
                                  #xA4 #xA5 #xA6 #xA7 #xAA #xAB #xAC #xAD #xAE #xAF))))
         (decode-fail))
        ;; ADD/OR/ADC/SBB/AND/SUB/XOR/CMP
        ((and (< byte #x40) (< (logand byte 7) 6))
         (let ((opcode (aref *alu-opcodes* (ash byte -3)))
               (kind (logand byte 7)))
           (case kind
             (0 (modrm-pair opcode :byte nil))
             (1 (modrm-pair opcode width nil))
             (2 (modrm-pair opcode :byte t))
             (3 (modrm-pair opcode width t))
             (4 (list opcode :al (fetch-signed! cursor 1)))
             (t (list opcode (context-register context width 0)
                      (fetch-signed! cursor (immediate-bytes width)))))))
        ((<= #x50 byte #x57)
         (list 'push (register-for :qword (+ (- byte #x50) (* 8 (rex-b context))))))
        ((<= #x58 byte #x5F)
         (list 'pop (register-for :qword (+ (- byte #x58) (* 8 (rex-b context))))))
        ((= byte #x63)
         (if (= 1 (rex-w context))
             (decode-extension context 'movsxd :qword :dword)
             (decode-extension context 'movsxd width :dword)))
        ((= byte #x68) (list 'push :qword (fetch-signed! cursor 4)))
        ((= byte #x6A) (list 'push :qword (fetch-signed! cursor 1)))
        ((member byte '(#x69 #x6B))
         (multiple-value-bind (reg rm memory) (decode-modrm! context)
           (let ((source (rm-operand context width rm memory)))
             (list 'imul (context-register context width reg) source
                   (fetch-signed! cursor (if (= byte #x69) (immediate-bytes width) 1))))))
        ((<= #x70 byte #x7F)
         (relative-branch context (condition-opcode "J" (- byte #x70)) 1))
        ((member byte '(#x80 #x81 #x83)) (decode-group1 context byte))
        ((= byte #x84) (modrm-pair 'test :byte nil))
        ((= byte #x85) (modrm-pair 'test width nil))
        ((= byte #x86) (modrm-pair 'xchg :byte nil))
        ((= byte #x87) (modrm-pair 'xchg width nil))
        ((= byte #x88) (modrm-pair 'mov :byte nil))
        ((= byte #x89) (modrm-pair 'mov width nil))
        ((= byte #x8A) (modrm-pair 'mov :byte t))
        ((= byte #x8B) (modrm-pair 'mov width t))
        ((= byte #x8D)
         (multiple-value-bind (reg rm memory) (decode-modrm! context)
           (declare (ignore rm))
           (unless memory (decode-fail))
           (list 'lea (context-register context width reg) memory)))
        ((= byte #x90)
         (cond ((= 1 (rex-b context))
                (list 'xchg (register-for width 8) (register-for width 0)))
               ((eq (context-rep context) :f3) (list 'pause))
               ((context-rep context) (decode-fail))
               (t (list 'nop))))
        ((member byte '(#x6C #x6D #x6E #x6F #xA4 #xA5 #xA6 #xA7 #xAA #xAB #xAC #xAD #xAE #xAF))
         (decode-string-instruction context byte))
        ((= byte #x98) (list (case width (:qword 'cdqe) (:word 'cbw) (t 'cwde))))
        ((= byte #x99) (list (case width (:qword 'cqo) (:word 'cwd) (t 'cdq))))
        ((= byte #xA8) (list 'test :al (fetch-signed! cursor 1)))
        ((= byte #xA9)
         (list 'test (context-register context width 0)
               (fetch-signed! cursor (immediate-bytes width))))
        ((<= #xB0 byte #xB7)
         (list 'mov (context-register context :byte (+ (- byte #xB0) (* 8 (rex-b context))))
               (fetch-signed! cursor 1)))
        ((<= #xB8 byte #xBF)
         (list 'mov
               (context-register context width (+ (- byte #xB8) (* 8 (rex-b context))))
               (fetch-signed! cursor (width-bytes width))))
        ((member byte '(#xC0 #xC1 #xD0 #xD1 #xD2 #xD3)) (decode-shift context byte))
        ((= byte #xC3) (list 'ret))
        ((= byte #xC9) (list 'leave))
        ((= byte #xCC) (list 'int3))
        ((member byte '(#xC6 #xC7))
         (let ((op-width (if (= byte #xC6) :byte width)))
           (multiple-value-bind (reg rm memory) (decode-modrm! context)
             (unless (zerop (logand reg 7)) (decode-fail))
             (emit-sized 'mov op-width
                         (list (rm-operand context op-width rm memory)
                               (fetch-signed! cursor (if (eq op-width :byte)
                                                         1
                                                         (immediate-bytes op-width))))))))
        ((= byte #xE8) (relative-branch context 'call 4))
        ((= byte #xE9) (relative-branch context 'jmp 4))
        ((= byte #xEB) (relative-branch context 'jmp 1))
        ((member byte '(#xF6 #xF7)) (decode-group3 context byte))
        ((member byte '(#xFE #xFF)) (decode-group4/5 context byte))
        ((= byte #x0F) (decode-two-byte context))
        (t (multiple-value-bind (instruction target) (decode-legacy-one-byte! context byte)
             (if instruction (values instruction target) (decode-fail))))))))

(defun contains-memory? (form &optional segment)
  (and (consp form)
       (or (and (eq (car form) '@) (or (null segment) (eq (cadr form) segment)))
           (loop for element in form thereis (contains-memory? element segment)))))

(defparameter *lockable-opcodes*
  '(add or adc sbb and sub xor inc dec not neg xchg xadd cmpxchg bts btr btc cmpxchg8b cmpxchg16b))

(defparameter *implicit-address-opcodes*
  '(movs cmps stos lods scas ins outs xlat loop loope loopne movabs
    maskmovq maskmovdqu vmaskmovdqu))

(defun apply-address-size (instruction)
  "Account for a 67 prefix: memory operands already use 32-bit registers; the
implicit-address instructions are wrapped in (ADDR32 ...)."
  (let ((core (if (member (car instruction) '(rep repe repne)) (second instruction) instruction)))
    (cond ((eq (car core) 'jrcxz) (list* 'jecxz (cdr core)))
          ((member (car core) *implicit-address-opcodes*) (list 'addr32 instruction))
          ((contains-memory? instruction) instruction)
          (t (decode-fail)))))

(defun decode-instruction! (cursor)
  "Decode one instruction at the cursor.  Returns (values instruction target)."
  (let ((start (cursor-position cursor))
        (data16? nil)
        (rep nil)
        (lock? nil)
        (addr32? nil)
        (segment nil)
        (rex nil)
        (byte (fetch-byte! cursor)))
    (loop
      (case byte
        (#x66 (setf data16? t))
        (#x67 (setf addr32? t))
        (#xF3 (setf rep :f3))
        (#xF2 (setf rep :f2))
        (#xF0 (setf lock? t))
        (#x26 (setf segment :es))
        (#x2E (setf segment :cs))
        (#x36 (setf segment :ss))
        (#x3E (setf segment :ds))
        (#x64 (setf segment :fs))
        (#x65 (setf segment :gs))
        (t (return)))
      (setf byte (fetch-byte! cursor)))
    (when (<= #x40 byte #x4F)
      (setf rex byte
            byte (fetch-byte! cursor)))
    (let ((bnd? (and (eq rep :f2)
                     (or (member byte '(#xE8 #xE9 #xC3))
                         (and (= byte #xFF)
                              (< (cursor-position cursor) (cursor-end cursor))
                              (member (ldb (byte 3 3) (aref (cursor-bytes cursor)
                                                            (cursor-position cursor)))
                                      '(2 4)))
                         (and (= byte #x0F)
                              (< (cursor-position cursor) (cursor-end cursor))
                              (<= #x80 (aref (cursor-bytes cursor) (cursor-position cursor)) #x8F))))))
      (when bnd? (setf rep nil))
      (multiple-value-bind (instruction target)
          (let ((*addr32?* addr32?))
            (if (member byte '(#xC4 #xC5 #x62))
                (progn
                  (when (or rex rep data16? lock?) (decode-fail))
                  (decode-vex! cursor byte start segment))
                (decode-one-byte (make-context cursor rex data16? rep nil start segment) byte)))
        (when addr32?
          (setf instruction (apply-address-size instruction)))
        (when (and segment (not (contains-memory? instruction segment)))
          (decode-fail))
        (when lock?
          (unless (and (member (car instruction) *lockable-opcodes*)
                       (contains-memory? instruction)
                       (or (eq (car instruction) 'xchg)
                           (let ((destination (find-if-not (lambda (x) (member x '(:byte :word :dword :qword :xmmword :tword)))
                                                           (cdr instruction))))
                             (and (consp destination) (eq (car destination) '@)))))
            (decode-fail))
          (setf instruction (list 'lock instruction)))
        (when bnd?
          (setf instruction (list 'bnd instruction)))
        (values instruction target)))))

;;; SSE / AVX

(defparameter *prefix-keys* '(:none :66 :f3 :f2))

(defstruct (vop (:constructor make-vop
                    (&key form nds names vex-only? suffixes mmx? tuple rm-class reg-class
                       legacy-only?)))
  (form nil :read-only t)       ; keyword, or a vector of keywords indexed by prefix key
  (nds nil :read-only t)        ; prefix keys for which VEX adds the vvvv source
  (names nil :read-only t)      ; per prefix key: string, (W0-name . W1-name) or nil;
                                ; a vector of 8 for :shift-imm
  (vex-only? nil :read-only t)
  (suffixes nil :read-only t)   ; appended by VEX.W (0 or 1)
  (mmx? nil :read-only t)       ; the :none prefix key selects the MMX form
  (tuple nil :read-only t)      ; EVEX disp8*N tuple type (keyword, by-key vector or W cons)
  (rm-class nil :read-only t)   ; :xmm/:ymm narrows the r/m register class
  (reg-class nil :read-only t)  ; :xmm/:ymm narrows the reg register class
  (legacy-only? nil :read-only t)) ; invalid under VEX/EVEX

(defun vop-with (entry &key (form (vop-form entry)) (nds (vop-nds entry))
                         (names (vop-names entry)) (vex-only? (vop-vex-only? entry))
                         (suffixes (vop-suffixes entry)) (mmx? (vop-mmx? entry))
                         (tuple (vop-tuple entry)) (rm-class (vop-rm-class entry))
                         (reg-class (vop-reg-class entry))
                         (legacy-only? (vop-legacy-only? entry)))
  (make-vop :form form :nds nds :names names :vex-only? vex-only? :suffixes suffixes
            :mmx? mmx? :tuple tuple :rm-class rm-class :reg-class reg-class
            :legacy-only? legacy-only?))

(defvar *evex-ops* (make-hash-table))   ; filled in by lap-disassembler-evex.lisp
(defvar *evex-invalid* '())             ; VEX table entries with no EVEX encoding

(defun add-sse3-sse4-avx2-ops (def def-66)
  (flet ((def (&rest arguments) (apply def arguments))
         (def-66 (&rest arguments) (apply def-66 arguments)))
    (let ((only-66 '(:66)))
      ;; SSE3 and friends in the 0F map
      (def 1 #xD0 :load '(:66 :f2) '(nil "ADDSUBPD" nil "ADDSUBPS"))
      (def 1 #x7C :load '(:66 :f2) '(nil "HADDPD" nil "HADDPS"))
      (def 1 #x7D :load '(:66 :f2) '(nil "HSUBPD" nil "HSUBPS"))
      (def 1 #xF0 :load nil '(nil nil nil "LDDQU"))
      (def 1 #xF7 :load nil '(nil "MASKMOVDQU" nil nil))
      (def 1 #xC4 :vec-from-gpr-imm only-66 '("PINSRW" "PINSRW" nil nil))
      (def 1 #xC5 :gpr-from-vec-reg-imm nil '("PEXTRW" "PEXTRW" nil nil))
      ;; SSSE3 and SSE4 in the 0F 38 map
      (loop for (opcode name) in '((#x01 "PHADDW") (#x02 "PHADDD") (#x03 "PHADDSW")
                                   (#x04 "PMADDUBSW") (#x05 "PHSUBW") (#x06 "PHSUBD")
                                   (#x07 "PHSUBSW") (#x08 "PSIGNB") (#x09 "PSIGNW")
                                   (#x0A "PSIGND") (#x0B "PMULHRSW") (#x28 "PMULDQ")
                                   (#x2B "PACKUSDW") (#xDC "AESENC") (#xDD "AESENCLAST")
                                   (#xDE "AESDEC") (#xDF "AESDECLAST"))
            do (def-66 2 opcode name))
      (def-66 2 #x2A "MOVNTDQA" :nds nil)
      (def-66 2 #x41 "PHMINPOSUW" :nds nil)
      (def-66 2 #xDB "AESIMC" :nds nil)
      (loop for base in '(#x20 #x30)
            for stem in '("PMOVSX" "PMOVZX")
            do (loop for (offset suffix) in '((0 "BW") (1 "BD") (2 "BQ")
                                              (3 "WD") (4 "WQ") (5 "DQ"))
                     do (def-66 2 (+ base offset) (concatenate 'string stem suffix)
                          :nds nil :rm-class :xmm)))
      ;; AVX and AVX2 in the 0F 38 map
      (def-66 2 #x0C "VPERMILPS" :vex-only? t)
      (def-66 2 #x0D "VPERMILPD" :vex-only? t)
      (def-66 2 #x0E "VTESTPS" :nds nil :vex-only? t)
      (def-66 2 #x0F "VTESTPD" :nds nil :vex-only? t)
      (def-66 2 #x13 "VCVTPH2PS" :nds nil :vex-only? t :rm-class :xmm)
      (def-66 2 #x1A "VBROADCASTF128" :nds nil :vex-only? t)
      (def-66 2 #x5A "VBROADCASTI128" :nds nil :vex-only? t)
      (def-66 2 #x45 "VPSRLV" :vex-only? t :suffixes '("D" "Q"))
      (def-66 2 #x46 "VPSRAVD" :vex-only? t)
      (def-66 2 #x47 "VPSLLV" :vex-only? t :suffixes '("D" "Q"))
      (def-66 2 #x8C "VPMASKMOV" :vex-only? t :suffixes '("D" "Q"))
      (def-66 2 #x8E "VPMASKMOV" :form :store :vex-only? t :suffixes '("D" "Q"))
      (def-66 2 #x2C "VMASKMOVPS" :vex-only? t)
      (def-66 2 #x2D "VMASKMOVPD" :vex-only? t)
      (def-66 2 #x2E "VMASKMOVPS" :form :store :vex-only? t)
      (def-66 2 #x2F "VMASKMOVPD" :form :store :vex-only? t)
      ;; SSE4 and AVX2 in the 0F 3A map
      (def-66 3 #x14 "PEXTRB" :form :gpr-to-rm-imm :nds nil)
      (def-66 3 #x15 "PEXTRW" :form :gpr-to-rm-imm :nds nil)
      (def-66 3 #x16 "PEXTRD" :form :gpr-to-rm-imm :nds nil)
      (def-66 3 #x17 "EXTRACTPS" :form :gpr-to-rm-imm :nds nil)
      (def-66 3 #x20 "PINSRB" :form :vec-from-gpr-imm)
      (def-66 3 #x22 "PINSRD" :form :vec-from-gpr-imm)
      (def-66 3 #x21 "INSERTPS" :form :load-imm)
      (loop for (opcode name) in '((#x40 "DPPS") (#x41 "DPPD") (#x42 "MPSADBW")
                                   (#x44 "PCLMULQDQ"))
            do (def-66 3 opcode name :form :load-imm))
      (loop for (opcode name) in '((#x60 "PCMPESTRM") (#x61 "PCMPESTRI")
                                   (#x62 "PCMPISTRM") (#x63 "PCMPISTRI") (#xDF "AESKEYGENASSIST"))
            do (def-66 3 opcode name :form :load-imm :nds nil))
      (def-66 3 #x04 "VPERMILPS" :form :load-imm :nds nil :vex-only? t)
      (def-66 3 #x05 "VPERMILPD" :form :load-imm :nds nil :vex-only? t)
      (def-66 3 #x00 "VPERMQ" :form :load-imm :nds nil :vex-only? t)
      (def-66 3 #x01 "VPERMPD" :form :load-imm :nds nil :vex-only? t)
      (def-66 3 #x02 "VPBLENDD" :form :load-imm :vex-only? t)
      (def-66 3 #x46 "VPERM2I128" :form :load-imm :vex-only? t)
      (def-66 3 #x18 "VINSERTF128" :form :load-imm :vex-only? t :rm-class :xmm)
      (def-66 3 #x38 "VINSERTI128" :form :load-imm :vex-only? t :rm-class :xmm)
      (def-66 3 #x19 "VEXTRACTF128" :form :store-imm :nds nil :vex-only? t :rm-class :xmm)
      (def-66 3 #x39 "VEXTRACTI128" :form :store-imm :nds nil :vex-only? t :rm-class :xmm)
      (def-66 3 #x1D "VCVTPS2PH" :form :store-imm :nds nil :vex-only? t :rm-class :xmm)
      (def-66 3 #x4A "VBLENDVPS" :form :load-is4 :vex-only? t)
      (def-66 3 #x4B "VBLENDVPD" :form :load-is4 :vex-only? t)
      (def-66 3 #x4C "VPBLENDVB" :form :load-is4 :vex-only? t))))

(defun add-mmx-ops (table)
  "Mark the MMX-capable entries and add the MMX-only forms."
  (flet ((patch (opcode function &optional (base 256))
           (let ((entry (gethash (+ base opcode) table)))
             (when entry
               (setf (gethash (+ base opcode) table) (funcall function entry)))))
         (mmx-ize (entry name form)
           (vop-with entry
                     :mmx? t
                     :names (if (vectorp (vop-names entry))
                                (vop-names entry)
                                (let ((names (vop-names entry)))
                                  (cons (or name (first names) (second names)) (cdr names))))
                     :form (if (vectorp (vop-form entry))
                               (let ((form-vector (copy-seq (vop-form entry))))
                                 (setf (aref form-vector 0)
                                       (or form (aref form-vector 1)))
                                 form-vector)
                               (vop-form entry)))))
    (dolist (opcode '(#xD1 #xD2 #xD3 #xE1 #xE2 #xF1 #xF2 #xF3))
      (patch opcode (lambda (entry) (vop-with entry :rm-class :xmm))))
    (dolist (opcode (append (loop for opcode from #x60 to #x6B collect opcode)
                            '(#x74 #x75 #x76 #xD1 #xD2 #xD3 #xD4 #xD5 #xD8 #xD9 #xDA #xDB
                              #xDC #xDD #xDE #xDF #xE0 #xE1 #xE2 #xE3 #xE4 #xE5 #xE8 #xE9
                              #xEA #xEB #xEC #xED #xEE #xEF #xF1 #xF2 #xF3 #xF4 #xF5 #xF6
                              #xF8 #xF9 #xFA #xFB #xFC #xFD #xFE #xC4 #xC5 #xD7
                              #x6E #x7E)))
      (patch opcode (lambda (entry) (mmx-ize entry nil nil))))
    (dolist (opcode '(#x00 #x01 #x02 #x03 #x04 #x05 #x06 #x07 #x08 #x09 #x0A #x0B #x1C #x1D #x1E))
      (patch opcode (lambda (entry) (mmx-ize entry nil nil)) 512))
    (patch #x0F (lambda (entry) (mmx-ize entry nil nil)) 768)
    (patch #x6F (lambda (entry) (mmx-ize entry "MOVQ" :load)))
    (patch #x7F (lambda (entry) (mmx-ize entry "MOVQ" :store)))
    (patch #xE7 (lambda (entry) (mmx-ize entry "MOVNTQ" :store)))
    (patch #x70 (lambda (entry) (mmx-ize entry "PSHUFW" :load-imm)))
    (dolist (opcode '(#x71 #x72 #x73))
      (patch opcode (lambda (entry) (mmx-ize entry nil :shift-imm))))))

(defun build-vector-ops ()
  (let ((table (make-hash-table))
        (all '(:none :66 :f3 :f2))
        (packed '(:none :66))
        (scalar '(:f3 :f2))
        (only-66 '(:66)))
    (labels ((def (map opcode form nds names &key vex-only? suffixes rm-class reg-class)
               (setf (gethash (+ (* map 256) opcode) table)
                     (make-vop :form form :nds nds :names names
                               :vex-only? vex-only? :suffixes suffixes
                               :rm-class rm-class :reg-class reg-class)))
             (def-all (opcode name)
               (def 1 opcode :load all
                 (list (concatenate 'string name "PS") (concatenate 'string name "PD")
                       (concatenate 'string name "SS") (concatenate 'string name "SD"))))
             (def-66 (map opcode name &key (form :load) (nds only-66) vex-only? suffixes
                                         rm-class reg-class)
               (def map opcode form nds (list nil name nil nil)
                 :vex-only? vex-only? :suffixes suffixes
                 :rm-class rm-class :reg-class reg-class)))
      (def 1 #x10 :load :move-scalar '("MOVUPS" "MOVUPD" "MOVSS" "MOVSD"))
      (def 1 #x11 :store :move-scalar '("MOVUPS" "MOVUPD" "MOVSS" "MOVSD"))
      (def 1 #x12 :load packed '("MOVLPS" "MOVLPD" "MOVSLDUP" "MOVDDUP"))
      (def 1 #x13 :store nil '("MOVLPS" "MOVLPD" nil nil))
      (def 1 #x14 :load packed '("UNPCKLPS" "UNPCKLPD" nil nil))
      (def 1 #x15 :load packed '("UNPCKHPS" "UNPCKHPD" nil nil))
      (def 1 #x16 :load packed '("MOVHPS" "MOVHPD" "MOVSHDUP" nil))
      (def 1 #x17 :store nil '("MOVHPS" "MOVHPD" nil nil))
      (def 1 #x28 :load nil '("MOVAPS" "MOVAPD" nil nil))
      (def 1 #x29 :store nil '("MOVAPS" "MOVAPD" nil nil))
      (def 1 #x2A #(:vec-from-mmx :vec-from-mmx :vec-from-gpr :vec-from-gpr) scalar
        '("CVTPI2PS" "CVTPI2PD" "CVTSI2SS" "CVTSI2SD"))
      (def 1 #x2B :store nil '("MOVNTPS" "MOVNTPD" nil nil))
      (def 1 #x2C #(:mmx-from-vec :mmx-from-vec :gpr-from-vec :gpr-from-vec) nil
        '("CVTTPS2PI" "CVTTPD2PI" "CVTTSS2SI" "CVTTSD2SI"))
      (def 1 #x2D #(:mmx-from-vec :mmx-from-vec :gpr-from-vec :gpr-from-vec) nil
        '("CVTPS2PI" "CVTPD2PI" "CVTSS2SI" "CVTSD2SI"))
      (def 1 #x2E :load nil '("UCOMISS" "UCOMISD" nil nil))
      (def 1 #x2F :load nil '("COMISS" "COMISD" nil nil))
      (def 1 #x50 :gpr-from-vec-reg nil '("MOVMSKPS" "MOVMSKPD" nil nil))
      (def 1 #x51 :load scalar '("SQRTPS" "SQRTPD" "SQRTSS" "SQRTSD"))
      (def 1 #x52 :load '(:f3) '("RSQRTPS" nil "RSQRTSS" nil))
      (def 1 #x53 :load '(:f3) '("RCPPS" nil "RCPSS" nil))
      (loop for (opcode name) in '((#x54 "AND") (#x55 "ANDN") (#x56 "OR") (#x57 "XOR"))
            do (def 1 opcode :load packed
                 (list (concatenate 'string name "PS") (concatenate 'string name "PD") nil nil)))
      (loop for (opcode name) in '((#x58 "ADD") (#x59 "MUL") (#x5C "SUB")
                                   (#x5D "MIN") (#x5E "DIV") (#x5F "MAX"))
            do (def-all opcode name))
      (def 1 #x5A :load scalar '("CVTPS2PD" "CVTPD2PS" "CVTSS2SD" "CVTSD2SS"))
      (def 1 #x5B :load nil '("CVTDQ2PS" "CVTPS2DQ" "CVTTPS2DQ" nil))
      (loop for (opcode name) in '((#x60 "PUNPCKLBW") (#x61 "PUNPCKLWD") (#x62 "PUNPCKLDQ")
                                   (#x63 "PACKSSWB") (#x64 "PCMPGTB") (#x65 "PCMPGTW")
                                   (#x66 "PCMPGTD") (#x67 "PACKUSWB") (#x68 "PUNPCKHBW")
                                   (#x69 "PUNPCKHWD") (#x6A "PUNPCKHDQ") (#x6B "PACKSSDW")
                                   (#x6C "PUNPCKLQDQ") (#x6D "PUNPCKHQDQ")
                                   (#x74 "PCMPEQB") (#x75 "PCMPEQW") (#x76 "PCMPEQD")
                                   (#xD1 "PSRLW") (#xD2 "PSRLD") (#xD3 "PSRLQ")
                                   (#xD4 "PADDQ") (#xD5 "PMULLW") (#xD8 "PSUBUSB")
                                   (#xD9 "PSUBUSW") (#xDA "PMINUB") (#xDB "PAND")
                                   (#xDC "PADDUSB") (#xDD "PADDUSW") (#xDE "PMAXUB")
                                   (#xDF "PANDN") (#xE0 "PAVGB") (#xE1 "PSRAW")
                                   (#xE2 "PSRAD") (#xE3 "PAVGW") (#xE4 "PMULHUW")
                                   (#xE5 "PMULHW") (#xE8 "PSUBSB") (#xE9 "PSUBSW")
                                   (#xEA "PMINSW") (#xEB "POR") (#xEC "PADDSB")
                                   (#xED "PADDSW") (#xEE "PMAXSW") (#xEF "PXOR")
                                   (#xF1 "PSLLW") (#xF2 "PSLLD") (#xF3 "PSLLQ")
                                   (#xF4 "PMULUDQ") (#xF5 "PMADDWD") (#xF6 "PSADBW")
                                   (#xF8 "PSUBB") (#xF9 "PSUBW") (#xFA "PSUBD")
                                   (#xFB "PSUBQ") (#xFC "PADDB") (#xFD "PADDW")
                                   (#xFE "PADDD"))
            do (def-66 1 opcode name))
      (def 1 #x6E :vec-from-gpr nil '(nil "MOVD" nil nil))
      (def 1 #x6F :load nil '(nil "MOVDQA" "MOVDQU" nil))
      (def 1 #x70 :load-imm nil '(nil "PSHUFD" "PSHUFHW" "PSHUFLW"))
      (let ((shifts (vector nil nil "PSRLW" nil "PSRAW" nil "PSLLW" nil)))
        (def 1 #x71 (vector nil :shift-imm nil nil) only-66 shifts))
      (let ((shifts (vector nil nil "PSRLD" nil "PSRAD" nil "PSLLD" nil)))
        (def 1 #x72 (vector nil :shift-imm nil nil) only-66 shifts))
      (let ((shifts (vector nil nil "PSRLQ" "PSRLDQ" nil nil "PSLLQ" "PSLLDQ")))
        (def 1 #x73 (vector nil :shift-imm nil nil) only-66 shifts))
      (def 1 #x7E (vector nil :gpr-to-rm :load nil) nil '(nil "MOVD" "MOVQ" nil))
      (def 1 #x7F :store nil '(nil "MOVDQA" "MOVDQU" nil))
      (def 1 #xC2 :load-imm all '("CMPPS" "CMPPD" "CMPSS" "CMPSD"))
      (def 1 #xC6 :load-imm packed '("SHUFPS" "SHUFPD" nil nil))
      (def 1 #xD6 :store nil '(nil "MOVQ" nil nil))
      (def 1 #xD7 :gpr-from-vec-reg nil '(nil "PMOVMSKB" nil nil))
      (def 1 #xE6 :load nil '(nil "CVTTPD2DQ" "CVTDQ2PD" "CVTPD2DQ"))
      (def 1 #xE7 :store nil '(nil "MOVNTDQ" nil nil))
      ;; 0F 38 and 0F 3A maps
      (def-66 2 #x00 "PSHUFB")
      (def-66 2 #x17 "PTEST" :nds nil)
      (def-66 2 #x40 "PMULLD")
      (def-66 2 #x29 "PCMPEQQ")
      (def-66 2 #x37 "PCMPGTQ")
      (loop for (opcode name) in '((#x1C "PABSB") (#x1D "PABSW") (#x1E "PABSD"))
            do (def-66 2 opcode name :nds nil))
      (loop for (opcode name) in '((#x38 "PMINSB") (#x39 "PMINSD") (#x3A "PMINUW")
                                   (#x3B "PMINUD") (#x3C "PMAXSB") (#x3D "PMAXSD")
                                   (#x3E "PMAXUW") (#x3F "PMAXUD"))
            do (def-66 2 opcode name))
      (loop for (opcode name) in '((#x18 "VBROADCASTSS") (#x19 "VBROADCASTSD")
                                   (#x58 "VPBROADCASTD") (#x59 "VPBROADCASTQ")
                                   (#x78 "VPBROADCASTB") (#x79 "VPBROADCASTW"))
            do (def-66 2 opcode name :nds nil :vex-only? t :rm-class :xmm))
      (def-66 2 #x36 "VPERMD" :vex-only? t)
      (def-66 2 #x16 "VPERMPS" :vex-only? t)
      (loop for high in '(#x90 #xA0 #xB0)
            for order in '("132" "213" "231")
            do (loop for (low name packed?) in '((6 "FMADDSUB" t) (7 "FMSUBADD" t)
                                                 (8 "FMADD" t) (9 "FMADD" nil)
                                                 (#xA "FMSUB" t) (#xB "FMSUB" nil)
                                                 (#xC "FNMADD" t) (#xD "FNMADD" nil)
                                                 (#xE "FNMSUB" t) (#xF "FNMSUB" nil))
                     do (def 2 (+ high low) :load only-66
                          (list nil (concatenate 'string "V" name order) nil nil)
                          :vex-only? t
                          :suffixes (if packed? '("PS" "PD") '("SS" "SD")))))
      (def-66 3 #x0F "PALIGNR" :form :load-imm)
      (def-66 3 #x0A "ROUNDSS" :form :load-imm)
      (def-66 3 #x0B "ROUNDSD" :form :load-imm)
      (def-66 3 #x08 "ROUNDPS" :form :load-imm :nds nil)
      (def-66 3 #x09 "ROUNDPD" :form :load-imm :nds nil)
      (def-66 3 #x0C "BLENDPS" :form :load-imm)
      (def-66 3 #x0D "BLENDPD" :form :load-imm)
      (def-66 3 #x0E "PBLENDW" :form :load-imm)
      (def-66 3 #x06 "VPERM2F128" :form :load-imm :vex-only? t)
      (add-sse3-sse4-avx2-ops #'def #'def-66)
      (add-mmx-ops table))
    table))

(defparameter *vector-ops* (build-vector-ops))

(defun vector-op-defined? (map opcode)
  (nth-value 1 (gethash (+ (* map 256) opcode) *vector-ops*)))

(defun prefix-key (context)
  (let ((vex (context-vex context)))
    (cond (vex (nth (vex-pp vex) *prefix-keys*))
          ((eq (context-rep context) :f3) :f3)
          ((eq (context-rep context) :f2) :f2)
          ((context-data16? context) :66)
          (t :none))))

(defvar *length-override* nil)          ; 0-2, forces the vector length (EVEX rounding)

(defun resolve-spec (spec index w)
  "SPEC is a value, a vector of values by prefix key, or a (W0 . W1) cons (or a vector of those)."
  (let ((spec (if (vectorp spec) (aref spec index) spec)))
    (if (consp spec)
        (if (= w 1) (cdr spec) (car spec))
        spec)))

(declaim (ftype function decode-evex! evex-disp-scale evex-tuple evex-element-bytes))

(defun lookup-vector-op (map opcode evex?)
  (let ((key (+ (* map 256) opcode)))
    (if evex?
        (multiple-value-bind (entry found?) (gethash key *evex-ops*)
          (if found?
              entry
              (and (not (member key *evex-invalid*)) (gethash key *vector-ops*))))
        (gethash key *vector-ops*))))

(defun vector-length-level (context)
  (let ((vex (context-vex context)))
    (cond (*length-override*)
          ((null vex) 0)
          (t (vex-l vex)))))

(defun vector-register (context index &optional mmx? class)
  (if mmx?
      (register-for :mmword (logand index 7))
      (let* ((level (vector-length-level context))
             (level (case class
                      (:xmm 0)
                      (:ymm 1)
                      (:half (max 0 (1- level)))
                      (:quarter (max 0 (- level 2)))
                      (:eighth 0)
                      (t level))))
        (register-for (aref #(:xmmword :ymmword :zmmword)
                            (if (< level 3) level (decode-fail)))
                      index))))

(defun mask-register (index)
  (register-for :mask (logand index 7)))

(defun nds-applies? (spec key memory)
  (if (eq spec :move-scalar)
      (and (member key '(:f3 :f2)) (not memory))
      (member key spec)))

(defun vector-mnemonic (context entry base)
  (let ((vex (context-vex context)))
    (intern (concatenate 'string
                         (if (and vex (not (vop-vex-only? entry))) "V" "")
                         base
                         (if (vop-suffixes entry)
                             (nth (rex-w context) (vop-suffixes entry))
                             ""))
            "LAP")))

(defun evex-vector-extra (context)
  "Bit 4 of an r/m vector register number (EVEX.X for register operands)."
  (let ((vex (context-vex context)))
    (if (and vex (vex-evex? vex)) (* 16 (vex-x vex)) 0)))

(defun decode-vector-shift-imm! (context entry mmx? &optional (scale 1))
  (multiple-value-bind (reg rm memory) (decode-modrm! context scale)
    (when (and memory (not (and (context-vex context) (vex-evex? (context-vex context)))))
      (decode-fail))
    (let* ((vex (context-vex context))
           (sub (logand reg 7))
           (base (let ((name (or (aref (vop-names entry) sub) (decode-fail))))
                   (if (consp name)
                       (or (if (= 1 (rex-w context)) (cdr name) (car name)) (decode-fail))
                       name)))
           (operands (append (and vex (list (vector-register context (vex-vvvv vex))))
                             (list (or memory
                                       (vector-register context
                                                        (+ rm (evex-vector-extra context))
                                                        mmx?))
                                   (fetch-unsigned! (context-cursor context) 1)))))
      (when (and mmx? (member sub '(3 7))) (decode-fail))
      (values (cons (vector-mnemonic context entry base) operands) memory))))

(defparameter *sae-only-fragments*
  '("MAX" "MIN" "CMP" "COMIS" "CVTT" "GETEXP" "GETMANT" "RNDSCALE" "ALIGN" "RANGE" "REDUCE"
    "CVTPH2PD" "CVTSH2SD" "CVTPH2PS" "CVTSH2SS" "CVTPS2PD" "CVTSS2SD"))

(defparameter *no-rounding-fragments* '("CVTDQ2PD" "CVTUDQ2PD"))

(defun evex-decorations (context symbol memory
                         &optional (element-bytes (if (= 1 (rex-w context)) 8 4)))
  (let ((vex (context-vex context)))
    (append
     (and (/= 0 (vex-aaa vex)) (list :mask (mask-register (vex-aaa vex))))
     (and (= 1 (vex-z vex)) (list :zero t))
     (and (= 1 (vex-b vex)) memory
          (list :broadcast (ecase element-bytes (2 :word) (4 :dword) (8 :qword))))
     (and (= 1 (vex-b vex)) (not memory)
          (cond ((some (lambda (fragment) (search fragment (symbol-name symbol)))
                       *no-rounding-fragments*)
                 nil)
                ((some (lambda (fragment) (search fragment (symbol-name symbol)))
                       *sae-only-fragments*)
                 (list :sae t))
                (t (list :rounding (aref #(:rn :rd :ru :rz) (vex-l vex)))))))))

(defun scalar-mnemonic? (symbol)
  "True for scalar vector instructions, whose vector length is ignored."
  (let ((name (symbol-name symbol)))
    (or (and (> (length name) 2)
             (not (search "VP" name :end2 2))
             (not (search "BROADCAST" name))
             (member (subseq name (- (length name) 2)) '("SS" "SD" "SH" "SI") :test #'string=))
        (search "SH2" name)
        (search "SI2" name))))

(defun prefetch-name (opcode reg w)
  (concatenate 'string
               (case (logand reg 7)
                 (1 "VGATHERPF0") (2 "VGATHERPF1") (5 "VSCATTERPF0") (6 "VSCATTERPF1")
                 (t (decode-fail)))
               (if (= opcode #xC6) "D" "Q")
               (if (= w 1) "PD" "PS")))

(defun vsib-shape (context opcode)
  "The (data-width index-width) register widths of a gather or scatter."
  (let* ((vex (context-vex context))
         (vector-bytes (if (< (vex-l vex) 3) (aref #(16 32 64) (vex-l vex)) (decode-fail)))
         (index-bytes (if (evenp opcode) 4 8))
         (data-bytes (if (= 1 (rex-w context)) 8 4))
         (count (floor vector-bytes (max index-bytes data-bytes))))
    (flet ((width (bytes)
             (cond ((<= bytes 16) :xmmword)
                   ((= bytes 32) :ymmword)
                   (t :zmmword))))
      (list (width (* count data-bytes)) (width (* count index-bytes))))))

(defparameter *evex-w-exceptions*
  '(("VPBROADCASTB" . 0) ("VPBROADCASTW" . 0) ("VMOVSLDUP" . 0) ("VMOVSHDUP" . 0)
    ("VMOVDDUP" . 1) ("VPMULDQ" . 1) ("VPMULUDQ" . 1) ("VPACKSSDW" . 0) ("VPACKUSDW" . 0)
    ("VPUNPCKLQDQ" . 1) ("VPUNPCKHQDQ" . 1) ("VPCLMULQDQ") ("VPSLLDQ") ("VPSRLDQ")
    ("VEXTRACTPS") ("VPADDQ" . 1) ("VPSUBQ" . 1) ("VPSUBD" . 0) ("VPCMPD" . 0)
    ("VPUNPCKLDQ" . 0) ("VPUNPCKHDQ" . 0) ("VPMOVSXDQ" . 0) ("VPMOVZXDQ" . 0) ("VMOVNTDQ" . 0))
  "Names whose EVEX.W requirement is not given by their ending; a bare name is WIG.")

(defparameter *vex-w0-names*
  '("VPERMILPS" "VPERMILPD" "VTESTPS" "VTESTPD" "VCVTPH2PS" "VCVTPS2PH" "VBROADCASTSS"
    "VBROADCASTSD" "VBROADCASTF128" "VBROADCASTI128" "VPBROADCASTB" "VPBROADCASTW"
    "VPBROADCASTD" "VPBROADCASTQ" "VPBLENDD" "VPERM2F128" "VPERM2I128" "VPSRAVD" "VBLENDVPS"
    "VBLENDVPD" "VPBLENDVB" "VPERMD" "VPERMPS" "VINSERTF128" "VINSERTI128" "VEXTRACTF128"
    "VEXTRACTI128" "VMASKMOVPS" "VMASKMOVPD" "VPDPBUSD" "VPDPBUSDS" "VPDPWSSD" "VPDPWSSDS"
    "VGF2P8MULB" "VPDPBUUD" "VPDPBUUDS" "VPDPBSUD" "VPDPBSUDS" "VPDPBSSD" "VPDPBSSDS"
    "VPDPWUUD" "VPDPWUUDS" "VPDPWUSD" "VPDPWUSDS" "VPDPWSUD" "VPDPWSUDS" "VCVTNEPS2BF16"
    "VCVTNEEPH2PS" "VCVTNEOPH2PS" "VCVTNEEBF162PS" "VCVTNEOBF162PS" "VBCSTNESH2PS"
    "VBCSTNEBF162PS" "VSM3MSG1" "VSM3MSG2" "VSM4KEY4" "VSM4RNDS4" "VSM3RNDS2"))

(defparameter *vex-w1-names*
  '("VPERMQ" "VPERMPD" "VPMADD52LUQ" "VPMADD52HUQ" "VGF2P8AFFINEQB" "VGF2P8AFFINEINVQB"))

(defparameter *l0-only-names*
  '("VMOVLPS" "VMOVLPD" "VMOVHPS" "VMOVHPD" "VMOVHLPS" "VMOVLHPS" "VMOVD" "VMOVQ" "VMOVW"
    "VPINSRB" "VPINSRW" "VPINSRD" "VPINSRQ" "VPEXTRB" "VPEXTRW" "VPEXTRD" "VPEXTRQ"
    "VEXTRACTPS" "VINSERTPS" "VPHMINPOSUW" "VAESIMC" "VAESKEYGENASSIST" "VDPPD"
    "VPCMPESTRI" "VPCMPESTRM" "VPCMPISTRI" "VPCMPISTRM" "VMASKMOVDQU" "VSM3MSG1" "VSM3MSG2"
    "VSM3RNDS2"))

(defparameter *ymm-or-wider-names*
  '("VPERMQ" "VPERMPD" "VPERMD" "VPERMPS" "VBROADCASTSD" "VPERM2F128" "VPERM2I128"
    "VINSERTF128" "VINSERTI128" "VEXTRACTF128" "VEXTRACTI128" "VBROADCASTF128"
    "VBROADCASTI128" "VINSERTF32X4" "VINSERTF64X2" "VINSERTI32X4" "VINSERTI64X2"
    "VEXTRACTF32X4" "VEXTRACTF64X2" "VEXTRACTI32X4" "VEXTRACTI64X2"
    "VSHUFF32X4" "VSHUFF64X2" "VSHUFI32X4" "VSHUFI64X2"))

(defparameter *zmm-only-names*
  '("VINSERTF32X8" "VINSERTF64X4" "VINSERTI32X8" "VINSERTI64X4" "VEXTRACTF32X8"
    "VEXP2PS" "VEXP2PD" "VRCP28PS" "VRCP28PD" "VRSQRT28PS" "VRSQRT28PD"
    "VEXTRACTF64X4" "VEXTRACTI32X8" "VEXTRACTI64X4"))

(defparameter *memory-only-names*
  '("VMOVNTPS" "VMOVNTPD" "VMOVNTDQ" "VMOVNTDQA" "VLDDQU" "VMASKMOVPS" "VMASKMOVPD"
    "VPMASKMOVD" "VPMASKMOVQ" "VMOVLPS" "VMOVLPD" "VMOVHPS" "VMOVHPD" "VBROADCASTF128"
    "VBROADCASTI128" "VBROADCASTF32X4" "VBROADCASTF64X2" "VBROADCASTI32X4" "VBROADCASTI64X2"
    "VBROADCASTF32X8" "VBROADCASTF64X4" "VBROADCASTI32X8" "VBROADCASTI64X4"
    "VCVTNEEPH2PS" "VCVTNEOPH2PS" "VCVTNEEBF162PS" "VCVTNEOBF162PS" "VBCSTNESH2PS"
    "VBCSTNEBF162PS" "VMOVNTQ"))

(defparameter *register-only-names* '("VMASKMOVDQU"))

(defparameter *complex-multiply-names*
  '("VFMADDCPH" "VFMADDCSH" "VFCMADDCPH" "VFCMADDCSH" "VFMULCPH" "VFMULCSH" "VFCMULCPH"
    "VFCMULCSH")
  "Instructions whose destination register must differ from both sources.")

(defun evex-w-requirement (name)
  "The EVEX.W value an instruction requires, or nil when it ignores EVEX.W."
  (flet ((ends? (&rest suffixes)
           (some (lambda (suffix) (alexandria:ends-with-subseq suffix name)) suffixes)))
    (let ((exception (assoc name *evex-w-exceptions* :test #'string=)))
      (cond (exception (cdr exception))
            ((alexandria:starts-with-subseq "VCVT" name) nil)
            ((ends? "PS") 0)
            ((ends? "PD") 1)
            ((and (ends? "SS") (not (alexandria:starts-with-subseq "VP" name))) 0)
            ((and (ends? "SD") (not (alexandria:starts-with-subseq "VP" name))) 1)
            ((ends? "BD" "WD" "BQ" "WQ") nil)
            ((ends? "D") 0)
            ((ends? "Q") 1)))))

(defun check-vector-encoding! (context symbol memory form)
  "Fail when EVEX.W, VEX.L or the operand kind is invalid for the instruction."
  (let* ((vex (context-vex context))
         (name (symbol-name symbol))
         (evex? (vex-evex? vex))
         (level (vex-l vex))
         (required-w (cond (evex? (evex-w-requirement name))
                           ((member name *vex-w0-names* :test #'string=) 0)
                           ((member name *vex-w1-names* :test #'string=) 1))))
    (when (member form '(:kkk :kk :kk-imm :k-load :k-store :k-from-gpr :gpr-from-k))
      (when evex? (decode-fail))
      (unless (= level (if (eq form :kkk) 1 0)) (decode-fail)))
    (when (and required-w (/= (rex-w context) required-w)) (decode-fail))
    (when (and (member name *l0-only-names* :test #'string=) (/= level 0)) (decode-fail))
    (when (and (member name *ymm-or-wider-names* :test #'string=)
               (if evex? (= level 0) (/= level 1)))
      (decode-fail))
    (when (and (member name *zmm-only-names* :test #'string=) (/= level 2)
               (not (and evex? (not memory) (= 1 (vex-b vex)))))
      (decode-fail))
    (when (and memory (member name *register-only-names* :test #'string=)) (decode-fail))
    (when (and (not memory) (member name *memory-only-names* :test #'string=)) (decode-fail))))

(defun decode-vector-op! (context map opcode)
  (let* ((vex (context-vex context))
         (evex? (and vex (vex-evex? vex)))
         (entry (or (lookup-vector-op map opcode evex?) (decode-fail)))
         (key (prefix-key context))
         (index (position key *prefix-keys*))
         (form (let ((form (vop-form entry)))
                 (if (vectorp form) (aref form index) form)))
         (mmx? (and (vop-mmx? entry) (eq key :none) (not vex)))
         (gpr-width (if (= 1 (rex-w context)) :qword :dword)))
    (when (or (null form) (and (vop-vex-only? entry) (not vex))
              (and vex (vop-legacy-only? entry))
              (and vex (vop-mmx? entry) (eq key :none)))
      (decode-fail))
    (when (eq form :shift-imm)
      (return-from decode-vector-op!
        (multiple-value-bind (instruction memory)
            (decode-vector-shift-imm!
             context entry mmx?
             (if evex? (evex-disp-scale context entry key map opcode nil) 1))
          (when vex (check-vector-encoding! context (car instruction) memory form))
          (let ((decorations
                  (and evex?
                       (evex-decorations
                        context (car instruction) memory
                        (evex-element-bytes context
                                            (evex-tuple context entry key map opcode nil))))))
            (if decorations
                (append instruction (list (cons :evex decorations)))
                instruction)))))
    (let* ((base-entry (or (nth index (vop-names entry)) (decode-fail)))
           (base (or (if (consp base-entry)
                         (if (= 1 (rex-w context)) (cdr base-entry) (car base-entry))
                         base-entry)
                     (decode-fail)))
           (scale (if evex? (evex-disp-scale context entry key map opcode base) 1))
           (tuple (and evex? (evex-tuple context entry key map opcode base)))
           (vsib (and (member form '(:gather :scatter :prefetch)) (vsib-shape context opcode))))
      (multiple-value-bind (reg rm memory)
          (let ((*vsib-width* (second vsib))) (decode-modrm! context scale))
        (when (and evex? (= map 2)
                   (case opcode
                     ((#x19 #x1A #x5A) (= 0 (vex-l vex)))
                     ((#x1B #x5B) (/= 2 (vex-l vex)))))
          (decode-fail))
        ;; MOVD with REX.W is MOVQ; MOVLPS/MOVHPS register forms are MOVHLPS/MOVLHPS.
        (when (and evex? memory (= 1 (vex-b vex))
                   (member tuple '(:d4 :q8 :w2 :b1 :m128 :m256 :t1s)))
          (decode-fail))
        (cond ((and (= map 1) (member opcode '(#x6E #x7E)) (member key '(:66 :none))
                    (= 1 (rex-w context)))
               (setf base "MOVQ"))
              ((and (= map 3) (member opcode '(#x16 #x22)) (= 1 (rex-w context)))
               (setf base (if (= opcode #x16) "PEXTRQ" "PINSRQ")))
              ((and (= map 1) (member opcode '(#x12 #x16)) (eq key :none) (not memory))
               (setf base (if (= opcode #x12) "MOVHLPS" "MOVLHPS")))
              ((eq form :prefetch)
               (setf base (prefetch-name opcode reg (rex-w context)))))
        (let* ((opcode-symbol (vector-mnemonic context entry base))
               (scalar? (progn (if vex
                                   (check-vector-encoding! context opcode-symbol memory form)
                                   (let ((v-name (concatenate 'string "V" (symbol-name opcode-symbol))))
                                     (when (or (and (not memory)
                                                    (member v-name *memory-only-names* :test #'string=))
                                               (and memory
                                                    (member v-name *register-only-names* :test #'string=)))
                                       (decode-fail))))
                               (scalar-mnemonic? opcode-symbol)))
               (rounding? (and evex? (not memory) (= 1 (vex-b vex))))
               (*length-override* (cond (scalar? 0)
                                        (rounding? 2)
                                        (t nil)))
               (reg-class (resolve-spec (vop-reg-class entry) index (rex-w context)))
               (source-width (and memory (member reg-class '(:half :quarter))
                                  (member form '(:load :load-imm))
                                  (let ((level (vector-length-level context)))
                                    (if (< level 3)
                                        (aref #(:xmmword :ymmword :zmmword) level)
                                        (decode-fail)))))
               (rm-class (or (case tuple
                               ((:hvm :hv :hv16) :half)
                               ((:qvm :qv16) :quarter)
                               (:ovm :eighth))
                             (resolve-spec (vop-rm-class entry) index (rex-w context))))
               (vreg (vector-register context (+ reg (if evex? (* 16 (vex-r-prime vex)) 0))
                                      mmx? reg-class))
               (vrm (or memory
                        (vector-register context (+ rm (evex-vector-extra context))
                                         mmx? rm-class)))
               (nds (let ((operands (and vex
                                         (nds-applies? (vop-nds entry) key memory)
                                         (list (vector-register context (vex-vvvv vex))))))
                      (when (and vex (null operands) (/= 0 (vex-vvvv vex))
                                 (not (eq form :kkk))
                                 (not (and (eq form :gather) (not evex?))))
                        (decode-fail))
                      operands))
               (immediate (when (member form '(:load-imm :store-imm :gpr-to-rm-imm
                                               :vec-from-gpr-imm :gpr-from-vec-reg-imm
                                               :kdst-load-imm :kk-imm))
                            (list (fetch-unsigned! (context-cursor context) 1))))
               (grm (or memory
                        (register-for (if (member base '("PEXTRQ" "PINSRQ" "MOVQ")
                                                  :test #'string=)
                                          :qword
                                          (if (member form '(:gpr-to-rm-imm :vec-from-gpr-imm))
                                              :dword
                                              gpr-width))
                                      rm)))
               (k-gpr-width (if (char= #\Q (char (symbol-name opcode-symbol)
                                                 (1- (length (symbol-name opcode-symbol)))))
                                :qword
                                :dword))
               (instruction
                 (ecase form
                   ((:load :load-imm)
                    (append (list opcode-symbol vreg) nds (and source-width (list source-width))
                            (list vrm) immediate))
                   (:load-is4
                    (append (list opcode-symbol vreg) nds (list vrm)
                            (list (vector-register
                                   context
                                   (ash (fetch-unsigned! (context-cursor context) 1) -4)))))
                   ((:fma4 :fma4-imm)
                    (let* ((byte (fetch-unsigned! (context-cursor context) 1))
                           (is4 (vector-register context (ash byte -4)))
                           (extra (and (eq form :fma4-imm) (list (logand byte 15)))))
                      (if (= 0 (rex-w context))
                          (append (list opcode-symbol vreg) nds (list vrm is4) extra)
                          (append (list opcode-symbol vreg) nds (list is4 vrm) extra))))
                   (:store (append (list opcode-symbol vrm) nds (list vreg)))
                   (:store-imm (append (list opcode-symbol vrm) nds (list vreg) immediate))
                   (:gpr-from-vec (list opcode-symbol (register-for gpr-width reg) vrm))
                   (:gpr-from-vec-reg
                    (when memory (decode-fail))
                    (list opcode-symbol (register-for :dword reg) vrm))
                   (:gpr-from-vec-reg-imm
                    (when memory (decode-fail))
                    (list* opcode-symbol (register-for :dword reg) vrm immediate))
                   (:gpr-to-rm (list opcode-symbol grm vreg))
                   (:gpr-to-rm-imm (append (list opcode-symbol grm vreg) immediate))
                   (:vec-from-gpr-imm
                    (append (list opcode-symbol vreg) nds (list grm) immediate))
                   (:vec-from-gpr
                    (append (list opcode-symbol vreg) nds
                            (if (and memory (member opcode '(#x2A #x7B)) (member map '(1 5)))
                                (list gpr-width grm)
                                (list grm))))
                   (:vec-from-gpr-bare
                    (when memory (decode-fail))
                    (list opcode-symbol vreg
                          (register-for (if (and (= opcode #x7C) (= 1 (rex-w context)))
                                            :qword
                                            :dword)
                                        rm)))
                   ((:kdst-load :kdst-load-imm)
                    (append (list opcode-symbol (mask-register reg)) nds (list vrm) immediate))
                   (:kkk
                    (when memory (decode-fail))
                    (list opcode-symbol (mask-register reg) (mask-register (vex-vvvv vex))
                          (mask-register rm)))
                   ((:kk :kk-imm)
                    (when memory (decode-fail))
                    (append (list opcode-symbol (mask-register reg) (mask-register rm))
                            immediate))
                   (:k-load
                    (list opcode-symbol (mask-register reg) (or memory (mask-register rm))))
                   (:k-store
                    (unless memory (decode-fail))
                    (list opcode-symbol memory (mask-register reg)))
                   (:k-from-gpr
                    (when memory (decode-fail))
                    (list opcode-symbol (mask-register reg) (register-for k-gpr-width rm)))
                   (:gpr-from-k
                    (when memory (decode-fail))
                    (list opcode-symbol (register-for k-gpr-width reg) (mask-register rm)))
                   (:load-xmm0
                    (list opcode-symbol vreg vrm :xmm0))
                   (:vec-from-mmx
                    (when vex (decode-fail))
                    (list opcode-symbol vreg (or memory (register-for :mmword (logand rm 7)))))
                   (:mmx-from-vec
                    (when vex (decode-fail))
                    (list opcode-symbol (register-for :mmword (logand reg 7)) vrm))
                   (:vec-from-k
                    (when memory (decode-fail))
                    (list opcode-symbol vreg (mask-register rm)))
                   (:k-from-vec
                    (when memory (decode-fail))
                    (list opcode-symbol (mask-register reg) vrm))
                   ((:gather :scatter :prefetch)
                    (when (and evex? (or (= 1 (vex-b vex)) (= 1 (vex-z vex))
                                         (= 0 (vex-aaa vex))))
                      (decode-fail))
                    (when (and (eq form :prefetch) (/= 2 (vex-l vex))) (decode-fail))
                    (let ((data (register-for (first vsib)
                                              (+ reg (if evex? (* 16 (vex-r-prime vex)) 0)))))
                      (case form
                        (:prefetch (list opcode-symbol memory))
                        (:scatter (list opcode-symbol memory data))
                        (t (append (list opcode-symbol data memory)
                                   (and (not evex?)
                                        (list (register-for (first vsib) (vex-vvvv vex)))))))))))
               (decorations (and evex?
                                 (evex-decorations context opcode-symbol memory
                                                   (evex-element-bytes context tuple)))))
          (when (and evex? (member (symbol-name opcode-symbol) *complex-multiply-names*
                                   :test #'string=)
                     (or (equal vreg vrm) (equal vreg (first nds))))
            (decode-fail))
          (if decorations
              (append instruction (list (cons :evex decorations)))
              instruction))))))

(defun decode-bmi! (context map opcode)
  "VEX-encoded general-purpose instructions (BMI1, BMI2)."
  (let* ((vex (context-vex context))
         (key (prefix-key context))
         (width (if (= 1 (rex-w context)) :qword :dword)))
    (unless (= 0 (vex-l vex)) (decode-fail))
    (multiple-value-bind (reg rm memory) (decode-modrm! context)
      (let ((r (register-for width reg))
            (v (register-for width (vex-vvvv vex)))
            (m (or memory (register-for width rm))))
        (cond
          ((= map 3)
           (unless (and (eq key :f2) (= 0 (vex-vvvv vex))) (decode-fail))
           (list 'rorx r m (fetch-unsigned! (context-cursor context) 1)))
          ((= opcode #xF2)
           (unless (eq key :none) (decode-fail))
           (list 'andn r v m))
          ((= opcode #xF3)
           (unless (eq key :none) (decode-fail))
           (list (case (logand reg 7) (1 'blsr) (2 'blsmsk) (3 'blsi) (t (decode-fail))) v m))
          ((= opcode #xF6)
           (unless (eq key :f2) (decode-fail))
           (list 'mulx r v m))
          ((= opcode #xF5)
           (case key
             (:none (list 'bzhi r m v))
             (:f3 (list 'pext r v m))
             (:f2 (list 'pdep r v m))
             (t (decode-fail))))
          (t
           (case key
             (:none (list 'bextr r m v))
             (:f3 (list 'sarx r m v))
             (:66 (list 'shlx r m v))
             (:f2 (list 'shrx r m v)))))))))

(defun decode-cmpxadd! (context opcode)
  (let* ((vex (context-vex context))
         (width (if (= 1 (rex-w context)) :qword :dword)))
    (unless (and (= 0 (vex-l vex)) (= 1 (vex-pp vex))) (decode-fail))
    (multiple-value-bind (reg rm memory) (decode-modrm! context)
      (declare (ignore rm))
      (unless memory (decode-fail))
      (list (intern (format nil "CMP~AXADD"
                            (nth (- opcode #xE0)
                                 '("O" "NO" "B" "AE" "E" "NE" "BE" "A"
                                   "S" "NS" "P" "NP" "L" "GE" "LE" "G")))
                    "LAP")
            memory
            (register-for width reg)
            (register-for width (vex-vvvv vex))))))

(defun decode-vex-mxcsr! (context)
  (let ((vex (context-vex context)))
    (unless (and (= 0 (vex-pp vex)) (= 0 (vex-vvvv vex)) (= 0 (vex-l vex))) (decode-fail))
    (multiple-value-bind (reg rm memory) (decode-modrm! context)
      (declare (ignore rm))
      (unless memory (decode-fail))
      (case (logand reg 7)
        (2 (list 'vldmxcsr :dword memory))
        (3 (list 'vstmxcsr :dword memory))
        (t (decode-fail))))))

(defun decode-vex! (cursor byte start &optional segment)
  (when (= byte #x62)
    (return-from decode-vex! (decode-evex! cursor start segment)))
  (let (r x b w map vvvv l pp)
    (if (= byte #xC5)
        (let ((b1 (fetch-byte! cursor)))
          (setf r (if (logbitp 7 b1) 0 1) x 0 b 0 w 0 map 1
                vvvv (logxor 15 (ldb (byte 4 3) b1))
                l (ldb (byte 1 2) b1)
                pp (ldb (byte 2 0) b1)))
        (let* ((b1 (fetch-byte! cursor))
               (b2 (fetch-byte! cursor)))
          (setf r (if (logbitp 7 b1) 0 1)
                x (if (logbitp 6 b1) 0 1)
                b (if (logbitp 5 b1) 0 1)
                map (ldb (byte 5 0) b1)
                w (ldb (byte 1 7) b2)
                vvvv (logxor 15 (ldb (byte 4 3) b2))
                l (ldb (byte 1 2) b2)
                pp (ldb (byte 2 0) b2))))
    (unless (member map '(1 2 3)) (decode-fail))
    (let ((opcode (fetch-byte! cursor))
          (context (make-context cursor
                                 (logior #x40 (ash w 3) (ash r 2) (ash x 1) b)
                                 nil nil (make-vex map vvvv l pp) start segment)))
      (values (cond ((and (= map 1) (= opcode #x77))
                     (unless (and (= pp 0) (= vvvv 0)) (decode-fail))
                     (list (if (= l 0) 'vzeroupper 'vzeroall)))
                    ((and (= map 2) (<= #xE0 opcode #xEF))
                     (decode-cmpxadd! context opcode))
                    ((and (= map 1) (= opcode #xAE))
                     (decode-vex-mxcsr! context))
                    ((or (and (= map 2) (member opcode '(#xF2 #xF3 #xF5 #xF6 #xF7)))
                         (and (= map 3) (= opcode #xF0)))
                     (decode-bmi! context map opcode))
                    ((decode-vex-special! context map opcode))
                    (t (decode-vector-op! context map opcode)))
              nil))))

(defun disassemble (bytes &optional (offset 0) (end (length bytes)))
  "Disassemble BYTES from OFFSET up to END, returning a list of LAP items."
  (let ((cursor (make-cursor bytes offset end))
        (items '())
        (targets '()))
    (loop while (< (cursor-position cursor) end)
          do (let ((start (cursor-position cursor)))
               (multiple-value-bind (instruction target)
                   (handler-case (decode-instruction! cursor)
                     (decode-failure ()
                       (setf (cursor-position cursor) (1+ start))
                       (values (list :data :byte (aref bytes start)) nil)))
                 (when target (push target targets))
                 (push (cons start instruction) items))))
    (let ((result '()))
      (dolist (item items)
        (push (cdr item) result)
        (when (member (car item) targets)
          (push (list :label (label-for (car item))) result)))
      (when (member end targets)
        (return-from disassemble
          (append result (list (list :label (label-for end))))))
      result)))
