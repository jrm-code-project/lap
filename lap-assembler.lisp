;;; -*- mode: lisp; -*-

;;; Two-pass x86-64 assembler for LAP (see lap-grammar.md).
;;;
;;; (assemble program &key origin) => byte vector, label alist
;;; (assemble-to-file program pathname &key origin if-exists) => pathname, label alist
;;;
;;; Encodings come from the templates derived from the disassembler (see
;;; lap-assembler-table.lisp).  Pass 1 lays the program out: it encodes every item
;;; against the label addresses of the previous round until the addresses stop
;;; changing.  Branch sizes can only grow from round to round, so this terminates.
;;; An item whose encoding depends on no address is encoded once, and after the first
;;; round a sequence of them costs one step.  Pass 2 copies the bytes together and
;;; stores the relative displacements.

(in-package "LAP")

(define-condition assembly-error (error)
  ((message :initarg :message :reader get-message))
  (:report (lambda (condition stream) (write-string (get-message condition) stream))))

(defun assembly-failure (control &rest arguments)
  (error 'assembly-error :message (apply #'format nil control arguments)))

;;; Integer expressions and program-local definitions

(defun eval-constant (form)
  "Evaluate an integer expression. LISP-VALUE executes trusted host Lisp code."
  (cond ((integerp form) form)
        ((symbol-value-form? form)
         (unless (and (consp (rest form)) (null (cddr form)) (symbolp (second form)))
           (assembly-failure "Expected a single symbol in SYMBOL-VALUE: ~S" form))
         (let ((name (second form)))
           (unless (boundp name)
             (assembly-failure "Host Lisp symbol ~S is unbound" name))
           (let ((value (cl:symbol-value name)))
             (unless (integerp value)
               (assembly-failure "Host Lisp symbol ~S has non-integer value ~S" name value))
             value)))
        ((lisp-value-form? form)
         (unless (and (consp (rest form)) (null (cddr form)))
           (assembly-failure "Malformed LISP-VALUE form: ~S" form))
         (let ((result (cl:eval (second form))))
           (unless (integerp result)
             (assembly-failure "LISP-VALUE expression ~S did not return an integer: ~S"
                               (second form) result))
           result))
        ((constant-name? form)
         (or (gethash form *assembler-constants*)
             (assembly-failure "Undefined constant ~S" form)))
        ((and (consp form) (constant-operator? (first form)) (proper-list-p form))
         (let* ((arguments (mapcar #'eval-constant (rest form)))
                (value (handler-case (apply (first form) arguments)
                         (error (condition)
                           (assembly-failure "Bad constant expression ~S: ~A" form condition)))))
           (unless (integerp value)
             (assembly-failure "Non-integer constant expression ~S" form))
           value))
        (t (assembly-failure "Unsupported constant expression ~S" form))))

(defun define-lap-constant (name form)
  "Bind NAME to the integer value of FORM in the current constant environment."
  (unless (constant-name? name)
    (assembly-failure "Bad constant name ~S" name))
  (setf (gethash name *assembler-constants*) (eval-constant form)))

(defmacro deflapconstant (name value-form)
  "Define a global LAP constant using a literal assembler expression."
  `(define-lap-constant ',name ',value-form))

(defun def-directive? (item)
  "Recognize DEF and EQU independently of the source package."
  (and (consp item) (or (named? (first item) "DEF") (named? (first item) "EQU"))))

;;; Symbol and operand aliases

(defvar *assembler-aliases* (make-hash-table :test #'eq)
  "Global alias targets, dynamically copied during program expansion.")

(defmacro deflapalias (name target-form)
  "Define a global LAP alias for a literal register, symbol or operand form."
  (check-type name symbol)
  `(setf (gethash ',name *assembler-aliases*) ',target-form))

(defun alias-directive? (item)
  "Recognize ALIAS independently of the source package."
  (and (consp item) (named? (first item) "ALIAS")))

(defun substitute-aliases (form &optional (alias-table *assembler-aliases*))
  "Resolve aliases throughout FORM without modifying it. Reject circular targets."
  (let walk ((term form) (path nil))
    (cond ((or (lisp-value-form? term) (symbol-value-form? term)) term)
          ((consp term) (mapcar (rcurry #'walk path) term))
          ((symbolp term)
           (multiple-value-bind (target found?) (gethash term alias-table)
             (cond ((not found?) term)
                   ((member term path) (assembly-failure "Circular alias involving ~S" term))
                   (t (walk target (cons term path))))))
          (t term))))

;;; User assembly macros

(defvar *lap-macros* (make-hash-table :test #'eq)
  "Maps macro names to expanders accepting a LAP item and an environment.")

(defmacro deflapmacro (name lambda-list &body body)
  "Define a LAP macro returning an item, a sequence of items, or NIL."
  (with-gensyms (item env)
    `(progn
       (setf (gethash ',name *lap-macros*)
             (lambda (,item ,env)
               (declare (ignore ,env))
               (destructuring-bind ,lambda-list (rest ,item)
                 ,@body)))
       ',name)))

(defun lap-macro? (symbol)
  "Return true if SYMBOL names a registered LAP macro."
  (nth-value 1 (gethash symbol *lap-macros*)))

(defun lap-macroexpand-1 (item &optional env)
  "Return the one-step expansion of ITEM and whether expansion occurred."
  (let ((expander (and (consp item) (gethash (first item) *lap-macros*))))
    (if expander
        (values (funcall expander item env) t)
        (values item nil))))

(defun lap-macroexpand-item (item &optional env)
  "Return a fresh list of the fully expanded items produced by ITEM."
  (multiple-value-bind (expansion expanded?) (lap-macroexpand-1 item env)
    (cond ((and (consp expansion) (member (first expansion) '(:splice :progn)))
           (mapcan (rcurry #'lap-macroexpand-item env) (rest expansion)))
          ((not expanded?) (list item))
          ((null expansion) nil)
          ((and (consp expansion) (consp (first expansion)))
           (mapcan (rcurry #'lap-macroexpand-item env) expansion))
          (t (lap-macroexpand-item expansion env)))))

(defun expand-lap-macros (program &optional env)
  "Expand macros, then resolve program-wide aliases before splitting sections."
  (let* ((*assembler-aliases* (copy-hash-table *assembler-aliases*))
         (items (mapcan (rcurry #'lap-macroexpand-item env) program)))
    (dolist (item items)
      (when (alias-directive? item)
        (let ((entry (normalize-item item)))
          (setf (gethash (second entry) *assembler-aliases*) (third entry)))))
    (if (zerop (hash-table-count *assembler-aliases*))
        items
        (mapcar (lambda (item)
                  (cond ((alias-directive? item) item)
                        ((def-directive? item)
                         (let ((entry (normalize-item item)))
                           (list :def (second entry) (substitute-aliases (third entry)))))
                        (t (substitute-aliases item))))
                items))))

(defvar *assembler-defined* (make-hash-table :test #'eq)
  "Maps the labels defined by the program being assembled to their cells.  The CAR of a cell is the
address computed by the previous layout round, or NIL in the first one; the CDR is this round's.")

(defvar *assembler-pc* 0
  "Address of the item being encoded.")

(defvar *layout-dependent* nil
  "Set by LABEL-VALUE when an encoding depends on addresses in this layout round.")

(defvar *pic-mode* t
  "When true, bare label memory references become RIP-relative and constructs that
embed absolute label addresses are rejected.")

(defvar *assembler-externs* (make-hash-table :test #'eq)
  "Maps labels with fixed addresses supplied by the caller (for example import address slots) to
cells whose CAR is the address.")

(defvar *assembler-relocatable* nil
  "When true, references to labels the program does not define (and absolute references
to its own labels) are left for a linker: the addend is stored in the code and the
relocation is recorded as (offset label kind), KIND being :rel32, :addr32 or :addr64.")

(defun relocation-needed? (fixup-kind label)
  (and *assembler-relocatable*
       (or (not (gethash label *assembler-defined*))
           (member fixup-kind (quote (:abs-disp :abs-imm))))))

(defun label-cell (label)
  "The cell that holds the address of LABEL."
  (or (gethash label *assembler-externs*)
      (gethash label *assembler-defined*)
      (assembly-failure "Undefined label ~S" label)))

(defun label-value (label)
  (setf *layout-dependent* t)
  (or (car (label-cell label)) *assembler-pc*))

;;; Memory operands

(defstruct (effective-address (:constructor make-effective-address
                                  (&key base index scale displacement label segment)))
  (base nil :read-only t)
  (index nil :read-only t)
  (scale 1 :read-only t)
  (displacement 0 :read-only t)
  (label nil :read-only t)
  (segment nil :read-only t))

(defun vector-register? (register)
  (and (member (register-width register) '(:xmmword :ymmword :zmmword)) t))

(defun stack-pointer? (register)
  (member register '(:rsp :esp)))

(defun parse-memory (memory)
  (let* ((parts (cdr memory))
         (segment (and (segment-register? (first parts)) (first parts)))
         (expression (if segment (second parts) (first parts)))
         (terms '())
         (displacement 0)
         (label nil))
    (labels ((fail ()
               (assembly-failure "Bad memory operand ~S" memory))
             (walk (term sign)
               (cond ((constant-form? term) (incf displacement (* sign (eval-constant term))))
                     ((and term (symbolp term) (register? term))
                      (when (minusp sign) (fail))
                      (push (cons term 1) terms))
                     ((label? term)
                      (when (or (minusp sign) label) (fail))
                      (setf label term))
                     ((and (consp term) (eq (car term) '+))
                      (dolist (sub (cdr term)) (walk sub sign)))
                     ((and (consp term) (eq (car term) '-))
                      (if (cddr term)
                          (progn (walk (second term) sign)
                                 (dolist (sub (cddr term)) (walk sub (- sign))))
                          (walk (second term) (- sign))))
                     ((and (consp term) (eq (car term) '*))
                      (let* ((a (second term))
                             (b (third term))
                             (register (if (register? a) a b))
                             (scale (eval-constant (if (register? a) b a))))
                        (unless (and (= (length term) 3) (register? register)
                                     (member scale '(1 2 4 8))
                                     (plusp sign))
                          (fail))
                        (push (cons register scale) terms)))
                     (t (fail)))))
      (walk expression 1)
      (let* ((terms (nreverse terms))
             (indexed (remove-if-not (lambda (term)
                                       (or (> (cdr term) 1) (vector-register? (car term))))
                                     terms))
             (plain (remove-if (lambda (term)
                                 (or (> (cdr term) 1) (vector-register? (car term))))
                               terms))
             (base nil)
             (index nil)
             (scale 1))
        (when (cdr indexed) (fail))
        (cond (indexed
               (when (cdr plain) (fail))
               (setf base (car (first plain))
                     index (car (first indexed))
                     scale (cdr (first indexed))))
              ((null (cdr (cdr plain)))
               (let ((first (car (first plain)))
                     (second (car (second plain))))
                 (cond ((null second) (setf base first))
                       ((stack-pointer? second) (setf base second index first))
                       (t (setf base first index second)))))
              (t (fail)))
        (when (and index (stack-pointer? index))
          (if (and (null base) (= scale 1))
              (setf base index
                    index nil)
              (fail)))
        (when (and *pic-mode* label (null base) (null index))
          (setf base :rip))
        (when (and index (member index '(:rip :eip))) (fail))
        (when (and (member base '(:rip :eip)) index) (fail))
        (flet ((address-width (register)
                 (and register (not (vector-register? register)) (register-width register))))
          (let ((base-width (address-width base))
                (index-width (address-width index)))
            (when (and base-width index-width (not (eq base-width index-width))) (fail))
            (unless (member (or base-width index-width) '(nil :qword :dword)) (fail))))
        (make-effective-address :base base :index index :scale scale
                                :displacement displacement :label label :segment segment)))))

(defun address-32? (address)
  (or (eq (effective-address-base address) :eip)
      (and (effective-address-base address)
           (not (eq (effective-address-base address) :rip))
           (eq (register-width (effective-address-base address)) :dword))
      (and (effective-address-index address)
           (not (vector-register? (effective-address-index address)))
           (eq (register-width (effective-address-index address)) :dword))))

(defun address-absolute? (address)
  (and (null (effective-address-base address))
       (null (effective-address-index address))
       (null (effective-address-label address))))

(defstruct (memory-encoding (:constructor make-memory-encoding
                                (&key mod rm sib disp-size base-index index-index fixup)))
  (mod 0 :read-only t)
  (rm 0 :read-only t)
  (sib nil :read-only t)
  (disp-size 0 :read-only t)
  (base-index nil :read-only t)
  (index-index nil :read-only t)
  (fixup nil :read-only t))

(defun scaled-displacement? (displacement factor)
  (and (zerop (mod displacement factor))
       (<= -128 (/ displacement factor) 127)))

(defun encode-memory (address factor)
  (let* ((base (effective-address-base address))
         (index (effective-address-index address))
         (scale-bits (ecase (effective-address-scale address) (1 0) (2 1) (4 2) (8 3)))
         (displacement (effective-address-displacement address))
         (label (effective-address-label address))
         (index-index (and index (register-index index))))
    (cond
      ((member base '(:rip :eip))
       (make-memory-encoding :mod 0 :rm 5 :disp-size 4 :fixup (and label :rip)))
      ((null base)
       (make-memory-encoding :mod 0 :rm 4
                             :sib (logior (ash scale-bits 6)
                                          (ash (if index (logand index-index 7) 4) 3)
                                          5)
                             :disp-size 4 :index-index index-index
                             :fixup (and label :abs-disp)))
      (t
       (let* ((base-index (register-index base))
              (low (logand base-index 7))
              (sib? (or index (= low 4)))
              (mod (cond (label 2)
                         ((and (zerop displacement) (/= low 5)) 0)
                         ((scaled-displacement? displacement factor) 1)
                         (t 2))))
         (make-memory-encoding
          :mod mod :rm (if sib? 4 low)
          :sib (and sib? (logior (ash scale-bits 6)
                                 (ash (if index (logand index-index 7) 4) 3)
                                 low))
          :disp-size (ecase mod (0 0) (1 1) (2 4))
          :base-index base-index :index-index index-index
          :fixup (and label :abs-disp)))))))

;;; Immediates

(defun signed-fits? (value size)
  (let ((bits (* 8 size)))
    (<= (- (ash 1 (1- bits))) value (1- (ash 1 (1- bits))))))

(defun key-operand-bytes (key)
  "Width in bytes of the operation described by the shape KEY (4 when unknown)."
  (dolist (class (cdr key) 4)
    (let ((width (cond ((size-keyword? class) class)
                       ((and (consp class) (eq (car class) :r)) (second class)))))
      (when width
        (return (or (ignore-errors (width-bytes width)) 4))))))

(defun immediate-fits? (value size signed? key)
  "True if VALUE can be a SIZE-byte immediate of an instruction with the shape KEY.  An immediate
that the processor sign-extends to a wider operand must be in the signed range."
  (or (signed-fits? value size)
      (and (<= 0 value (1- (ash 1 (* 8 size))))
           (not (and signed? (< size (key-operand-bytes key)))))))

(defun store-little-endian! (bytes start size value)
  "Store the low SIZE bytes of the integer VALUE into the octet vector BYTES at START."
  (dotimes (i size)
    (setf (aref bytes (+ start i)) (ldb (byte 8 (* 8 i)) value))))

(defun segment-prefix-byte (segment)
  (ecase segment (:es #x26) (:cs #x2E) (:ss #x36) (:ds #x3E) (:fs #x64) (:gs #x65)))

(defparameter *wrapper-prefix-bytes*
  '(("LOCK" . #xF0) ("REP" . #xF3) ("REPE" . #xF3) ("REPZ" . #xF3) ("REPNE" . #xF2)
    ("REPNZ" . #xF2) ("BND" . #xF2) ("ADDR32" . #x67) ("NOTRACK" . #x3E)
    ("XACQUIRE" . #xF2) ("XRELEASE" . #xF3)))

(defun wrapper-prefix-byte (name)
  (and (symbolp name) name
       (cdr (assoc (symbol-name name) *wrapper-prefix-bytes* :test #'string-equal))))

;;; Template matching

(defun label-immediate? (operand)
  (and (consp operand) (eq (car operand) :offset)))

(defun role-fits? (role operand template)
  (ecase (first role)
    ((:fixed) (eq operand (second role)))
    ((:const) (equal operand (second role)))
    ((:imm)
     (cond ((integerp operand)
            (immediate-fits? operand (second role) (third role) (template-key template)))
           ((label-immediate? operand) (>= (second role) 4))
           (t nil)))
    ((:rel) (and (label? operand) (not (register? operand))))
    ((:moffs) (and (effective-address-p operand)
                   (address-absolute? operand)))
    ((:reg :vvvv :is4 :opreg) (not (effective-address-p operand)))
    ((:rm) (eq (template-mode template) (if (effective-address-p operand) :mem :reg)))
    ((:is4-low) (and (integerp operand) (<= 0 operand 15)))))

(defun template-fits? (template operands)
  "True if there is an operand for each role of TEMPLATE, and each can play its role."
  (let next ((roles (template-roles template))
             (remaining operands)
             (memory nil))
    (cond ((and (consp roles) (consp remaining))
           (let ((operand (first remaining)))
             (and (role-fits? (first roles) operand template)
                  (next (rest roles) (rest remaining)
                        (or memory (and (effective-address-p operand) operand))))))
          ((or roles remaining) nil)
          (t
           (let ((index (and memory (effective-address-index memory))))
             (eq (template-vsib template)
                 (and index (vector-register? index) (register-width index))))))))

;;; Encoding one instruction with one template

(defun element-bytes (size)
  (ecase size (:word 2) (:dword 4) (:qword 8)))

(defun bit-of (value bit)
  (if (and value (logbitp bit value)) 1 0))

(defun build-instruction (template operands decoration prefixes &optional limit)
  "The bytes of the instruction at *ASSEMBLER-PC*, or NIL when an operand does not reach.
Also return NIL, without building anything, when the encoding is not shorter than LIMIT.
The second value lists the relocations for a linker; the third is the offset of the displacement
of a RIP-relative memory operand that names a label."
  (let* ((roles (template-roles template))
         (kind (template-kind template))
         (reg nil) (rm nil) (memory nil) (vvvv nil) (is4? nil) (is4 0) (is4-low 0) (opreg nil)
         (rex-needed? nil) (high-byte? nil) (addr32? nil)
         (area-size 0))
    (flet ((note (register)
             (cond ((member register '(:spl :bpl :sil :dil)) (setf rex-needed? t))
                   ((member register *legacy-high-byte-registers*) (setf high-byte? t)))
             (register-index register)))
      (loop for role in roles
            for operand in operands
            do (ecase (first role)
                 ((:fixed :const) (when (and operand (symbolp operand)) (note operand)))
                 (:reg (setf reg (note operand)))
                 (:vvvv (setf vvvv (note operand)))
                 (:is4 (setf is4? t is4 (note operand)))
                 (:is4-low (setf is4? t is4-low operand))
                 (:opreg (setf opreg (note operand)))
                 (:rm (if (effective-address-p operand)
                          (setf memory operand)
                          (setf rm (note operand))))
                 ((:imm :rel :moffs)
                  (when (and (eq (first role) :moffs) (= (second role) 4)) (setf addr32? t))
                  (setf area-size (max area-size (+ (second role) (fourth role))))))))
    (when is4? (setf area-size (max area-size 1)))
    (when (and memory (address-32? memory)) (setf addr32? t))
    (let* ((evex? (eq kind :evex))
           (broadcast (getf decoration :broadcast))
           (rounding (getf decoration :rounding))
           (sae (getf decoration :sae))
           (mask (getf decoration :mask))
           (zero? (getf decoration :zero))
           (factor (if broadcast (element-bytes broadcast) (template-disp8 template)))
           (encoding (and memory (encode-memory memory factor)))
           (w (template-w template))
           (r3 (bit-of reg 3))
           (r4 (bit-of reg 4))
           (b3 (cond (opreg (bit-of opreg 3))
                     (rm (bit-of rm 3))
                     (encoding (bit-of (memory-encoding-base-index encoding) 3))
                     (t 0)))
           (x3 (cond (encoding (bit-of (memory-encoding-index-index encoding) 3))
                     (rm (if evex? (bit-of rm 4) 0))
                     (t 0)))
           (v-index (or vvvv 0))
           (v4 (if (and encoding evex? (template-vsib template))
                   (bit-of (memory-encoding-index-index encoding) 4)
                   (bit-of vvvv 4))))
      (when (and decoration (not evex?))
        (assembly-failure "Decoration ~S is only valid on EVEX instructions" decoration))
      (when (and broadcast (not memory))
        (assembly-failure "Broadcast needs a memory operand"))
      (when (and (or rounding sae) memory)
        (assembly-failure "Rounding and SAE need register operands"))
      (let* ((segment (and memory (effective-address-segment memory)))
             (mode (template-mode template))
             (sib (and encoding (memory-encoding-sib encoding)))
             (disp-size (if encoding (memory-encoding-disp-size encoding) 0))
             (disp-fixup (and encoding (memory-encoding-fixup encoding)))
             (stored-displacement
               (if (or disp-fixup (zerop disp-size))
                   0
                   (let* ((displacement (effective-address-displacement memory))
                          (stored (if (= disp-size 1) (/ displacement factor) displacement)))
                     (unless (signed-fits? stored disp-size)
                       (assembly-failure "Displacement ~D out of range" displacement))
                     stored)))
             (map (template-map template))
             (lead (template-lead template))
             (rex-bits (logior (ash w 3) (ash r3 2) (ash x3 1) b3))
             (rex? (or (plusp rex-bits) rex-needed?))
             (vex2? (and (eq kind :vex) (= map 1) (= w 0) (= x3 0) (= b3 0)))
             (addr32? (and addr32? (not (member #x67 prefixes))))
             (tail-start (+ (length prefixes) (if segment 1 0) (if addr32? 1 0)
                            (ecase kind
                              (:legacy (+ (length lead) (if rex? 1 0) (if (zerop map) 1 (if (= map 1) 2 3))))
                              (:vex (if vex2? 3 4))
                              (:evex 5))))
             (disp-start (+ tail-start (if mode 1 0) (if sib 1 0)))
             (area-start (+ disp-start disp-size))
             (total (+ area-start area-size)))
        (when (and (eq kind :legacy) rex? high-byte?)
          (assembly-failure "AH/CH/DH/BH cannot be used with a REX prefix"))
        (when (and limit (>= total limit))
          (return-from build-instruction nil))
        (let ((bytes (make-array total :element-type '(unsigned-byte 8) :initial-element 0))
              (position 0)
              (records '()))
          (flet ((emit (byte)
                   (setf (aref bytes position) byte)
                   (incf position))
                 ;; False when the label is out of reach.
                 (fix (fixup-kind offset size label addend signed?)
                   (when (and *pic-mode* (member fixup-kind '(:abs-disp :abs-imm)))
                     (assembly-failure "Position-independent code violation: label ~S cannot be resolved as ~A. Use (@ (+ :RIP ~S)) or LEA with RIP-relative addressing instead."
                                       label
                                       (if (eq fixup-kind :abs-disp)
                                           "an absolute displacement"
                                           "an absolute immediate")
                                       label))
                   (cond
                     ((relocation-needed? fixup-kind label)
                      (unless (and (eq fixup-kind :rel) (/= size 4))
                        (store-little-endian! bytes offset size
                                              (if (member fixup-kind '(:rel :rip))
                                                  (- addend (- total (+ offset size)))
                                                  addend))
                        (push (list offset label
                                    (cond ((member fixup-kind '(:rel :rip)) :rel32)
                                          ((= size 8) :addr64)
                                          (t :addr32)))
                              records)
                        t))
                     (t
                      (let* ((target (+ (label-value label) addend))
                             (value (if (member fixup-kind '(:rel :rip))
                                        (- target (+ *assembler-pc* total))
                                        target)))
                        (when (and (eq fixup-kind :rip) (not (signed-fits? value 4)))
                          (assembly-failure "RIP-relative displacement ~D to label ~S does not fit in a signed 32-bit offset"
                                            value label))
                        (when (if (eq fixup-kind :abs-imm)
                                  (immediate-fits? value size signed? (template-key template))
                                  (signed-fits? value size))
                          (store-little-endian! bytes offset size value)
                          t))))))
            (dolist (prefix prefixes) (emit prefix))
            (when segment (emit (segment-prefix-byte segment)))
            (when addr32? (emit #x67))
            (ecase kind
              (:legacy
               (dolist (byte lead) (emit byte))
               (when rex? (emit (logior #x40 rex-bits)))
               (unless (zerop map) (emit #x0F))
               (ecase map ((0 1) nil) (2 (emit #x38)) (3 (emit #x3A)))
               (emit (+ (template-opcode template) (if opreg (logand opreg 7) 0))))
              (:vex
               (let ((payload (logior (ash (logxor 15 (logand v-index 15)) 3)
                                      (ash (template-l template) 2) lead)))
                 (cond (vex2?
                        (emit #xC5)
                        (emit (logior (ash (- 1 r3) 7) payload)))
                       (t
                        (emit #xC4)
                        (emit (logior (ash (- 1 r3) 7) (ash (- 1 x3) 6) (ash (- 1 b3) 5) map))
                        (emit (logior (ash w 7) payload)))))
               (emit (template-opcode template)))
              (:evex
               (emit #x62)
               (emit (logior (ash (- 1 r3) 7) (ash (- 1 x3) 6) (ash (- 1 b3) 5)
                             (ash (- 1 r4) 4) map))
               (emit (logior (ash w 7) (ash (logxor 15 (logand v-index 15)) 3) 4 lead))
               (emit (logior (if zero? #x80 0)
                             (ash (if rounding
                                      (position rounding '(:rn :rd :ru :rz))
                                      (template-l template))
                                  5)
                             (if (or broadcast rounding sae) #x10 0)
                             (ash (- 1 v4) 3)
                             (if mask (register-index mask) 0)))
               (emit (template-opcode template))))
            (when mode
              (let ((modrm-reg (logand (or reg (template-reg-field template) 0) 7)))
                (emit (if encoding
                          (logior (ash (memory-encoding-mod encoding) 6) (ash modrm-reg 3)
                                  (memory-encoding-rm encoding))
                          (logior #xC0 (ash modrm-reg 3)
                                  (logand (or rm (template-rm-field template) 0) 7))))))
            (when sib (emit sib))
            (unless (or disp-fixup (zerop disp-size))
              (store-little-endian! bytes disp-start disp-size stored-displacement))
            (when is4?
              (setf (aref bytes area-start)
                    (logior (ash (logand is4 15) 4) (logand is4-low 15))))
            (loop for role in roles
                  for operand in operands
                  do (when (member (first role) '(:imm :rel :moffs))
                       (destructuring-bind (role-kind size signed? offset) role
                         (let ((start (+ area-start offset)))
                           (cond ((eq role-kind :moffs)
                                  (store-little-endian! bytes start size
                                                        (effective-address-displacement operand)))
                                 ((eq role-kind :rel)
                                  (unless (fix :rel start size operand 0 t)
                                    (return-from build-instruction nil)))
                                 ((integerp operand)
                                  (store-little-endian! bytes start size operand))
                                 ((not (fix :abs-imm start size (second operand) 0 signed?))
                                  (return-from build-instruction nil)))))))
            (when disp-fixup
              (unless (fix disp-fixup disp-start 4 (effective-address-label memory)
                           (effective-address-displacement memory) t)
                (return-from build-instruction nil))))
          (values bytes records (and (eq disp-fixup :rip) disp-start)))))))

;;; Choosing among the templates

(defun lookup-candidates (key)
  "A list of (shape-key . templates) for the instruction NAME with operand shape KEY."
  (ensure-templates!)
  (let ((exact (gethash key *templates*)))
    (if exact
        (list (cons key exact))
        (let ((sizes (remove-if-not #'size-keyword? (cdr key))))
          (loop for candidate in (gethash (bare-key key) *bare-templates*)
                when (every (lambda (size) (member size (cdr candidate))) sizes)
                  collect (cons candidate (gethash candidate *templates*)))))
    ))

(defun parse-operand (operand)
  (cond ((memory-form? operand) (parse-memory operand))
        ((constant-form? operand) (eval-constant operand))
        (t operand)))

(defun resolve-opcode (name)
  ;; the template tables intern the opcode symbols of every instruction the disassembler knows
  (ensure-templates!)
  (or (and (symbolp name) name
           (find-symbol (string-upcase (symbol-name name)) "LAP"))
      (assembly-failure "Bad instruction name ~S" name)))

(defun relative-reference (template operands size displacement-offset only-shape?)
  "Describe the only address in an instruction of SIZE bytes, as (offset width label addend) of a
displacement from its end, when another address could not call for another encoding: a branch of a
single shape, or a RIP-relative memory operand, whose displacement is at DISPLACEMENT-OFFSET."
  (let ((roles (template-roles template)))
    (cond ((and only-shape? (null (rest roles)) (eq (first (first roles)) :rel))
           (let ((width (second (first roles))))
             (list (- size width) width (first operands) 0)))
          ((and displacement-offset
                (notany (lambda (operand)
                          (or (label-immediate? operand)
                              (and (label? operand) (not (register? operand)))))
                        operands))
           (let ((memory (find-if #'effective-address-p operands)))
             (list displacement-offset 4 (effective-address-label memory)
                   (effective-address-displacement memory)))))))

(defun assemble-instruction (item floor)
  "Select the shortest encoding. Returns its bytes, its relocations and its RELATIVE-REFERENCE."
  (let ((prefixes '())
        (current item))
    (loop while (and (consp current) (wrapper-prefix-byte (car current)))
          do (unless (and (consp (cdr current)) (null (cddr current)))
               (assembly-failure "Bad prefixed instruction ~S" item))
             (push (wrapper-prefix-byte (car current)) prefixes)
             (setf current (second current)))
    (setf prefixes (nreverse prefixes))
    (unless (consp current)
      (assembly-failure "Bad instruction ~S" item))
    (let ((name (resolve-opcode (car current))))
      (multiple-value-bind (operands decoration) (strip-decoration (cdr current))
        (let* ((key (shape-key name operands))
               (parsed (remove-if #'size-keyword? (mapcar #'parse-operand operands)))
               (candidates (lookup-candidates key))
               (best nil)
               (best-template nil)
               (best-offset nil)
               (best-records nil)
               (keys '())
               (errors '()))
          (dolist (entry candidates)
            (dolist (template (cdr entry))
              (when (template-fits? template parsed)
                (handler-case
                    ;; Once a shape has an encoding, only a shorter one of that shape matters.
                    (multiple-value-bind (bytes records offset)
                        (build-instruction template parsed decoration prefixes
                                           (and (member (car entry) keys :test #'eq)
                                                (length best)))
                      (when (and bytes (>= (length bytes) floor))
                        (pushnew (car entry) keys :test #'equal)
                        (when (or (null best) (< (length bytes) (length best)))
                          (setf best bytes
                                best-records records
                                best-template template
                                best-offset offset))))
                  (assembly-error (condition) (push condition errors))))))
          (cond ((null best)
                 (if errors
                     (error (car (last errors)))
                     (assembly-failure "No encoding for ~S" item)))
                ((cdr keys)
                 (assembly-failure "Ambiguous operand size in ~S; add a size keyword" item))
                (t (values best best-records
                           (relative-reference best-template parsed (length best) best-offset
                                               (null (rest candidates)))))))))))

;;; Data and directives

(defun data-bytes (item)
  (destructuring-bind (size &rest values) (cdr item)
    (when (eq size :zero)
      (let ((count (and (= (length values) 1) (eval-constant (first values)))))
        (unless (and count (>= count 0))
          (assembly-failure "Bad data directive ~S" item))
        (return-from data-bytes
          (make-array count :element-type '(unsigned-byte 8) :initial-element 0))))
    (let* ((width (ecase size (:byte 1) (:word 2) (:dword 4) (:qword 8)))
           (total (let ((total 0))
                    (dolist (value values total)
                      (incf total (if (and (stringp value) (eq size :byte)) (length value) width)))))
           (bytes (make-array total :element-type '(unsigned-byte 8) :initial-element 0))
           (position 0)
           (records '()))
      (flet ((emit-number (number)
               (unless (<= (- (ash 1 (1- (* 8 width)))) number (1- (ash 1 (* 8 width))))
                 (assembly-failure "Data value ~D does not fit ~S" number size))
               (store-little-endian! bytes position width number)
               (incf position width))
             (emit-relocation (label kind)
               (push (list position label kind) records)
               (incf position width))
             (require-dword (value)
               (unless (= width 4)
                 (assembly-failure "~S needs a dword" value))))
        (dolist (value values)
          (cond ((and (stringp value) (eq size :byte))
                 (loop for character across value
                       do (setf (aref bytes position) (char-code character))
                          (incf position)))
                ;; (:rel x): x minus the end of this dword, for rip-style tables
                ((and (consp value) (eq (car value) :rel))
                 (require-dword value)
                 (let ((label (second value)))
                   (if (relocation-needed? :rel label)
                       (emit-relocation label :rel32)
                       (emit-number (- (label-value label)
                                       (+ *assembler-pc* position 4))))))
                ;; (:diff a b): a - b, for jump tables and pc-to-source maps
                ((and (consp value) (eq (car value) :diff))
                 (emit-number (- (label-value (second value)) (label-value (third value)))))
                ;; image-relative and section-relative fields exist only in objects
                ((and (consp value) (member (car value) '(:addr32nb :secrel32)))
                 (require-dword value)
                 (unless *assembler-relocatable*
                   (assembly-failure "~S needs a relocatable assembly" value))
                 (emit-relocation (second value) (car value)))
                ((and *assembler-relocatable*
                      (let ((label (cond ((label? value) value)
                                         ((label-immediate? value) (second value)))))
                        (and label (relocation-needed? :abs-imm label)
                             (progn
                               (unless (member width '(4 8))
                                 (assembly-failure "Label ~S needs a dword or qword" label))
                               (emit-relocation label (if (= width 8) :addr64 :addr32))
                               t)))))
                (t
                 (emit-number (cond ((constant-form? value) (eval-constant value))
                                    ((label? value) (label-value value))
                                    ((label-immediate? value) (label-value (second value)))
                                    (t (assembly-failure "Bad data value ~S" value))))))))
      (values bytes (nreverse records)))))

(defun align-bytes (item)
  (destructuring-bind (boundary &optional (fill #x90)) (cdr item)
    (unless (and (integerp boundary) (plusp boundary))
      (assembly-failure "Bad alignment ~S" item))
    (make-array (mod (- *assembler-pc*) boundary)
                :element-type '(unsigned-byte 8) :initial-element fill)))

(defun normalize-item (item)
  (cond ((label? item) (list :label item))
        ((alias-directive? item)
         (unless (and (proper-list-p item) (= (length item) 3) (symbolp (second item)))
           (assembly-failure "Bad alias definition ~S" item))
         (cons :alias (rest item)))
        ((def-directive? item)
         (unless (and (proper-list-p item) (= (length item) 3) (constant-name? (second item)))
           (assembly-failure "Bad constant definition ~S" item))
         (cons :def (rest item)))
        ((and (consp item) (member (car item) '(:label :global)))
         (unless (and (consp (cdr item)) (label? (second item)))
           (assembly-failure "Bad directive ~S" item))
         (list (car item) (second item)))
        ((and (consp item) (member (car item) '(:align :data))) item)
        ((and (consp item) (car item) (symbolp (car item))) (list :instruction item))
        (t (assembly-failure "Bad program item ~S" item))))

;;; Layout and emission

(defstruct (site (:constructor make-site (kind item &optional bytes (size 0) records)))
  "A place in the program that LAYOUT-ROUND gives an address.  KIND is :label, :align, :data,
:instruction, or what an item becomes once it has been encoded: :relative, an instruction whose only
address is a displacement from its end, :bytes, which no address can change, or :run, a sequence of
those."
  (kind nil)
  (item nil)                            ; the program item, a label's cell or a run's sites, last first
  (bytes nil)
  (size 0)
  (records nil)                         ; relocations, relative to the site
  (offset 0)                            ; the displacement of a :relative site: where it is,
  (width 0)                             ; its size,
  (target nil)                          ; the cell of the label it leads to
  (addend 0))                           ; and the constant added to that address

(defun settle! (site bytes records)
  "Give SITE its encoding for this round."
  (setf (site-bytes site) bytes
        (site-size site) (length bytes)
        (site-records site) records))

(defun layout-instruction (site cache)
  "Encode the instruction at SITE, no shorter than before, and specialize the site. Only
position-independent bytes can be shared between instruction sites."
  (let* ((item (site-item site))
         (cached (gethash item cache)))
    (if cached
        (progn (settle! site (car cached) (cdr cached))
               (setf (site-kind site) :bytes))
        (let ((*layout-dependent* nil))
          (multiple-value-bind (bytes records reference) (assemble-instruction item (site-size site))
            (settle! site bytes records)
            (cond ((not *layout-dependent*)
                   (setf (gethash item cache) (cons bytes records)
                         (site-kind site) :bytes))
                  (reference
                   (destructuring-bind (offset width label addend) reference
                     (setf (site-kind site) :relative
                           (site-offset site) offset
                           (site-width site) width
                           (site-target site) (label-cell label)
                           (site-addend site) addend)))))))))

(defun site-displacement (site pc)
  "The displacement that the :relative SITE needs at PC."
  (- (+ (or (car (site-target site)) pc) (site-addend site))
     (+ pc (site-size site))))

(defun layout-relative (site cache)
  "Select a template again only if the displacement is out of range. EMIT-SITES stores it."
  (unless (signed-fits? (site-displacement site *assembler-pc*) (site-width site))
    (layout-instruction site cache)))

(defun layout-data (site)
  "Encode the data at SITE. Bytes that do not depend on label addresses serve every later round."
  (let ((*layout-dependent* nil))
    (multiple-value-bind (bytes records) (data-bytes (site-item site))
      (settle! site bytes records)
      (unless *layout-dependent*
        (setf (site-kind site) :bytes)))))

(defun layout-round (sites origin cache)
  "Lay SITES out from ORIGIN, using the label addresses of the previous round, the CAR of each
label's cell, and leaving the new ones in the CDR.  Returns true if any address changed."
  (let ((*assembler-pc* origin)
        (changed? nil))
    (dolist (site sites changed?)
      (ecase (site-kind site)
        ((:bytes :run) nil)
        ((:label)
         (let ((cell (site-item site)))
           (unless (eql (car cell) *assembler-pc*) (setf changed? t))
           (setf (cdr cell) *assembler-pc*)))
        ((:relative) (layout-relative site cache))
        ((:instruction) (layout-instruction site cache))
        ((:data) (layout-data site))
        ((:align) (settle! site (align-bytes (site-item site)) nil)))
      (incf *assembler-pc* (site-size site)))))

(defun merge-runs (sites)
  "SITES with each sequence of :bytes sites replaced by one :run, so that later rounds pass over
it in one step."
  (let ((merged '())
        (run nil))
    (dolist (site sites (nreverse merged))
      (cond ((not (eq (site-kind site) :bytes))
             (setf run nil)
             (push site merged))
            (run
             (push site (site-item run))
             (incf (site-size run) (site-size site)))
            (t
             (setf run (make-site :run (list site) nil (site-size site)))
             (push run merged))))))

(defun emit-sites (sites origin)
  "Returns the bytes of SITES, whose layout is final, and their relocations: (offset label kind),
relative to ORIGIN."
  (let ((result (make-array (let ((total 0))
                              (dolist (site sites total) (incf total (site-size site))))
                            :element-type '(unsigned-byte 8)))
        (relocations '())
        (position 0))
    (flet ((emit (site)
             (when (site-bytes site)
               (replace result (site-bytes site) :start1 position)
               (dolist (record (site-records site))
                 (push (cons (+ position (first record)) (rest record)) relocations))
               (when (eq (site-kind site) :relative)
                 (store-little-endian! result (+ position (site-offset site)) (site-width site)
                                       (site-displacement site (+ origin position))))
               (incf position (site-size site)))))
      (dolist (site sites)
        (if (eq (site-kind site) :run)
            (dolist (part (reverse (site-item site))) (emit part))
            (emit site))))
    (values result (sort relocations #'< :key #'first))))

(defun expand-data-item (item)
  "Expands the string conveniences (:data :ascii [label] string ...) and :asciz, which
appends a zero byte, into a label item and a (:data :byte ...) item."
  (if (and (consp item) (eq (car item) :data) (member (second item) '(:ascii :asciz)))
      (let* ((label (and (label? (third item)) (third item)))
             (values (if label (cdddr item) (cddr item))))
        (append (and label (list label))
                (list `(:data :byte ,@values ,@(and (eq (second item) :asciz) '(0))))))
      (list item)))

(defun assemble (program &key (origin 0) (enforce-pic *pic-mode*) externs relocatable)
  "Assembles the LAP PROGRAM (a list of items).  Returns the code as a byte vector and an
alist of (label . address); ORIGIN is the address of the first byte.  ENFORCE-PIC (default
*PIC-MODE*) makes bare label operands RIP-relative and rejects absolute label references.
EXTERNS is an alist of (label . address) for labels defined outside the program.
With RELOCATABLE, undefined labels are allowed and a third value lists the relocations
(offset label kind) for a linker, KIND being :rel32, :addr32 or :addr64; the code holds the
addends."
  (assemble-expanded (expand-lap-macros program) :origin origin :enforce-pic enforce-pic
                     :externs externs :relocatable relocatable))

(defun assemble-expanded (program &key (origin 0) (enforce-pic *pic-mode*) externs relocatable)
  "Lay out and emit an already macro-expanded program."
  (let* ((*assembler-constants* (copy-hash-table *assembler-constants*))
         (*pic-mode* enforce-pic)
         (*layout-dependent* nil)
         (*assembler-relocatable* relocatable)
         (*assembler-externs* (let ((table (make-hash-table :test #'eq)))
                                (loop for (label . address) in externs
                                      do (setf (gethash label table) (list address)))
                                table))
         (*assembler-defined* (make-hash-table :test #'eq))
         (entries (let ((result nil))
                    (dolist (item program (nreverse result))
                      (dolist (expanded (expand-data-item item))
                        (push (normalize-item expanded) result)))))
         (cache (make-hash-table :test #'equal))
         (labels '())
         (sites '()))
    (dolist (entry entries)
      (case (first entry)
        ((:def) (define-lap-constant (second entry) (third entry)))
        ((:label)
         (let ((label (second entry))
               (cell (list nil)))
           (when (gethash label *assembler-defined*)
             (assembly-failure "Label ~S defined twice" label))
           (when (gethash label *assembler-externs*)
             (assembly-failure "Label ~S is also an external symbol" label))
           (setf (gethash label *assembler-defined*) cell)
           (push (cons label cell) labels)
           (push (make-site :label cell) sites)))
        ((:align) (push (make-site :align entry) sites))
        ((:data)
         ;; Literal byte blocks (including embedded objects) never need layout or fixups.
         (push (if (and (eq (second entry) :byte)
                        (every (lambda (x) (typep x '(unsigned-byte 8))) (cddr entry)))
                   (let ((bytes (coerce (cddr entry) '(vector (unsigned-byte 8)))))
                     (make-site :bytes nil bytes (length bytes)))
                   (make-site :data entry))
               sites))
        ((:instruction) (push (make-site :instruction (second entry)) sites))))
    (setf labels (nreverse labels)
          sites (nreverse sites))
    (dotimes (round 200 (assembly-failure "Layout did not converge"))
      (unless (layout-round sites origin cache)
        (multiple-value-bind (bytes relocations) (emit-sites sites origin)
          (return
            (values bytes
                    (sort (mapcar (lambda (entry) (cons (car entry) (cadr entry))) labels)
                          (lambda (a b)
                            (or (< (cdr a) (cdr b))
                                (and (= (cdr a) (cdr b))
                                     (string< (car a) (car b))))))
                    relocations))))
      (dolist (entry labels)
        (let ((cell (cdr entry)))
          (setf (car cell) (cdr cell))))
      ;; The first round settles everything that does not depend on an address.
      (when (zerop round)
        (setf sites (merge-runs sites))))))

(defun assemble-to-file (program pathname &key (origin 0) (if-exists :supersede)
                                            (enforce-pic *pic-mode*))
  "Assembles PROGRAM and writes the bytes to PATHNAME.  Returns the pathname and the label
alist."
  (multiple-value-bind (bytes labels) (assemble program :origin origin :enforce-pic enforce-pic)
    (with-open-file (stream pathname :direction :output :element-type '(unsigned-byte 8)
                                     :if-exists if-exists)
      (write-sequence bytes stream))
    (values pathname labels)))
