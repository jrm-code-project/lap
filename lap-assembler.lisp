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
;;; Pass 2 emits the bytes using the final addresses.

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

(defvar *assembler-labels* (make-hash-table :test #'eq)
  "Label addresses computed by the previous layout round.")

(defvar *assembler-defined* (make-hash-table :test #'eq)
  "The labels defined by the program being assembled.")

(defvar *assembler-pc* 0
  "Address of the item being encoded.")

(defvar *layout-dependent* nil
  "Set by LABEL-VALUE when an encoding depends on addresses in this layout round.")

(defvar *pic-mode* t
  "When true, bare label memory references become RIP-relative and constructs that
embed absolute label addresses are rejected.")

(defvar *assembler-externs* (make-hash-table :test #'eq)
  "Labels with fixed addresses supplied by the caller (for example import address slots).")

(defvar *assembler-relocatable* nil
  "When true, references to labels the program does not define (and absolute references
to its own labels) are left for a linker: the addend is stored in the code and the
relocation is recorded in *FIXUP-RECORDS*.")

(defvar *fixup-records* nil
  "An EQ hash table from emitted byte vectors to lists of (offset label kind), where KIND is
:rel32, :addr32 or :addr64.")

(defun relocation-needed? (fixup-kind label)
  (and *assembler-relocatable*
       (or (not (gethash label *assembler-defined*))
           (member fixup-kind (quote (:abs-disp :abs-imm))))))

(defun label-value (label)
  (setf *layout-dependent* t)
  (multiple-value-bind (address extern?) (gethash label *assembler-externs*)
    (when extern? (return-from label-value address)))
  (unless (gethash label *assembler-defined*)
    (assembly-failure "Undefined label ~S" label))
  (gethash label *assembler-labels* *assembler-pc*))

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
                     ((and term (keywordp term))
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
        (let ((widths (remove-duplicates
                       (loop for register in (list base index)
                             when (and register (not (vector-register? register)))
                               collect (register-width register)))))
          (when (cdr widths) (fail))
          (when (and widths (not (member (first widths) '(:qword :dword)))) (fail)))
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
         (scale-bits (position (effective-address-scale address) '(1 2 4 8)))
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

(defun immediate-fits? (value size signed? operand-bytes)
  (let ((bits (* 8 size)))
    (if (and signed? (< size operand-bytes))
        (signed-fits? value size)
        (<= (- (ash 1 (1- bits))) value (1- (ash 1 bits))))))

(defun key-operand-bytes (key)
  "Width in bytes of the operation described by the shape KEY (4 when unknown)."
  (dolist (class (cdr key) 4)
    (let ((width (cond ((size-keyword? class) class)
                       ((and (consp class) (eq (car class) :r)) (second class)))))
      (when width
        (return (or (ignore-errors (width-bytes width)) 4))))))

(defun little-endian-bytes (value size)
  (loop for i below size collect (ldb (byte 8 (* 8 i)) value)))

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
    (:fixed (eq operand (second role)))
    (:const (equal operand (second role)))
    (:imm (destructuring-bind (size signed? offset) (rest role)
            (declare (ignore offset))
            (cond ((integerp operand)
                   (immediate-fits? operand size signed?
                                    (key-operand-bytes (template-key template))))
                  ((label-immediate? operand) (>= size 4))
                  (t nil))))
    (:rel (and (keywordp operand) (not (register? operand))))
    (:moffs (and (effective-address-p operand)
                 (address-absolute? operand)))
    ((:reg :vvvv :is4 :opreg) (not (effective-address-p operand)))
    (:rm (if (effective-address-p operand)
             (eq (template-mode template) :mem)
             (eq (template-mode template) :reg)))
    (:is4-low (and (integerp operand) (<= 0 operand 15)))))

(defun template-fits? (template operands)
  (let ((roles (template-roles template)))
    (and (= (length roles) (length operands))
         (every (lambda (role operand) (role-fits? role operand template)) roles operands)
         (let ((memory (find-if #'effective-address-p operands)))
           (if memory
               (let ((index (effective-address-index memory)))
                 (eql (template-vsib template)
                      (and index (vector-register? index) (register-width index))))
               (null (template-vsib template)))))))

;;; Encoding one instruction with one template

(defun element-bytes (size)
  (ecase size (:word 2) (:dword 4) (:qword 8)))

(defun bit-of (value bit)
  (if (and value (logbitp bit value)) 1 0))

(defun build-instruction (template operands decoration prefixes)
  "The bytes of the instruction at *ASSEMBLER-PC*, or NIL when an operand does not reach."
  (let* ((roles (template-roles template))
         (kind (template-kind template))
         (reg nil) (rm nil) (memory nil) (vvvv nil) (is4 nil) (is4-low 0) (opreg nil)
         (rex-needed? nil) (high-byte? nil)
         (immediates '())
         (operand-bytes (key-operand-bytes (template-key template)))
         (addr32? nil))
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
                 (:is4 (setf is4 (note operand)))
                 (:is4-low (setf is4-low operand))
                 (:opreg (setf opreg (note operand)))
                 (:rm (if (effective-address-p operand)
                          (setf memory operand)
                          (setf rm (note operand))))
                 ((:imm :rel :moffs)
                  (push (list (fourth role) (second role) operand (first role) (third role))
                        immediates)))))
    (when (and memory (address-32? memory)) (setf addr32? t))
    (when (some (lambda (immediate)
                  (and (eq (fourth immediate) :moffs) (= (second immediate) 4)))
                immediates)
      (setf addr32? t))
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
             (modrm-reg (logand (or reg (template-reg-field template) 0) 7))
             (modrm
               (and mode
                    (if encoding
                        (logior (ash (memory-encoding-mod encoding) 6) (ash modrm-reg 3)
                                (memory-encoding-rm encoding))
                        (logior #xC0 (ash modrm-reg 3)
                                (logand (or rm (template-rm-field template) 0) 7)))))
             (sib (and encoding (memory-encoding-sib encoding)))
             (disp-size (if encoding (memory-encoding-disp-size encoding) 0))
             (fixups '())
             (disp-bytes
               (cond ((zerop disp-size) nil)
                     ((memory-encoding-fixup encoding)
                      (push (list (memory-encoding-fixup encoding)
                                  (+ 1 (if sib 1 0)) 4 (effective-address-label memory)
                                  (effective-address-displacement memory) t 4)
                            fixups)
                      (make-list 4 :initial-element 0))
                     (t (let* ((displacement (effective-address-displacement memory))
                               (stored (if (= disp-size 1) (/ displacement factor) displacement)))
                          (unless (signed-fits? stored disp-size)
                            (assembly-failure "Displacement ~D out of range" displacement))
                          (little-endian-bytes stored disp-size)))))
             (area-start (+ (if modrm 1 0) (if sib 1 0) (length disp-bytes)))
             (is4? (find-if (lambda (role) (member (first role) '(:is4 :is4-low))) roles))
             (area-size (max (if is4? 1 0)
                             (reduce #'max immediates
                                     :key (lambda (immediate)
                                            (+ (first immediate) (second immediate)))
                                     :initial-value 0)))
             (area (make-list area-size :initial-element 0)))
        (when is4?
          (setf (first area) (logior (ash (logand (or is4 0) 15) 4) (logand is4-low 15))))
        (dolist (immediate immediates)
          (destructuring-bind (offset size operand role-kind signed?) immediate
            (flet ((store (value)
                     (loop for byte in (little-endian-bytes value size)
                           for i from offset
                           do (setf (nth i area) byte))))
              (ecase role-kind
                (:imm (if (integerp operand)
                          (store operand)
                          (push (list :abs-imm (+ area-start offset) size (second operand)
                                      0 signed? operand-bytes)
                                fixups)))
                (:rel (push (list :rel (+ area-start offset) size operand 0 t 4) fixups))
                (:moffs (store (effective-address-displacement operand)))))))
        (let* ((rex-bits (logior (ash w 3) (ash r3 2) (ash x3 1) b3))
               (rex? (or (plusp rex-bits) rex-needed?))
               (opcode (+ (template-opcode template) (if opreg (logand opreg 7) 0)))
               (map (template-map template))
               (lead (template-lead template))
               (own-prefixes (append prefixes
                                     (and segment (list (segment-prefix-byte segment)))))
               (own-prefixes (if (and addr32? (not (member #x67 own-prefixes)))
                                 (append own-prefixes '(#x67))
                                 own-prefixes))
               (head
                 (ecase kind
                   (:legacy
                    (when (and rex? high-byte?)
                      (assembly-failure "AH/CH/DH/BH cannot be used with a REX prefix"))
                    (append own-prefixes lead
                            (and rex? (list (logior #x40 rex-bits)))
                            (ecase map (0 nil) (1 '(#x0F)) (2 '(#x0F #x38)) (3 '(#x0F #x3A)))
                            (list opcode)))
                   (:vex
                    (let ((vvvv-field (logxor 15 (logand v-index 15)))
                          (l (template-l template)))
                      (append own-prefixes
                              (if (and (= map 1) (= w 0) (= x3 0) (= b3 0))
                                  (list #xC5
                                        (logior (ash (- 1 r3) 7) (ash vvvv-field 3)
                                                (ash l 2) lead))
                                  (list #xC4
                                        (logior (ash (- 1 r3) 7) (ash (- 1 x3) 6)
                                                (ash (- 1 b3) 5) map)
                                        (logior (ash w 7) (ash vvvv-field 3) (ash l 2) lead)))
                              (list opcode))))
                   (:evex
                    (let ((vvvv-field (logxor 15 (logand v-index 15)))
                          (ll (if rounding
                                  (position rounding '(:rn :rd :ru :rz))
                                  (template-l template))))
                      (append own-prefixes
                              (list #x62
                                    (logior (ash (- 1 r3) 7) (ash (- 1 x3) 6) (ash (- 1 b3) 5)
                                            (ash (- 1 r4) 4) map)
                                    (logior (ash w 7) (ash vvvv-field 3) 4 lead)
                                    (logior (if zero? #x80 0) (ash ll 5)
                                            (if (or broadcast rounding sae) #x10 0)
                                            (ash (- 1 v4) 3)
                                            (if mask (register-index mask) 0))
                                    opcode)))))))
          (let* ((tail (append (and modrm (list modrm)) (and sib (list sib))
                               disp-bytes area))
                 (total (+ (length head) (length tail)))
                 (bytes (make-array total :element-type '(unsigned-byte 8)
                                          :initial-contents (append head tail))))
            (let ((records '()))
            (dolist (fixup fixups)
              (destructuring-bind (fixup-kind position size label addend signed? width) fixup
                (when (and *pic-mode* (member fixup-kind '(:abs-disp :abs-imm)))
                  (assembly-failure "Position-independent code violation: label ~S cannot be resolved as ~A. Use (@ (+ :RIP ~S)) or LEA with RIP-relative addressing instead."
                                    label
                                    (if (eq fixup-kind :abs-disp)
                                        "an absolute displacement"
                                        "an absolute immediate")
                                    label))
                (if (relocation-needed? fixup-kind label)
                  (progn
                  (when (and (eq fixup-kind :rel) (/= size 4))
                    (return-from build-instruction nil))
                  (let* ((offset (+ (length head) position))
                         (trailing (- total (+ offset size)))
                         (value (if (member fixup-kind (quote (:rel :rip))) (- addend trailing) addend)))
                    (loop for byte in (little-endian-bytes value size)
                          for i from offset
                          do (setf (aref bytes i) byte))
                    (push (list offset label
                                (cond ((member fixup-kind (quote (:rel :rip))) :rel32)
                                      ((= size 8) :addr64)
                                      (t :addr32)))
                          records)))
                (let* ((target (+ (label-value label) addend))
                       (value (if (member fixup-kind '(:rel :rip))
                                  (- target (+ *assembler-pc* total))
                                  target)))
                  (when (and (eq fixup-kind :rip) (not (signed-fits? value 4)))
                    (assembly-failure "RIP-relative displacement ~D to label ~S does not fit in a signed 32-bit offset"
                                      value label))
                  (unless (if (eq fixup-kind :abs-imm)
                              (immediate-fits? value size signed? width)
                              (signed-fits? value size))
                    (return-from build-instruction nil))
                  (loop for byte in (little-endian-bytes value size)
                        for i from (+ (length head) position)
                        do (setf (aref bytes i) byte))))))
            (when (and records *fixup-records*)
              (setf (gethash bytes *fixup-records*) records)))
            bytes))))))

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

(defun assemble-instruction (item floor)
  "Select the shortest encoding. For a single shape with just a relative
operand, also return the trailing displacement width and target label."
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
               (best-roles nil)
               (keys '())
               (errors '()))
          (dolist (entry candidates)
            (dolist (template (cdr entry))
              (when (template-fits? template parsed)
                (handler-case
                    (let ((bytes (build-instruction template parsed decoration prefixes)))
                      (when (and bytes (>= (length bytes) floor))
                        (pushnew (car entry) keys :test #'equal)
                        (when (or (null best) (< (length bytes) (length best)))
                          (setf best bytes best-roles (template-roles template)))))
                  (assembly-error (condition) (push condition errors))))))
          (cond ((null best)
                 (if errors
                     (error (car (last errors)))
                     (assembly-failure "No encoding for ~S" item)))
                ((cdr keys)
                 (assembly-failure "Ambiguous operand size in ~S; add a size keyword" item))
                (t (values best (and (null (rest candidates)) (null (rest best-roles))
                                     (eq (first (first best-roles)) :rel)
                                     (second (first best-roles)))
                           (first parsed)))))))))

;;; Data and directives

(defun data-bytes (item)
  (destructuring-bind (size &rest values) (cdr item)
    (when (eq size :zero)
      (let ((count (and (= (length values) 1) (eval-constant (first values)))))
        (unless (and count (>= count 0))
          (assembly-failure "Bad data directive ~S" item))
        (return-from data-bytes
          (make-array count :element-type '(unsigned-byte 8) :initial-element 0))))
    (let ((width (ecase size (:byte 1) (:word 2) (:dword 4) (:qword 8)))
          (bytes '())
          (records '()))
      (flet ((emit-number (number)
               (unless (<= (- (ash 1 (1- (* 8 width)))) number (1- (ash 1 (* 8 width))))
                 (assembly-failure "Data value ~D does not fit ~S" number size))
               (dolist (byte (little-endian-bytes number width))
                 (push byte bytes)))
             (emit-relocation (label kind)
               (push (list (length bytes) label kind) records)
               (dotimes (i width) (push 0 bytes)))
             (require-dword (value)
               (unless (= width 4)
                 (assembly-failure "~S needs a dword" value))))
        (dolist (value values)
          (cond ((and (stringp value) (eq size :byte))
                 (loop for character across value
                       do (push (char-code character) bytes)))
                ;; (:rel x): x minus the end of this dword, for rip-style tables
                ((and (consp value) (eq (car value) :rel))
                 (require-dword value)
                 (let ((label (second value)))
                   (if (relocation-needed? :rel label)
                       (emit-relocation label :rel32)
                       (emit-number (- (label-value label)
                                       (+ *assembler-pc* (length bytes) 4))))))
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
                      (let ((label (cond ((and (keywordp value) value) value)
                                         ((label-immediate? value) (second value)))))
                        (and label (relocation-needed? :abs-imm label)
                             (progn
                               (unless (member width '(4 8))
                                 (assembly-failure "Label ~S needs a dword or qword" label))
                               (emit-relocation label (if (= width 8) :addr64 :addr32))
                               t)))))
                (t
                 (emit-number (cond ((constant-form? value) (eval-constant value))
                                    ((and (keywordp value) value) (label-value value))
                                    ((label-immediate? value) (label-value (second value)))
                                    (t (assembly-failure "Bad data value ~S" value))))))))
      (let ((result (coerce (nreverse bytes) '(simple-array (unsigned-byte 8) (*)))))
        (when (and records *fixup-records*)
          (setf (gethash result *fixup-records*) (nreverse records)))
        result))))

(defun align-bytes (item)
  (destructuring-bind (boundary &optional (fill #x90)) (cdr item)
    (unless (and (integerp boundary) (plusp boundary))
      (assembly-failure "Bad alignment ~S" item))
    (make-array (mod (- *assembler-pc*) boundary)
                :element-type '(unsigned-byte 8) :initial-element fill)))

(defun normalize-item (item)
  (cond ((and item (keywordp item)) (list :label item))
        ((alias-directive? item)
         (unless (and (proper-list-p item) (= (length item) 3) (symbolp (second item)))
           (assembly-failure "Bad alias definition ~S" item))
         (cons :alias (rest item)))
        ((def-directive? item)
         (unless (and (proper-list-p item) (= (length item) 3) (constant-name? (second item)))
           (assembly-failure "Bad constant definition ~S" item))
         (cons :def (rest item)))
        ((and (consp item) (member (car item) '(:label :global)))
         (unless (and (consp (cdr item)) (keywordp (second item)))
           (assembly-failure "Bad directive ~S" item))
         (list (car item) (second item)))
        ((and (consp item) (member (car item) '(:align :data))) item)
        ((and (consp item) (car item) (symbolp (car item))) (list :instruction item))
        (t (assembly-failure "Bad program item ~S" item))))

;;; Layout and emission

(defun labels-equal? (a b)
  (and (= (hash-table-count a) (hash-table-count b))
       (loop for label being the hash-keys of a using (hash-value address)
             always (eql address (gethash label b)))))

(defun layout-instruction (entry floor cache)
  "Specialize the private normalized ENTRY after its first encoding. Only
position-independent bytes can be shared between instruction sites."
  (let* ((item (second entry))
         (cached (gethash item cache))
         (*layout-dependent* nil))
    (multiple-value-bind (bytes width label)
        (or cached (assemble-instruction item floor))
      (cond ((not *layout-dependent*)
             (unless cached (setf (gethash item cache) bytes))
             (setf (first entry) :bytes (second entry) bytes))
            (width
             (setf (first entry) :branch
                   (cdr entry) (list item bytes width label))))
      bytes)))

(defun layout-branch (entry cache)
  "Patch a site's private branch bytes. Layout never shrinks an instruction,
so only an out-of-range displacement requires template selection again."
  (destructuring-bind (kind item bytes width label) entry
    (declare (ignore kind item))
    (let* ((size (length bytes))
           (delta (- (label-value label) (+ *assembler-pc* size))))
      (if (signed-fits? delta width)
          (progn
            (dotimes (i width)
              (setf (aref bytes (+ (- size width) i)) (ldb (byte 8 (* i 8)) delta)))
            bytes)
          (layout-instruction entry size cache)))))

(defun assembler-pass (entries origin floors cache)
  "Encodes ENTRIES.  Returns (values label-table byte-vectors relocations), where each
relocation is (offset label kind) relative to ORIGIN."
  (let ((table (make-hash-table :test #'eq))
        (pieces '())
        (relocations '())
        (pc origin))
    (loop for entry in entries
          for i from 0
          do (let* ((*assembler-pc* pc)
                    (bytes (ecase (first entry)
                             (:label (setf (gethash (second entry) table) pc)
                              nil)
                             ((:global :def :alias) nil)
                             (:align (align-bytes entry))
                             (:bytes (second entry))
                             (:branch (layout-branch entry cache))
                             (:data (data-bytes entry))
                             (:instruction
                              (layout-instruction entry (aref floors i) cache)))))
               (when bytes
                 (when (eq (first entry) :instruction)
                   (setf (aref floors i) (max (aref floors i) (length bytes))))
                 (dolist (record (and *fixup-records* (gethash bytes *fixup-records*)))
                   (push (cons (+ (- pc origin) (first record)) (rest record)) relocations))
                 (push bytes pieces)
                 (incf pc (length bytes)))))
    (values table (nreverse pieces) (sort relocations #'< :key #'first))))

(defun expand-data-item (item)
  "Expands the string conveniences (:data :ascii [label] string ...) and :asciz, which
appends a zero byte, into a label item and a (:data :byte ...) item."
  (if (and (consp item) (eq (car item) :data) (member (second item) '(:ascii :asciz)))
      (let* ((label (and (keywordp (third item)) (third item)))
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
         (*fixup-records* (and relocatable (make-hash-table :test #'eq)))
         (*assembler-externs* (let ((table (make-hash-table :test #'eq)))
                                (loop for (label . address) in externs
                                      do (setf (gethash label table) address))
                                table))
         (entries (let ((result nil))
                    (dolist (item program (nreverse result))
                      (dolist (expanded (expand-data-item item))
                        (let ((entry (normalize-item expanded)))
                          ;; Literal byte blocks (including embedded objects) never
                          ;; need layout or fixups. Keep only one copy across passes.
                          (push (if (and (eq (first entry) :data) (eq (second entry) :byte)
                                         (every (lambda (x) (typep x '(unsigned-byte 8))) (cddr entry)))
                                    (list :bytes (coerce (cddr entry) '(vector (unsigned-byte 8))))
                                    entry)
                                result))))))
         (cache (make-hash-table :test #'equal))
         (floors (make-array (length entries) :initial-element 0))
         (*assembler-defined* (make-hash-table :test #'eq))
         (*assembler-labels* (make-hash-table :test #'eq)))
    (dolist (entry entries)
      (when (eq (first entry) :def)
        (define-lap-constant (second entry) (third entry)))
      (when (eq (first entry) :label)
        (when (gethash (second entry) *assembler-defined*)
          (assembly-failure "Label ~S defined twice" (second entry)))
        (when (nth-value 1 (gethash (second entry) *assembler-externs*))
          (assembly-failure "Label ~S is also an external symbol" (second entry)))
        (setf (gethash (second entry) *assembler-defined*) t)))
    (loop repeat 200
          do (multiple-value-bind (table pieces relocations) (assembler-pass entries origin floors cache)
               (when (labels-equal? table *assembler-labels*)
                 (let ((result (make-array (reduce #'+ pieces :key #'length)
                                           :element-type '(unsigned-byte 8)))
                       (position 0))
                   (dolist (piece pieces)
                     (replace result piece :start1 position)
                     (incf position (length piece)))
                   (return-from assemble-expanded
                     (values result
                             (sort (loop for label being the hash-keys of table
                                           using (hash-value address)
                                         collect (cons label address))
                                   (lambda (a b)
                                     (or (< (cdr a) (cdr b))
                                         (and (= (cdr a) (cdr b))
                                              (string< (car a) (car b))))))
                             relocations))))
               (setf *assembler-labels* table)))
    (assembly-failure "Layout did not converge")))

(defun assemble-to-file (program pathname &key (origin 0) (if-exists :supersede)
                                            (enforce-pic *pic-mode*))
  "Assembles PROGRAM and writes the bytes to PATHNAME.  Returns the pathname and the label
alist."
  (multiple-value-bind (bytes labels) (assemble program :origin origin :enforce-pic enforce-pic)
    (with-open-file (stream pathname :direction :output :element-type '(unsigned-byte 8)
                                     :if-exists if-exists)
      (write-sequence bytes stream))
    (values pathname labels)))
