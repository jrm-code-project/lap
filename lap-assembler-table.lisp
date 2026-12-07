;;; -*- mode: lisp; -*-

;;; Encoding templates for the LAP assembler.
;;;
;;; The assembler does not carry a second, hand-written description of the
;;; instruction set.  Instead it derives its encoding table from the
;;; disassembler: every candidate encoding (legacy, VEX or EVEX; opcode map;
;;; mandatory prefix; REX.W / VEX.L) is decoded with a handful of probe byte
;;; strings whose register fields and immediate bytes are chosen so that each
;;; operand of the decoded instruction can be traced back to the byte field it
;;; came from.  The result is a TEMPLATE: the fixed bytes of the encoding plus a
;;; ROLE for every operand.  Templates are filed under a shape key made of the
;;; opcode and the class of each operand.

(in-package "LAP")

;;; Operand classification

(defparameter *size-keywords*
  '(:byte :word :dword :qword :tword :mmword :xmmword :ymmword :zmmword :fword))

(defparameter *register-indexes*
  (let ((table (make-hash-table :test #'eq)))
    (dolist (entry *registers-by-width*)
      (loop for register in (cdr entry)
            for index from 0
            do (setf (gethash register table) index)))
    (loop for register in *legacy-high-byte-registers*
          for index from 4
          do (setf (gethash register table) index))
    (loop for register in *segment-registers*
          for index from 0
          do (setf (gethash register table) index))
    table))

(defun register-index (register)
  (gethash register *register-indexes*))

(defun named? (object name)
  (and (symbolp object) object (string= (symbol-name object) name)))

(defun memory-form? (object)
  (and (consp object) (named? (car object) "@")))

(defun evex-decoration? (object)
  (and (consp object) (eq (car object) :evex)))

(defun segment-register? (object)
  (and (member object *segment-registers*) t))

(defun size-keyword? (object)
  (and (member object *size-keywords*) t))

(defun operand-class (operand)
  (cond ((integerp operand) :i)
        ((atom operand)
         (cond ((size-keyword? operand) operand)
               ((register? operand) (list :r (register-width operand)))
               ((segment-register? operand) '(:r :segment))
               ((keywordp operand) :l)
               (t operand)))
        ((memory-form? operand) :m)
        ((eq (car operand) :offset) :i)
        (t operand)))

(defun shape-key (name operands)
  (cons name (mapcar #'operand-class operands)))

(defun bare-key (key)
  (cons (car key) (remove-if #'size-keyword? (cdr key))))

(defun strip-decoration (operands)
  "Returns (values operands decoration-plist)."
  (let ((last (car (last operands))))
    (if (evex-decoration? last)
        (values (butlast operands) (cdr last))
        (values operands nil))))

;;; Templates

(defstruct (template (:constructor make-template
                         (&key key kind lead map opcode w l mode reg-field rm-field roles
                               vvvv? vsib disp8)))
  (key nil :read-only t)
  (kind :legacy :read-only t)           ; :legacy, :vex or :evex
  (lead nil :read-only t)               ; legacy: mandatory prefix bytes; VEX/EVEX: pp
  (map 0 :read-only t)                  ; 0 one-byte, 1 = 0F, 2 = 0F38, 3 = 0F3A, ...
  (opcode 0 :read-only t)
  (w 0 :read-only t)
  (l 0 :read-only t)
  (mode nil :read-only t)               ; nil (no ModRM), :reg or :mem
  (reg-field nil :read-only t)          ; fixed ModRM.reg, or nil when an operand supplies it
  (rm-field nil :read-only t)           ; fixed ModRM.rm for register forms
  (roles nil :read-only t)              ; one per non-size operand
  (vvvv? nil :read-only t)              ; true if VEX.vvvv carries an operand
  (vsib nil :read-only t)               ; index register width of a gather/scatter
  (disp8 1 :read-only t))               ; EVEX compressed-displacement factor

(defvar *templates* nil
  "Hash table: shape key => list of templates, in discovery order.")

(defvar *bare-templates* nil
  "Hash table: shape key without size keywords => list of full shape keys.")

;;; Probe construction.  A SPEC is (kind lead map opcode w l).

(defparameter *probe-escapes* #(() (#x0F) (#x0F #x38) (#x0F #x3A)))

(defun immediate-stream (index)
  (list* (logior (ash index 4) #x0A)
         '(#x5B #x5C #x5D #x5E #x5F #x60 #x61 #x62 #x63 #x64 #x65)))

(defparameter *ff-stream* (make-list 12 :initial-element #xFF))

(defun modrm-bytes (mode r b)
  (ecase mode
    (:reg (list (logior #xC0 (ash r 3) b)))
    (:mem (list (logior #x44 (ash r 3)) #x08 #x01))))

(defun probe-bytes (spec mode r b v immediates)
  "Returns (values byte-vector start-of-stream)."
  (destructuring-bind (kind lead map opcode w l) spec
    (let* ((head
             (ecase kind
               (:legacy (append lead
                                (list (logior #x40 (ash w 3)))
                                (if (< map 4) (coerce (aref *probe-escapes* map) 'list) nil)
                                (list opcode)))
               (:vex (list #xC4
                           (logior #xE0 map)
                           (logior (ash w 7) (ash (logxor v 15) 3) (ash l 2) lead)
                           opcode))
               (:evex (list #x62
                            (logior #xF0 map)
                            (logior (ash w 7) (ash (logxor v 15) 3) 4 lead)
                            (logior (ash l 5) #x08)
                            opcode))))
           (all (append head (modrm-bytes mode r b) immediates)))
      (values (make-array (length all) :element-type '(unsigned-byte 8) :initial-contents all)
              (length head)))))

(defun run-probe (bytes)
  "Decode one instruction.  Returns (values instruction target consumed) or NIL."
  (let ((cursor (make-cursor bytes 0 (length bytes))))
    (handler-case
        (multiple-value-bind (instruction target) (decode-instruction! cursor)
          (values instruction target (cursor-position cursor)))
      (error () nil))))

(defparameter *wrapper-opcodes*
  '(lock rep repe repne bnd addr32 notrack xacquire xrelease))

(defun real-operands (operands)
  (remove-if #'size-keyword? (strip-decoration operands)))

(defun same-shape? (a b)
  (and a b
       (eq (car a) (car b))
       (equal (shape-key (car a) (strip-decoration (cdr a)))
              (shape-key (car b) (strip-decoration (cdr b))))))

(defun pick-fields (r b)
  (let ((free (remove-if (lambda (n) (or (= n r) (= n b))) '(4 5 6 7 3 2 1 0))))
    (values (first free) (second free))))

(defun memory-displacement (memory)
  "The trailing integer of an (@ ...) form, or 1."
  (let ((expression (second memory)))
    (or (and (consp expression)
             (find-if #'integerp (cdr expression) :from-end t))
        1)))

(defun memory-vector-width (memory)
  (labels ((walk (form)
             (cond ((and form (symbolp form) (register? form)
                         (member (register-width form) '(:xmmword :ymmword :zmmword)))
                    (register-width form))
                   ((consp form) (some #'walk form)))))
    (walk (second memory))))

(defun little-endian (bytes start size)
  (let ((value 0))
    (dotimes (i size value)
      (setf value (logior value (ash (nth (+ start i) bytes) (* 8 i)))))))

(defun find-window (stream value used &optional signed?)
  "Find (start size) such that the SIZE stream bytes at START read as VALUE and do not
overlap a (start size) range in USED."
  (dolist (size '(1 2 4 8))
    (loop for start from 0 to (- (length stream) size)
          do (let* ((raw (little-endian stream start size))
                    (candidate (if signed? (sign-extend raw (* 8 size)) raw)))
               (when (and (= candidate value)
                          (notany (lambda (range)
                                    (and (< start (+ (first range) (second range)))
                                         (< (first range) (+ start size))))
                                  used))
                 (return-from find-window (list start size))))))
  nil)

(defun probe-template (spec mode r b)
  "Derive the template for SPEC in MODE with ModRM reg field R and rm field B.
Returns a template, or NIL when the probe is not a valid encoding."
  (multiple-value-bind (v i) (pick-fields r b)
    (let ((kind (first spec))
          (v-used? t))
      (multiple-value-bind (bytes s-start) (probe-bytes spec mode r b v (immediate-stream i))
        (multiple-value-bind (instruction target consumed) (run-probe bytes)
          (when (and (null instruction) (not (eq kind :legacy)))
            (setf v 0
                  v-used? nil)
            (multiple-value-setq (bytes s-start)
              (probe-bytes spec mode r b 0 (immediate-stream i)))
            (multiple-value-setq (instruction target consumed) (run-probe bytes)))
          (when (or (null instruction) (member (car instruction) *wrapper-opcodes*))
            (return-from probe-template nil))
          (derive-template spec mode r b v i v-used? instruction target consumed bytes s-start))))))

(defun immediate-roles (operands target consumed stream p-ff)
  "Roles for the integer, label and absolute-memory operands (NIL for the others), plus the
stream windows they occupy."
  (let ((used '())
        (roles '()))
    (loop for operand in operands
          for j from 0
          do (push
              (cond
                ((integerp operand)
                 (let ((window (or (find-window stream operand used)
                                   (find-window stream operand used t)))
                       (other (and p-ff (nth j (real-operands (cdr p-ff))))))
                   (cond
                     (window
                      (push window used)
                      (list :imm (second window) (eql other -1) (first window)))
                     ((and (eql operand 10) (eql other 15))
                      (list :is4-low))
                     (t (list :const operand)))))
                ((and (keywordp operand) (not (register? operand)) (not (segment-register? operand)))
                 (let ((window (find-window stream (- target consumed) used t)))
                   (if window
                       (progn (push window used)
                              (list :rel (second window) nil (first window)))
                       (list :bad))))
                ((and (memory-form? operand)
                      (let ((expression (second operand)))
                        (and (consp expression) (eql (second expression) 0)
                             (integerp (third expression)))))
                 (let ((window (find-window stream (third (second operand)) used)))
                   (if window
                       (progn (push window used)
                              (list :moffs (second window) nil (first window)))
                       (list :bad))))
                (t nil))
              roles))
    (values (nreverse roles) used)))

(defun derive-template (spec mode r b v i v-used? instruction target consumed bytes s-start)
  (destructuring-bind (kind lead map opcode w l) spec
    (let* ((operands (real-operands (cdr instruction)))
           (stream (coerce (subseq bytes s-start) 'list))
           (consumed-stream (- consumed s-start))
           (r2 (mod (1+ r) 8))
           (b2 (mod (1+ b) 8))
           (v2 (first (remove-if (lambda (n) (member n (list r b v i))) '(5 6 7 3 2 1 0)))))
      (flet ((variant (&key (r r) (b b) (v v) ff)
               (let ((other (run-probe (probe-bytes spec mode r b v
                                                    (if ff *ff-stream* (immediate-stream i))))))
                 (and (same-shape? instruction other) other))))
        (let* ((p-reg (variant :r r2))
               (p-rm (and (eq mode :reg) (variant :b b2)))
               (p-vvvv (and v-used? v2 (variant :v v2)))
               (p-ff (variant :ff t)))
          (multiple-value-bind (imm-roles windows)
              (immediate-roles operands target consumed stream p-ff)
            (flet ((changed? (probe j)
                     (and probe (not (equal (nth j (real-operands (cdr probe)))
                                            (nth j operands))))))
              (let* ((roles
                       (loop for operand in operands
                             for imm-role in imm-roles
                             for j from 0
                             collect
                             (cond
                               (imm-role imm-role)
                               ((memory-form? operand) (list :rm))
                               ((or (register? operand) (segment-register? operand))
                                (cond ((changed? p-reg j) (list :reg))
                                      ((changed? p-rm j) (list :rm))
                                      ((changed? p-vvvv j) (list :vvvv))
                                      ((changed? p-ff j) (list :is4))
                                      (t (list :fixed operand))))
                               (t (list :const operand)))))
                     (imm-total (+ (reduce #'+ windows :key #'second)
                                   (if (find :is4 roles :key #'first) 1 0)))
                     (m (- consumed-stream imm-total))
                     (expected (ecase mode (:reg 1) (:mem 3))))
                (when (or (find :bad roles :key #'first)
                          (and (/= m 0) (/= m expected)))
                  (return-from derive-template nil))
                (let* ((modrm? (= m expected))
                       (roles (if modrm?
                                  (mapcar (lambda (role)
                                            (if (member (first role) '(:imm :rel :moffs))
                                                (list (first role) (second role) (third role)
                                                      (- (fourth role) m))
                                                role))
                                          roles)
                                  (mapcar (lambda (role)
                                            (if (member (first role) '(:reg :rm :vvvv))
                                                (return-from derive-template nil)
                                                role))
                                          roles))))
                  (when (some (lambda (role)
                                (and (member (first role) '(:imm :rel :moffs))
                                     (< (fourth role) 0)))
                              roles)
                    (return-from derive-template nil))
                  (let* ((memory (find-if #'memory-form? operands))
                         (opreg-roles (and (eq kind :legacy) (not modrm?)
                                           (opreg-roles spec mode r b i instruction roles))))
                    (when (eq opreg-roles :covered)
                      (return-from derive-template nil))
                    (make-template
                     :key (shape-key (car instruction) (strip-decoration (cdr instruction)))
                     :kind kind :lead lead :map map :opcode opcode :w w :l l
                     :mode (and modrm? mode)
                     :reg-field (and modrm? (not (find :reg roles :key #'first)) r)
                     :rm-field (and modrm? (eq mode :reg)
                                    (not (find :rm roles :key #'first)) b)
                     :roles (or opreg-roles roles)
                     :vvvv? (and v-used? (find :vvvv roles :key #'first) t)
                     :vsib (and modrm? memory (memory-vector-width memory))
                     :disp8 (if (and modrm? memory) (memory-displacement memory) 1))))))))))))

(defun opreg-roles (spec mode r b i instruction roles)
  "For ModRM-less legacy opcodes whose fixed register is encoded in the low three opcode
bits: the roles with an (:opreg) replacing the fixed register, or :COVERED when this opcode
is just another register of a group already represented by its base opcode."
  (destructuring-bind (kind lead map opcode w l) spec
    (declare (ignore kind))
    (let* ((low (logand opcode 7))
           (j (position-if (lambda (role)
                             (and (eq (first role) :fixed)
                                  (eql (register-index (second role)) low)))
                           roles)))
      (flet ((neighbour (opcode)
               (run-probe (probe-bytes (list :legacy lead map opcode w l) mode r b 0
                                       (immediate-stream i)))))
        (cond ((null j) nil)
              ((zerop low)
               (let ((other (neighbour (1+ opcode))))
                 (and (same-shape? instruction other)
                      (eql 1 (register-index (nth j (real-operands (cdr other)))))
                      (let ((copy (copy-list roles)))
                        (setf (nth j copy) (list :opreg (second (nth j roles))))
                        copy))))
              (t
               (let ((other (neighbour (logandc2 opcode 7))))
                 (and (same-shape? instruction other)
                      (eql 0 (register-index (nth j (real-operands (cdr other)))))
                      :covered))))))))

;;; Enumeration

(defparameter *legacy-prefix-sets*
  '(() (#x66) (#xF3) (#xF2) (#x66 #xF3) (#x66 #xF2)))

(defparameter *selector-opcodes*
  '((1 . #x00) (1 . #x01) (1 . #x0D) (1 . #x18) (1 . #x1E) (1 . #x1F) (1 . #xA6) (1 . #xA7)
    (1 . #xAE) (1 . #xC7) (1 . #xB9)))

(defun legacy-opcode-skipped? (map opcode)
  (case map
    (0 (or (member opcode '(#x0F #x26 #x2E #x36 #x3E #x62 #x64 #x65 #x66 #x67 #xC4 #xC5
                            #xF0 #xF2 #xF3))
           (<= #x40 opcode #x4F)))
    (1 (member opcode '(#x38 #x3A #x0F)))))

(defun probe-spec (spec add)
  (let ((no-modrm? nil)
        (kind (first spec)))
    (dolist (mode '(:reg :mem))
      (unless no-modrm?
        (dotimes (r 8)
          (unless no-modrm?
            (let ((template (probe-template spec mode r 3)))
              (when template
                (funcall add template)
                (when (null (template-mode template))
                  (setf no-modrm? t)))
              (when (and (eq mode :reg)
                         (or (and (null template)
                                  (or (not (eq kind :legacy))
                                      (member (cons (third spec) (fourth spec)) *selector-opcodes*
                                              :test #'equal)))
                             (and template (template-rm-field template))))
                (dolist (b (if (eq kind :legacy) '(0 1 2 4 5 6 7) '(0)))
                  (let ((other (probe-template spec mode r b)))
                    (when other (funcall add other)))))
              (when (and template (null (template-reg-field template)))
                (return)))))))))

(defun enumerate-specs (function)
  (dolist (lead *legacy-prefix-sets*)
    (dolist (map '(0 1 2 3))
      (dotimes (opcode 256)
        (unless (legacy-opcode-skipped? map opcode)
          (dolist (w '(0 1))
            (funcall function (list :legacy lead map opcode w 0)))))))
  (dolist (pp '(0 1 2 3))
    (dolist (map '(1 2 3))
      (dotimes (opcode 256)
        (dolist (w '(0 1))
          (dolist (l '(0 1))
            (funcall function (list :vex pp map opcode w l)))))))
  (dolist (pp '(0 1 2 3))
    (dolist (map '(1 2 3 5 6))
      (dotimes (opcode 256)
        (dolist (w '(0 1))
          (dolist (l '(0 1 2))
            (funcall function (list :evex pp map opcode w l))))))))

(defun template-signature (template)
  (list (template-key template) (template-kind template) (template-lead template)
        (template-map template) (template-opcode template) (template-mode template)
        (template-reg-field template) (template-rm-field template)
        (template-roles template) (template-vsib template) (template-disp8 template)
        (template-vvvv? template)))

(defun build-template-tables ()
  (let ((table (make-hash-table :test #'equal))
        (seen (make-hash-table :test #'equal))
        (bare (make-hash-table :test #'equal)))
    (enumerate-specs
     (lambda (spec)
       (probe-spec spec
                   (lambda (template)
                     (let ((signature (template-signature template)))
                       (unless (gethash signature seen)
                         (setf (gethash signature seen) t)
                         (push template (gethash (template-key template) table))))))))
    (maphash (lambda (key templates)
               (setf (gethash key table) (nreverse templates))
               (pushnew key (gethash (bare-key key) bare) :test #'equal))
             table)
    (values table bare)))

(defun ensure-templates! ()
  (unless *templates*
    (multiple-value-bind (table bare) (build-template-tables)
      (setf *templates* table
            *bare-templates* bare)))
  *templates*)
