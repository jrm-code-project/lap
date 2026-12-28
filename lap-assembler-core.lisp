;;; -*- mode: lisp; -*-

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

(defparameter *register-classes*
  (let ((table (make-hash-table :test #'eq)))
    (maphash (lambda (register width) (setf (gethash register table) (list :r width)))
             *register-widths*)
    table)
  "The OPERAND-CLASS of every register, shared by the shape keys that mention it.")

(defun register-index (register)
  (gethash register *register-indexes*))

(defun named? (object name)
  (and (symbolp object) object
       (let ((symbol-name (symbol-name object)))
         ;; Most symbols differ in length, which costs less to find out than STRING=.
         (and (= (length symbol-name) (length name)) (string= symbol-name name)))))

(defun memory-form? (object)
  (and (consp object) (named? (car object) "@")))

(defun evex-decoration? (object)
  (and (consp object) (eq (car object) :evex)))

(defun segment-register? (object)
  (and (member object *segment-registers*) t))

(defun size-keyword? (object)
  (and (member object *size-keywords*) t))

(defvar *assembler-constants* (make-hash-table :test #'eq)
  "Global integer constants, dynamically copied for each assembly.")

(defun constant-name? (name)
  "True for symbols available as assembler constant names."
  (and (symbolp name) (not (keywordp name))
       (not (register? name)) (not (segment-register? name))))

(defun label? (object)
  "True for a symbol that can name a label: a keyword, or an uninterned symbol, as GENSYM and MAKE-SYMBOL
make, unless it names a constant. Uninterned labels are for generated code: nothing keeps them once the
program is gone."
  (and (symbolp object)
       (or (keywordp object)
           (and (null (symbol-package object))
                (not (nth-value 1 (gethash object *assembler-constants*)))))))

(defun constant-operator? (operator)
  "Recognize only the Common Lisp operators allowed in integer expressions."
  (case operator
    ((+ - * / floor ceiling round truncate mod rem 1+ 1- ash logand logior logxor lognot) t)))

(defun lisp-value-form? (form)
  "Recognize an explicit host Lisp expression without evaluating its body."
  (and (consp form)
       (or (named? (first form) "LISP-VALUE") (eq (first form) :eval))))

(defun symbol-value-form? (form)
  "Recognize a host variable reference without reading its binding."
  (and (consp form) (named? (first form) "SYMBOL-VALUE")))

(defun constant-form? (form)
  "Recognize integer expressions without performing their arithmetic."
  (or (integerp form)
      (lisp-value-form? form)
      (symbol-value-form? form)
      (and (constant-name? form) (nth-value 1 (gethash form *assembler-constants*)))
      (and (consp form) (constant-operator? (first form))
           (proper-list-p form)
           (let next ((arguments (rest form)))
             (or (endp arguments)
                 (and (constant-form? (first arguments)) (next (rest arguments))))))))

(defun operand-class (operand)
  (cond ((and (symbolp operand) (gethash operand *register-classes*)))
        ((constant-form? operand) :i)
        ((atom operand)
         (cond ((size-keyword? operand) operand)
               ((segment-register? operand) '(:r :segment))
               ((label? operand) :l)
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
