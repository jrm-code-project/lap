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
