;;; -*- mode: lisp; -*-

(in-package "LAP")

;;; Register tables.  Each list is indexed by the hardware register number (0-15).

(defun numbered-keywords (prefix count)
  (loop for i below count collect (intern (format nil "~A~D" prefix i) "KEYWORD")))

(defparameter *segment-registers* '(:es :cs :ss :ds :fs :gs))

(defparameter *registers-by-width*
  (list* (cons :xmmword (numbered-keywords "XMM" 32))
         (cons :ymmword (numbered-keywords "YMM" 32))
         (cons :zmmword (numbered-keywords "ZMM" 32))
         (cons :mmword (numbered-keywords "MM" 8))
         (cons :mask (numbered-keywords "K" 8))
         (cons :control (numbered-keywords "CR" 16))
         (cons :debug (numbered-keywords "DR" 16))
         (cons :tile (numbered-keywords "TMM" 8))
         (cons :x87 (numbered-keywords "ST" 8))
         '((:qword :rax :rcx :rdx :rbx :rsp :rbp :rsi :rdi
            :r8 :r9 :r10 :r11 :r12 :r13 :r14 :r15)
           (:dword :eax :ecx :edx :ebx :esp :ebp :esi :edi
            :r8d :r9d :r10d :r11d :r12d :r13d :r14d :r15d)
           (:word :ax :cx :dx :bx :sp :bp :si :di
            :r8w :r9w :r10w :r11w :r12w :r13w :r14w :r15w)
           (:byte :al :cl :dl :bl :spl :bpl :sil :dil
            :r8b :r9b :r10b :r11b :r12b :r13b :r14b :r15b))))

;;; Byte registers 4-7 mean AH/CH/DH/BH when no REX prefix is present.
(defparameter *legacy-high-byte-registers* '(:ah :ch :dh :bh))

(defparameter *register-widths*
  (let ((table (make-hash-table :test #'eq)))
    (dolist (entry *registers-by-width*)
      (dolist (register (cdr entry))
        (setf (gethash register table) (car entry))))
    (setf (gethash :rip table) :qword)
    (setf (gethash :eip table) :dword)
    (dolist (register *legacy-high-byte-registers*)
      (setf (gethash register table) :byte))
    table))

(defun register-for (width index)
  (nth index (cdr (assoc width *registers-by-width*))))

(defun register? (object)
  (and (symbolp object)
       (nth-value 1 (gethash object *register-widths*))))

(defun register-width (register)
  (values (gethash register *register-widths*)))

(defun width-bytes (width)
  (ecase width (:byte 1) (:word 2) (:dword 4) (:qword 8) (:mmword 8) (:mask 8) (:tile 1024)
    (:tword 10) (:x87 10)
    (:xmmword 16) (:ymmword 32) (:zmmword 64)))
