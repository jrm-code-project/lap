;;; -*- mode: lisp; -*-

;;; PE32+ (x86-64) import tables.
;;;
;;; (build-import-section imports base-rva) => section bytes, iat-symbols, directories
;;;
;;; IMPORTS is a list of (:dll "NAME.DLL" :functions (("Function" :iat-symbol [hint]) ...)).
;;; The section holds, in order: the import directory table (zero terminated), every DLL's
;;; import lookup table, every DLL's import address table (identical to the lookup
;;; tables until the loader patches them), the hint/name entries and the DLL names.
;;; BASE-RVA is the RVA the section will be loaded at.
;;;
;;; IAT-SYMBOLS is an alist of (symbol . rva), one per function with a symbol.  The third
;;; value is a plist (:import-directory (rva size) :iat (rva size)) for the PE optional
;;; header data directories.

(in-package "LAP")

(defun import-ascii-bytes (string what)
  (unless (and (stringp string) (plusp (length string))
               (every (lambda (character) (< 0 (char-code character) 128)) string))
    (assembly-failure "Bad ~A ~S: must be a non-empty ASCII string" what string))
  (map '(vector (unsigned-byte 8)) #'char-code string))

(defun import-dll-name (dll)
  (getf dll :dll))

(defun import-functions (dll)
  (getf dll :functions))

(defun round-up (value multiple)
  (* multiple (ceiling value multiple)))

(defun put-little-endian! (vector offset value size)
  (dotimes (i size)
    (setf (aref vector (+ offset i)) (ldb (byte 8 (* 8 i)) value))))

(defun put-ascii-z! (vector offset bytes)
  (replace vector bytes :start1 offset))

(defun build-import-section (imports base-rva)
  (unless (and (integerp base-rva) (<= 0 base-rva #xFFFFFFFF))
    (assembly-failure "Bad base RVA ~S" base-rva))
  (dolist (dll imports)
    (unless (and (listp dll) (import-dll-name dll))
      (assembly-failure "Bad import specification ~S" dll)))
  (let* ((directory-size (round-up (* 20 (1+ (length imports))) 8))
         (table-sizes (mapcar (lambda (dll) (* 8 (1+ (length (import-functions dll)))))
                              imports))
         (ilt-start directory-size)
         (iat-start (+ ilt-start (reduce #'+ table-sizes)))
         (entries-start (+ iat-start (reduce #'+ table-sizes)))
         (function-names (mapcar (lambda (dll)
                                   (mapcar (lambda (function)
                                             (import-ascii-bytes (first function)
                                                                 "function name"))
                                           (import-functions dll)))
                                 imports))
         (dll-names (mapcar (lambda (dll) (import-ascii-bytes (import-dll-name dll) "DLL name"))
                            imports))
         (entry-sizes (mapcar (lambda (names)
                                (mapcar (lambda (name) (round-up (+ 2 (length name) 1) 2))
                                        names))
                              function-names))
         (dll-names-start (+ entries-start (reduce #'+ (mapcar (lambda (sizes) (reduce #'+ sizes))
                                                               entry-sizes))))
         (total (+ dll-names-start (reduce #'+ dll-names
                                           :key (lambda (name) (round-up (1+ (length name)) 2)))))
         (section (make-array total :element-type '(unsigned-byte 8) :initial-element 0))
         (symbols '())
         (ilt-offset ilt-start)
         (iat-offset iat-start)
         (entry-offset entries-start)
         (name-offset dll-names-start))
    (loop for dll in imports
          for index from 0
          for table-size in table-sizes
          for names in function-names
          for sizes in entry-sizes
          for dll-name in dll-names
          do (put-little-endian! section (* 20 index) (+ base-rva ilt-offset) 4)
             (put-little-endian! section (+ (* 20 index) 12) (+ base-rva name-offset) 4)
             (put-little-endian! section (+ (* 20 index) 16) (+ base-rva iat-offset) 4)
             (put-ascii-z! section name-offset dll-name)
             (incf name-offset (round-up (1+ (length dll-name)) 2))
             (loop for function in (import-functions dll)
                   for name in names
                   for size in sizes
                   for slot from 0 by 8
                   do (let ((hint (or (third function) 0))
                            (rva (+ base-rva entry-offset)))
                        (put-little-endian! section entry-offset hint 2)
                        (put-ascii-z! section (+ entry-offset 2) name)
                        (put-little-endian! section (+ ilt-offset slot) rva 8)
                        (put-little-endian! section (+ iat-offset slot) rva 8)
                        (when (second function)
                          (when (assoc (second function) symbols)
                            (assembly-failure "IAT symbol ~S defined twice" (second function)))
                          (push (cons (second function) (+ base-rva iat-offset slot)) symbols))
                        (incf entry-offset size)))
             (incf ilt-offset table-size)
             (incf iat-offset table-size))
    (values section
            (nreverse symbols)
            (list :import-directory (list base-rva (* 20 (1+ (length imports))))
                  :iat (list (+ base-rva iat-start) (- entries-start iat-start))))))
