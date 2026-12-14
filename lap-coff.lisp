;;; -*- mode: lisp; -*-

;;; x86-64 COFF (PE/COFF) relocatable object writer for LAP assembler output.
;;;
;;; (emit-coff-object stream-or-pathname &key code-bytes code-align symbols relocations data-bytes)
;;;
;;; SYMBOLS is a list of (name offset [binding [section]]) where BINDING is :static
;;; (default) or :external and SECTION is :text (default), :data, :undefined or :absolute.
;;; RELOCATIONS applies to .text and is a list of (offset symbol kind [addend]).
;;; KIND is :rel32, :rel or :rip (IMAGE_REL_AMD64_REL32), :addr64 or :abs-imm
;;; (ADDR64), :addr32 or :abs-disp (ADDR32).  Relocation symbols that are not in SYMBOLS
;;; become undefined external symbols.  A non-zero addend is stored in the code bytes
;;; as COFF expects.

(in-package "LAP")

(defconstant +coff-machine-amd64+ #x8664)
(defconstant +coff-text-characteristics+ #x60500020)
(defconstant +coff-data-characteristics+ #xC0300040)
(defconstant +coff-header-size+ 20)
(defconstant +coff-section-header-size+ 40)
(defconstant +coff-relocation-size+ 10)
(defconstant +coff-symbol-size+ 18)

;;; Binary serializers

(declaim (inline write-u8 write-u16-le write-u32-le))

(defun write-u8 (value stream)
  (write-byte (logand value #xFF) stream))

(defun write-u16-le (value stream)
  (write-byte (logand value #xFF) stream)
  (write-byte (logand (ash value -8) #xFF) stream))

(defun write-u32-le (value stream)
  (write-u16-le value stream)
  (write-u16-le (ash value -16) stream))

(defun write-u64-le (value stream)
  (write-u32-le (logand value #xFFFFFFFF) stream)
  (write-u32-le (ash value -32) stream))

(defun write-zero-pad (count stream)
  (dotimes (i count)
    (write-byte 0 stream)))

(defun write-byte-sequence (bytes stream)
  (loop for byte across bytes do (write-byte byte stream)))

;;; Symbols and relocations

(defstruct (coff-symbol (:constructor make-coff-symbol (name value section class)))
  (name nil :read-only t)
  (value 0 :read-only t)
  (section 0 :read-only t)
  (class 0 :read-only t))

(defun coff-name (name)
  (etypecase name
    (string name)
    (symbol (symbol-name name))))

(defun coff-section-number (section data?)
  (ecase section
    (:text 1)
    (:data (unless data? (assembly-failure "Symbol in .data but there are no data bytes"))
     2)
    (:undefined 0)
    (:absolute -1)))

(defun coff-symbol-from-spec (spec data?)
  (destructuring-bind (name offset &optional (binding :static) (section :text)) spec
    (make-coff-symbol (coff-name name)
                      (if (eq section :undefined) 0 offset)
                      (coff-section-number section data?)
                      (ecase binding (:external 2) (:static 3)))))

(defun coff-relocation-type (kind)
  (ecase kind
    ((:rel32 :rel :rip) #x0004)
    ((:addr64 :abs-imm) #x0001)
    ((:addr32 :abs-disp) #x0002)))

(defun coff-symbol-table (symbols relocations data?)
  "A vector of coff-symbols: SYMBOLS followed by undefined externals named by RELOCATIONS."
  (let ((table (make-array 0 :adjustable t :fill-pointer t))
        (seen (make-hash-table :test #'equal)))
    (dolist (spec symbols)
      (let ((symbol (coff-symbol-from-spec spec data?)))
        (when (gethash (coff-symbol-name symbol) seen)
          (assembly-failure "Duplicate COFF symbol ~S" (coff-symbol-name symbol)))
        (setf (gethash (coff-symbol-name symbol) seen) t)
        (vector-push-extend symbol table)))
    (dolist (relocation relocations)
      (let ((name (coff-name (second relocation))))
        (unless (gethash name seen)
          (setf (gethash name seen) t)
          (vector-push-extend (make-coff-symbol name 0 0 2) table))))
    table))

(defun coff-symbol-index (name table)
  (or (position (coff-name name) table :key #'coff-symbol-name :test #'string=)
      (assembly-failure "Unknown COFF symbol ~S" name)))

(defun coff-alignment-bits (alignment)
  (let ((power (and (integerp alignment) (plusp alignment) (= alignment (ash 1 (1- (integer-length alignment))))
                    (1- (integer-length alignment)))))
    (unless (and power (<= power 13))
      (assembly-failure "Bad section alignment ~S" alignment))
    (ash (1+ power) 20)))

(defun coff-text-characteristics (alignment)
  (logior (logand +coff-text-characteristics+ (lognot #x00F00000))
          (coff-alignment-bits alignment)))

(defun patch-addends (code relocations)
  "A copy of CODE with each relocation's non-zero addend added into its field."
  (let ((patched (copy-seq code)))
    (dolist (relocation relocations patched)
      (destructuring-bind (offset symbol kind &optional (addend 0)) relocation
        (declare (ignore symbol))
        (unless (zerop addend)
          (let ((size (if (eql (coff-relocation-type kind) 1) 8 4)))
            (unless (<= (+ offset size) (length patched))
              (assembly-failure "Relocation offset ~D is outside the code" offset))
            (let ((value (ldb (byte (* 8 size) 0)
                              (+ addend
                                 (loop for i below size
                                       sum (ash (aref patched (+ offset i)) (* 8 i)))))))
              (dotimes (i size)
                (setf (aref patched (+ offset i)) (ldb (byte 8 (* 8 i)) value))))))))))

;;; The writer

(defun write-coff-object (stream code-bytes code-align symbols relocations data-bytes)
  (let* ((data? (plusp (length data-bytes)))
         (section-count (if data? 2 1))
         (table (coff-symbol-table symbols relocations data?))
         (code (patch-addends (coerce code-bytes '(vector (unsigned-byte 8))) relocations))
         (data (coerce data-bytes '(vector (unsigned-byte 8))))
         (pad4 (lambda (n) (* 4 (ceiling n 4))))
         (text-offset (+ +coff-header-size+ (* section-count +coff-section-header-size+)))
         (data-offset (+ text-offset (funcall pad4 (length code))))
         (relocation-offset (+ data-offset (if data? (funcall pad4 (length data)) 0)))
         (symbol-offset (+ relocation-offset (* +coff-relocation-size+ (length relocations))))
         (string-offsets '())
         (string-size 4))
    (when (> (length relocations) #xFFFF)
      (assembly-failure "Too many relocations for one COFF section"))
    (loop for symbol across table
          for name = (coff-symbol-name symbol)
          do (when (> (length name) 8)
               (push (cons name string-size) string-offsets)
               (incf string-size (1+ (length name)))))
    (flet ((write-section-header (name size raw-offset relocation-pointer relocation-count
                                  characteristics)
             (write-byte-sequence (map 'vector #'char-code name) stream)
             (write-zero-pad (- 8 (length name)) stream)
             (write-u32-le 0 stream)
             (write-u32-le 0 stream)
             (write-u32-le size stream)
             (write-u32-le raw-offset stream)
             (write-u32-le relocation-pointer stream)
             (write-u32-le 0 stream)
             (write-u16-le relocation-count stream)
             (write-u16-le 0 stream)
             (write-u32-le characteristics stream)))
      (write-u16-le +coff-machine-amd64+ stream)
      (write-u16-le section-count stream)
      (write-u32-le 0 stream)
      (write-u32-le symbol-offset stream)
      (write-u32-le (length table) stream)
      (write-u16-le 0 stream)
      (write-u16-le 0 stream)
      (write-section-header ".text" (length code) text-offset relocation-offset
                            (length relocations) (coff-text-characteristics code-align))
      (when data?
        (write-section-header ".data" (length data) data-offset 0 0
                              +coff-data-characteristics+))
      (write-byte-sequence code stream)
      (write-zero-pad (- (funcall pad4 (length code)) (length code)) stream)
      (when data?
        (write-byte-sequence data stream)
        (write-zero-pad (- (funcall pad4 (length data)) (length data)) stream))
      (dolist (relocation relocations)
        (destructuring-bind (offset symbol kind &optional addend) relocation
          (declare (ignore addend))
          (write-u32-le offset stream)
          (write-u32-le (coff-symbol-index symbol table) stream)
          (write-u16-le (coff-relocation-type kind) stream)))
      (loop for symbol across table
            for name = (coff-symbol-name symbol)
            do (if (> (length name) 8)
                   (progn (write-u32-le 0 stream)
                          (write-u32-le (cdr (assoc name string-offsets :test #'string=))
                                        stream))
                   (progn (write-byte-sequence (map 'vector #'char-code name) stream)
                          (write-zero-pad (- 8 (length name)) stream)))
               (write-u32-le (coff-symbol-value symbol) stream)
               (write-u16-le (ldb (byte 16 0) (coff-symbol-section symbol)) stream)
               (write-u16-le 0 stream)
               (write-u8 (coff-symbol-class symbol) stream)
               (write-u8 0 stream))
      (write-u32-le string-size stream)
      (dolist (entry (reverse string-offsets))
        (write-byte-sequence (map 'vector #'char-code (car entry)) stream)
        (write-u8 0 stream))
      (+ symbol-offset (* +coff-symbol-size+ (length table)) string-size))))

(defun emit-coff-object (stream-or-pathname &key code-bytes (code-align 16) symbols relocations
                                              (data-bytes #()))
  "Writes an AMD64 COFF object file with CODE-BYTES in .text (and DATA-BYTES in .data when
non-empty).  Returns the number of bytes written."
  (if (streamp stream-or-pathname)
      (write-coff-object stream-or-pathname code-bytes code-align symbols relocations
                         data-bytes)
      (with-open-file (stream stream-or-pathname :direction :output
                                                 :element-type '(unsigned-byte 8)
                                                 :if-exists :supersede)
        (write-coff-object stream code-bytes code-align symbols relocations data-bytes))))

(defun program-coff-symbols (program labels)
  "COFF symbol specs for the assembler LABELS alist; labels named by (:global label) items
in PROGRAM are external."
  (let ((globals (loop for item in program
                       when (and (consp item) (eq (car item) :global))
                         append (rest item))))
    (loop for (label . address) in labels
          collect (list label address (if (member label globals) :external :static)))))

(defun assemble-to-object (program pathname &key (code-align 16))
  "Assembles PROGRAM into a relocatable COFF object at PATHNAME.  Labels named by
(:global label) items are external; labels the program does not define become undefined
external symbols that a linker resolves.  Returns the pathname and the label alist."
  (let ((program (expand-lap-macros program)))
    (multiple-value-bind (code labels relocations) (assemble-expanded program :relocatable t)
      (emit-coff-object pathname :code-bytes code
                                 :code-align code-align
                                 :symbols (program-coff-symbols program labels)
                                 :relocations relocations)
      (values pathname labels))))