;;; -*- mode: lisp; -*-

;;; Multi-section assembly and COFF object output (LAP.md 12.1-12.3 of the djos spec).
;;;
;;; (assemble-sections program) splits PROGRAM at (:section name flag...) directives,
;;; assembles each section on its own as a relocatable unit and returns an OBJECT-IMAGE.
;;; Labels defined in one section and used in another become ordinary COFF relocations
;;; against the label's symbol.  Directives handled here (and removed before assembly):
;;;
;;;   (:section name flag...)  name is a string or a keyword (:text means ".text");
;;;                            flags: :code :data :rodata :bss :read :write :exec
;;;                            and :align n.  Default section is .text.
;;;   (:bss n)                 reserve N zero bytes (section has no file contents).
;;;   (:global label...) (:local label...)
;;;   (:type label :function|:object)   COFF symbol type (functions are #x20)
;;;   (:size label n)          recorded in the object image, not written to COFF
;;;
;;; Weak symbols need COFF auxiliary records and are not implemented yet.

(in-package "LAP")

(defconstant +scn-cnt-code+ #x00000020)
(defconstant +scn-cnt-initialized-data+ #x00000040)
(defconstant +scn-cnt-uninitialized-data+ #x00000080)
(defconstant +scn-mem-execute+ #x20000000)
(defconstant +scn-mem-read+ #x40000000)
(defconstant +scn-mem-write+ #x80000000)

(defstruct (section-image (:constructor make-section-image (name bytes characteristics bss?
                                                                 relocations)))
  (name nil :read-only t)
  (bytes nil :read-only t)
  (characteristics 0 :read-only t)
  (bss? nil :read-only t)
  (relocations nil :read-only t))

(defstruct (object-symbol (:constructor make-object-symbol (name value section type class)))
  (name nil :read-only t)
  (value 0 :read-only t)
  (section 0 :read-only t)
  (type 0 :read-only t)
  (class 0 :read-only t))

(defstruct (object-image (:constructor make-object-image (sections symbols sizes)))
  (sections nil :read-only t)
  (symbols nil :read-only t)
  (sizes nil :read-only t))

;;; Section declarations

(defstruct (section-builder (:constructor make-section-builder (name flags)))
  (name nil :read-only t)
  (flags nil :read-only t)
  (items '()))

(defun section-name-string (name)
  (let ((string (etypecase name
                  (string name)
                  (keyword (concatenate 'string "." (string-downcase (symbol-name name)))))))
    (when (> (length string) 8)
      (assembly-failure "Section name ~S is longer than 8 characters" string))
    string))

(defun section-flag-bits (name flags)
  "The COFF characteristics for section NAME declared with FLAGS."
  (let ((kinds (remove-if-not (lambda (flag) (member flag '(:code :data :rodata :bss))) flags))
        (code? nil) (data? nil) (bss? nil) (read? nil) (write? nil) (exec? nil))
    (when (null kinds)
      (setf kinds (cond ((string= name ".text") '(:code))
                        ((string= name ".bss") '(:bss))
                        ((string= name ".rodata") '(:rodata))
                        (t '(:data)))))
    (dolist (kind kinds)
      (ecase kind
        (:code (setf code? t read? t exec? t))
        (:data (setf data? t read? t write? t))
        (:rodata (setf data? t read? t))
        (:bss (setf bss? t read? t write? t))))
    (when (member :read flags) (setf read? t))
    (when (member :write flags) (setf write? t))
    (when (member :exec flags) (setf exec? t))
    (logior (if code? +scn-cnt-code+ 0)
            (if data? +scn-cnt-initialized-data+ 0)
            (if bss? +scn-cnt-uninitialized-data+ 0)
            (if exec? +scn-mem-execute+ 0)
            (if read? +scn-mem-read+ 0)
            (if write? +scn-mem-write+ 0)
            (coff-alignment-bits (or (getf (member :align flags) :align)
                                     (if code? 16 8))))))

(defun section-bss? (characteristics)
  (logtest characteristics +scn-cnt-uninitialized-data+))

;;; Splitting a program into sections

(defun directive? (item &rest names)
  (and (consp item) (keywordp (car item)) (member (car item) names)))

(defun split-sections (program)
  "Return builders in first-use order, globals, locals, types, sizes and program constants."
  (let ((*assembler-constants* (copy-hash-table *assembler-constants*))
        (builders '())
        (current nil)
        (globals '()) (locals '()) (types '()) (sizes '()))
    (labels ((builder-for (name flags)
               (let ((existing (find name builders :key #'section-builder-name :test #'string=)))
                 (cond ((and existing flags)
                        (assembly-failure "Section ~S redeclared with flags" name))
                       (existing existing)
                       (t (let ((builder (make-section-builder name flags)))
                            (setf builders (append builders (list builder)))
                            builder)))))
             (ensure-current ()
               (or current (setf current (builder-for ".text" '())))))
      (dolist (item (expand-lap-macros program))
        (cond ((alias-directive? item) nil)
              ((def-directive? item)
               (destructuring-bind (directive name form) (normalize-item item)
                 (declare (ignore directive))
                 (define-lap-constant name form)))
              ((directive? item :section)
               (destructuring-bind (name &rest flags) (rest item)
                 (setf current (builder-for (section-name-string name) flags))))
              ((directive? item :global) (setf globals (append globals (rest item))))
              ((directive? item :local) (setf locals (append locals (rest item))))
              ((directive? item :type)
               (destructuring-bind (label kind) (rest item)
                 (unless (member kind '(:function :object))
                   (assembly-failure "Bad symbol type ~S" kind))
                 (push (cons label kind) types)))
              ((directive? item :size)
               (destructuring-bind (label size) (rest item)
                 (push (cons label size) sizes)))
              ((directive? item :weak)
               (assembly-failure "Weak symbols are not implemented: ~S" item))
              ((directive? item :bss)
               (destructuring-bind (size) (rest item)
                 (push `(:data :zero ,size) (section-builder-items (ensure-current)))))
              (t (push item (section-builder-items (ensure-current))))))
      (dolist (builder builders)
        (setf (section-builder-items builder) (nreverse (section-builder-items builder))))
      (values builders globals locals types sizes *assembler-constants*))))

;;; Relocation kinds

(defun object-relocation-type (kind)
  (cond ((integerp kind)
         (unless (<= #x8000 kind #xFFFF)
           (assembly-failure "Bad relocation type ~D" kind))
         kind)
        (t (ecase kind
             (:addr64 1) (:addr32 2) (:addr32nb 3) (:rel32 4)
             (:rel32-1 5) (:rel32-2 6) (:rel32-3 7) (:rel32-4 8) (:rel32-5 9)
             (:section 10) (:secrel32 11)))))

;;; Assembly

(defun assemble-sections (program)
  "Assembles PROGRAM, which may use (:section ...) directives, into an OBJECT-IMAGE."
  (multiple-value-bind (builders globals locals types sizes *assembler-constants*)
      (split-sections program)
    (when (null builders)
      (setf builders (list (make-section-builder ".text" '()))))
    (let ((assembled '())
          (defined (make-hash-table :test #'eq))
          (symbols '()))
      ;; Pass 1: assemble every section; collect defined labels.
      (loop for builder in builders
            for index from 1
            do (multiple-value-bind (code labels relocations)
                   (assemble-expanded (section-builder-items builder) :relocatable t)
                 (let ((characteristics (section-flag-bits (section-builder-name builder)
                                                           (section-builder-flags builder))))
                   (when (and (section-bss? characteristics) (some #'plusp code))
                     (assembly-failure "Section ~S holds initialized data but is bss"
                                       (section-builder-name builder)))
                   (push (list builder code relocations characteristics) assembled))
                 (loop for (label . address) in labels
                       do (when (gethash label defined)
                            (assembly-failure "Label ~S defined in two sections" label))
                          (setf (gethash label defined) t)
                          (push (list label address index) symbols))))
      (setf assembled (nreverse assembled) symbols (nreverse symbols))
      (dolist (name (append globals locals))
        (unless (gethash name defined)
          (assembly-failure "Symbol directive for undefined label ~S" name)))
      (dolist (entry (append types sizes))
        (unless (gethash (car entry) defined)
          (assembly-failure "Symbol directive for undefined label ~S" (car entry))))
      ;; Pass 2: symbol table, then relocations referencing symbols by name.
      (let* ((table (loop for (label address index) in symbols
                          collect (make-object-symbol
                                   (coff-name label) address index
                                   (if (eq (cdr (assoc label types)) :function) #x20 0)
                                   (if (and (member label globals)
                                            (not (member label locals)))
                                       2
                                       3))))
             (known (let ((hash (make-hash-table :test #'equal)))
                      (dolist (symbol table hash)
                        (setf (gethash (object-symbol-name symbol) hash) t))))
             (images
               (loop for (builder code relocations characteristics) in assembled
                     collect
                     (let ((bss? (section-bss? characteristics)))
                       (dolist (relocation relocations)
                         (let ((name (coff-name (second relocation))))
                           (unless (gethash name known)
                             (setf (gethash name known) t)
                             (setf table (append table
                                                 (list (make-object-symbol name 0 0 0 2)))))))
                       (make-section-image (section-builder-name builder)
                                           (if bss? (make-array (length code)
                                                                :element-type '(unsigned-byte 8)
                                                                :initial-element 0)
                                               code)
                                           characteristics bss?
                                           (loop for (offset label kind) in relocations
                                                 collect (list offset (coff-name label)
                                                               (object-relocation-type kind))))))))
        (make-object-image images table sizes)))))

;;; Writing

(defun write-object-image (stream image)
  (let* ((sections (object-image-sections image))
         (table (coerce (object-image-symbols image) 'vector))
         (section-count (length sections))
         (pad4 (lambda (n) (* 4 (ceiling n 4))))
         (cursor (+ +coff-header-size+ (* section-count +coff-section-header-size+)))
         (layout '())
         (string-offsets '())
         ;; name -> its offset in the string table (the last entry made for it, as ASSOC on the
         ;; list would find); a hash table, since a large unit has tens of thousands of names
         (string-offset-table (make-hash-table :test #'equal))
         (string-size 4))
    (when (> section-count #x7FFF)
      (assembly-failure "Too many sections"))
    ;; File layout: raw data for every non-bss section, then relocations.
    (dolist (section sections)
      (let ((raw (if (section-image-bss? section) 0 cursor)))
        (unless (section-image-bss? section)
          (incf cursor (funcall pad4 (length (section-image-bytes section)))))
        (push raw layout)))
    (setf layout (nreverse layout))
    (let ((reloc-pointers
            (loop for section in sections
                  collect (let ((count (length (section-image-relocations section))))
                            (when (> count #xFFFF)
                              (assembly-failure "Too many relocations in ~S"
                                                (section-image-name section)))
                            (prog1 (if (zerop count) 0 cursor)
                              (incf cursor (* +coff-relocation-size+ count)))))))
      (loop for symbol across table
            for name = (object-symbol-name symbol)
            do (when (> (length name) 8)
                 (push (cons name string-size) string-offsets)
                 (setf (gethash name string-offset-table) string-size)
                 (incf string-size (1+ (length name)))))
      (let ((symbol-offset cursor)
            (symbol-index (make-hash-table :test #'equal)))
        (loop for symbol across table for i from 0
              do (setf (gethash (object-symbol-name symbol) symbol-index) i))
        (write-u16-le +coff-machine-amd64+ stream)
        (write-u16-le section-count stream)
        (write-u32-le 0 stream)
        (write-u32-le symbol-offset stream)
        (write-u32-le (length table) stream)
        (write-u16-le 0 stream)
        (write-u16-le 0 stream)
        (loop for section in sections
              for raw in layout
              for reloc-pointer in reloc-pointers
              do (let ((name (section-image-name section)))
                   (write-byte-sequence (map 'vector #'char-code name) stream)
                   (write-zero-pad (- 8 (length name)) stream)
                   (write-u32-le 0 stream)
                   (write-u32-le 0 stream)
                   (write-u32-le (length (section-image-bytes section)) stream)
                   (write-u32-le raw stream)
                   (write-u32-le reloc-pointer stream)
                   (write-u32-le 0 stream)
                   (write-u16-le (length (section-image-relocations section)) stream)
                   (write-u16-le 0 stream)
                   (write-u32-le (section-image-characteristics section) stream)))
        (dolist (section sections)
          (unless (section-image-bss? section)
            (let ((bytes (section-image-bytes section)))
              (write-byte-sequence bytes stream)
              (write-zero-pad (- (funcall pad4 (length bytes)) (length bytes)) stream))))
        (dolist (section sections)
          (dolist (relocation (section-image-relocations section))
            (destructuring-bind (offset name type) relocation
              (write-u32-le offset stream)
              (write-u32-le (gethash name symbol-index) stream)
              (write-u16-le type stream))))
        (loop for symbol across table
              for name = (object-symbol-name symbol)
              do (if (> (length name) 8)
                     (progn (write-u32-le 0 stream)
                            (write-u32-le (gethash name string-offset-table) stream))
                     (progn (write-byte-sequence (map 'vector #'char-code name) stream)
                            (write-zero-pad (- 8 (length name)) stream)))
                 (write-u32-le (object-symbol-value symbol) stream)
                 (write-u16-le (object-symbol-section symbol) stream)
                 (write-u16-le (object-symbol-type symbol) stream)
                 (write-u8 (object-symbol-class symbol) stream)
                 (write-u8 0 stream))
        (write-u32-le string-size stream)
        (dolist (entry (reverse string-offsets))
          (write-byte-sequence (map 'vector #'char-code (car entry)) stream)
          (write-u8 0 stream))))))

(defun assemble-sections-to-object (program pathname)
  "Assembles PROGRAM with sections into a COFF object at PATHNAME.  Returns the pathname and
the OBJECT-IMAGE."
  (let ((image (assemble-sections program)))
    (with-open-file (stream pathname :direction :output :element-type '(unsigned-byte 8)
                                     :if-exists :supersede)
      (write-object-image stream image))
    (values pathname image)))
