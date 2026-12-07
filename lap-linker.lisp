;;; -*- mode: lisp; -*-

;;; A linker from x86-64 COFF objects to a PE32+ executable.
;;;
;;; (read-coff-object pathname) => coff-object
;;; (link-objects objects pathname &key imports entry image-base subsystem)
;;;     => pathname, alist of (symbol-name . rva) for the external symbols
;;;
;;; OBJECTS is a list of pathnames or COFF-OBJECTs, such as those written by
;;; ASSEMBLE-TO-OBJECT or EMIT-COFF-OBJECT (or by a C compiler).  Executable sections
;;; are concatenated into the image's .text, every other loaded section into .data.
;;; Each input section keeps its own alignment.  External symbols are resolved across
;;; the objects; any that remain undefined are looked up in the IAT symbols of IMPORTS
;;; (see BUILD-IMPORT-SECTION), which become the image's .idata.  ENTRY names the entry
;;; point symbol (default :MAIN, compared case-insensitively when there is no exact match).
;;;
;;; Supported relocations: ADDR64, ADDR32 (when the address fits), ADDR32NB and
;;; REL32 through REL32_5.  The image has a fixed base, so no base relocations are emitted.

(in-package "LAP")

(defstruct (coff-section (:constructor make-coff-section (name bytes characteristics relocations)))
  (name "" :read-only t)
  (bytes #() :read-only t)
  (characteristics 0 :read-only t)
  (relocations '() :read-only t))

(defstruct (coff-object (:constructor make-coff-object (name sections symbols)))
  (name "" :read-only t)
  (sections #() :read-only t)
  (symbols #() :read-only t))

;;; Reading

(defun le-field (bytes offset size)
  (unless (<= (+ offset size) (length bytes))
    (assembly-failure "Truncated COFF object"))
  (loop for i below size
        sum (ash (aref bytes (+ offset i)) (* 8 i))))

(defun signed-field (value size)
  (if (logbitp (1- (* 8 size)) value)
      (- value (ash 1 (* 8 size)))
      value))

(defun read-binary-file (pathname)
  (with-open-file (stream pathname :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence bytes stream)
      bytes)))

(defun bytes-string (bytes start end)
  (map 'string #'code-char (subseq bytes start end)))

(defun coff-string-at (bytes string-table offset)
  (let ((start (+ string-table offset)))
    (bytes-string bytes start (or (position 0 bytes :start start) (length bytes)))))

(defun coff-short-name (bytes offset string-table)
  "The name in the 8 bytes at OFFSET: inline, or /N / a zero word plus N for the string table."
  (cond ((zerop (le-field bytes offset 4))
         (coff-string-at bytes string-table (le-field bytes (+ offset 4) 4)))
        ((and (= (aref bytes offset) (char-code #\/)) string-table)
         (let ((text (string-right-trim '(#\Nul) (bytes-string bytes (1+ offset) (+ offset 8)))))
           (coff-string-at bytes string-table (parse-integer text))))
        (t (string-right-trim '(#\Nul) (bytes-string bytes offset (+ offset 8))))))

(defun parse-coff-symbols (bytes symbol-table count string-table)
  "A vector with a COFF-SYMBOL at each symbol's index and NIL at auxiliary entries."
  (let ((symbols (make-array count :initial-element nil)))
    (loop with index = 0
          while (< index count)
          do (let* ((base (+ symbol-table (* +coff-symbol-size+ index)))
                    (name (if (zerop (le-field bytes base 4))
                              (coff-string-at bytes string-table (le-field bytes (+ base 4) 4))
                              (string-right-trim '(#\Nul) (bytes-string bytes base (+ base 8))))))
               (setf (aref symbols index)
                     (make-coff-symbol name
                                       (le-field bytes (+ base 8) 4)
                                       (signed-field (le-field bytes (+ base 12) 2) 2)
                                       (aref bytes (+ base 16))))
               (incf index (1+ (aref bytes (+ base 17))))))
    symbols))

(defun parse-coff-section (bytes header string-table)
  (let* ((name (coff-short-name bytes header string-table))
         (size (le-field bytes (+ header 16) 4))
         (raw-pointer (le-field bytes (+ header 20) 4))
         (relocation-pointer (le-field bytes (+ header 24) 4))
         (relocation-count (le-field bytes (+ header 32) 2))
         (characteristics (le-field bytes (+ header 36) 4))
         (contents (make-array size :element-type '(unsigned-byte 8) :initial-element 0)))
    (when (and (logtest characteristics #x01000000) (= relocation-count #xFFFF))
      (assembly-failure "Section ~A has extended relocations, which are not supported" name))
    (unless (or (zerop raw-pointer) (logtest characteristics #x80))
      (unless (<= (+ raw-pointer size) (length bytes))
        (assembly-failure "Section ~A extends past the end of the object" name))
      (replace contents bytes :start2 raw-pointer :end2 (+ raw-pointer size)))
    (make-coff-section name contents characteristics
                       (loop for i below relocation-count
                             for base = (+ relocation-pointer (* +coff-relocation-size+ i))
                             collect (list (le-field bytes base 4)
                                           (le-field bytes (+ base 4) 4)
                                           (le-field bytes (+ base 8) 2))))))

(defun parse-coff-object (bytes name)
  (unless (and (>= (length bytes) +coff-header-size+)
               (= (le-field bytes 0 2) +coff-machine-amd64+))
    (assembly-failure "~A is not an AMD64 COFF object" name))
  (let* ((section-count (le-field bytes 2 2))
         (symbol-table (le-field bytes 8 4))
         (symbol-count (le-field bytes 12 4))
         (optional-size (le-field bytes 16 2))
         (string-table (and (plusp symbol-table)
                            (+ symbol-table (* +coff-symbol-size+ symbol-count)))))
    (make-coff-object
     name
     (coerce (loop for i below section-count
                   collect (parse-coff-section
                            bytes
                            (+ +coff-header-size+ optional-size (* +coff-section-header-size+ i))
                            string-table))
             'vector)
     (if string-table
         (parse-coff-symbols bytes symbol-table symbol-count string-table)
         (vector)))))

(defun read-coff-object (pathname)
  "Reads the AMD64 COFF object file at PATHNAME."
  (parse-coff-object (read-binary-file pathname) (file-namestring pathname)))

;;; Layout

(defun coff-section-group (section)
  "The image section that receives SECTION: :text, :data, or NIL for sections not loaded."
  (let ((characteristics (coff-section-characteristics section)))
    (cond ((logtest characteristics (logior #x00000800 #x02000000)) nil)
          ((logtest characteristics #x20000000) :text)
          (t :data))))

(defun coff-section-alignment (section)
  (let ((power (ldb (byte 4 20) (coff-section-characteristics section))))
    (if (zerop power) 16 (ash 1 (1- power)))))

(defun place-sections (objects group base-rva)
  "Assigns RVAs to the GROUP sections of OBJECTS, which is a list of
(object . rva-vector).  Returns the group's bytes."
  (let ((offset 0)
        (placed '()))
    (dolist (entry objects)
      (loop for section across (coff-object-sections (car entry))
            for index from 0
            when (eq (coff-section-group section) group)
              do (setf offset (round-up offset (coff-section-alignment section)))
                 (setf (aref (cdr entry) index) (+ base-rva offset))
                 (push (cons offset section) placed)
                 (incf offset (length (coff-section-bytes section)))))
    (let ((image (make-array offset :element-type '(unsigned-byte 8) :initial-element 0)))
      (dolist (item placed image)
        (replace image (coff-section-bytes (cdr item)) :start1 (car item))))))

(defun group-size (objects group)
  (let ((offset 0))
    (dolist (object objects offset)
      (loop for section across (coff-object-sections object)
            when (eq (coff-section-group section) group)
              do (setf offset (+ (round-up offset (coff-section-alignment section))
                                 (length (coff-section-bytes section))))))))

;;; Symbol resolution

(defun external-symbol? (symbol)
  (and symbol (= 2 (coff-symbol-class symbol))))

(defun defined-symbol-address (entry symbol)
  "The RVA (or absolute value) of SYMBOL, defined in the object of ENTRY, else NIL."
  (let ((section (coff-symbol-section symbol)))
    (cond ((plusp section)
           (let ((rva (aref (cdr entry) (1- section))))
             (and rva (+ rva (coff-symbol-value symbol)))))
          ((= section -1) (coff-symbol-value symbol)))))

(defun collect-globals (entries)
  (let ((globals (make-hash-table :test #'equal)))
    (dolist (entry entries globals)
      (loop for symbol across (coff-object-symbols (car entry))
            when (and (external-symbol? symbol) (not (zerop (coff-symbol-section symbol))))
              do (let ((address (defined-symbol-address entry symbol))
                       (name (coff-symbol-name symbol)))
                   (when (gethash name globals)
                     (assembly-failure "Symbol ~A is defined more than once (again in ~A)"
                                       name (coff-object-name (car entry))))
                   (setf (gethash name globals) address))))))

(defun resolve-symbol (entry index globals imports)
  (let* ((object (car entry))
         (symbol (aref (coff-object-symbols object) index)))
    (unless symbol
      (assembly-failure "Bad symbol index ~D in ~A" index (coff-object-name object)))
    (cond ((zerop (coff-symbol-section symbol))
           (or (gethash (coff-symbol-name symbol) globals)
               (gethash (coff-symbol-name symbol) imports)
               (assembly-failure "Undefined symbol ~A (referenced from ~A)"
                                 (coff-symbol-name symbol) (coff-object-name object))))
          ((defined-symbol-address entry symbol))
          (t (assembly-failure "Symbol ~A refers to a section that is not loaded"
                               (coff-symbol-name symbol))))))

;;; Relocation

(defun patch-field! (image position size value)
  (let ((mask (1- (ash 1 (* 8 size)))))
    (dotimes (i size)
      (setf (aref image (+ position i)) (ldb (byte 8 (* 8 i)) (logand value mask))))))

(defun apply-relocations! (entries group image base-rva globals imports image-base)
  (dolist (entry entries)
    (loop for section across (coff-object-sections (car entry))
          for index from 0
          when (eq (coff-section-group section) group)
            do (dolist (relocation (coff-section-relocations section))
                 (destructuring-bind (offset symbol-index type) relocation
                   (let* ((section-rva (aref (cdr entry) index))
                          (place (+ section-rva offset))
                          (position (- place base-rva))
                          (target (resolve-symbol entry symbol-index globals imports))
                          (size (if (= type 1) 8 4)))
                     (unless (<= (+ position size) (length image))
                       (assembly-failure "Relocation at offset ~D is outside section ~A of ~A"
                                         offset (coff-section-name section)
                                         (coff-object-name (car entry))))
                     (let ((field (le-field image position size)))
                       (case type
                         (1 (patch-field! image position 8 (+ field image-base target)))
                         (2 (let ((address (+ field image-base target)))
                              (unless (< address (ash 1 32))
                                (assembly-failure "ADDR32 relocation to ~A does not fit in 32 bits; use a RIP-relative reference"
                                                  (coff-symbol-name
                                                   (aref (coff-object-symbols (car entry))
                                                         symbol-index))))
                              (patch-field! image position 4 address)))
                         (3 (patch-field! image position 4 (+ field target)))
                         ((4 5 6 7 8 9)
                          (let ((value (+ (signed-field field 4)
                                          (- target (+ place 4 (- type 4))))))
                            (unless (<= (- (ash 1 31)) value (1- (ash 1 31)))
                              (assembly-failure "REL32 relocation to ~A is out of range"
                                                (coff-symbol-name
                                                 (aref (coff-object-symbols (car entry))
                                                       symbol-index))))
                            (patch-field! image position 4 value)))
                         (t (assembly-failure "Unsupported COFF relocation type ~D" type))))))))))

;;; The linker

(defun find-entry-address (name globals)
  (let ((name (coff-name name)))
    (or (gethash name globals)
        (loop for symbol being the hash-keys of globals using (hash-value address)
              when (string-equal symbol name) return address)
        (assembly-failure "Entry symbol ~A is not defined" name))))

(defun link-objects (objects pathname &key imports (entry :main) (image-base #x140000000)
                                        (subsystem :gui))
  "Links OBJECTS (pathnames or COFF-OBJECTs) into a PE32+ executable at PATHNAME whose
entry point is the external symbol ENTRY.  Undefined symbols are resolved against the IAT
symbols of IMPORTS.  Returns the pathname and an alist of (symbol-name . rva) for the
external symbols."
  (let* ((objects (mapcar (lambda (object)
                            (if (coff-object-p object) object (read-coff-object object)))
                          objects))
         (entries (mapcar (lambda (object)
                            (cons object (make-array (length (coff-object-sections object))
                                                     :initial-element nil)))
                          objects))
         (text-size (group-size objects :text))
         (data-size (group-size objects :data))
         (data-rva (+ +pe-text-rva+ (round-up (max text-size 1) +pe-section-alignment+)))
         (idata-rva (+ data-rva (if (plusp data-size)
                                    (round-up data-size +pe-section-alignment+)
                                    0)))
         (text (place-sections entries :text +pe-text-rva+))
         (data (place-sections entries :data data-rva))
         (globals (collect-globals entries))
         (imports-table (make-hash-table :test #'equal)))
    (multiple-value-bind (idata iat-symbols directories)
        (if imports (build-import-section imports idata-rva) (values nil '() '()))
      (loop for (symbol . rva) in iat-symbols
            do (setf (gethash (coff-name symbol) imports-table) rva))
      (apply-relocations! entries :text text +pe-text-rva+ globals imports-table image-base)
      (apply-relocations! entries :data data data-rva globals imports-table image-base)
      (let ((entry-rva (find-entry-address entry globals)))
        (with-open-file (stream pathname :direction :output
                                         :element-type '(unsigned-byte 8)
                                         :if-exists :supersede)
          (write-pe-image stream
                          (append (list (make-pe-section ".text" +pe-text-rva+ text #x60000020))
                                  (and (plusp data-size)
                                       (list (make-pe-section ".data" data-rva data #xC0000040)))
                                  (and idata
                                       (list (make-pe-section ".idata" idata-rva idata
                                                              #xC0000040))))
                          entry-rva image-base subsystem
                          (and idata
                               (list (cons 1 (getf directories :import-directory))
                                     (cons 12 (getf directories :iat))))))
        (values pathname
                (sort (loop for name being the hash-keys of globals using (hash-value rva)
                            collect (cons name rva))
                      #'< :key #'cdr))))))
