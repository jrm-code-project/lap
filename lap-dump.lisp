;;; -*- mode: lisp; -*-

;;; A dumper for COFF object files and PE32/PE32+ executables, in the spirit of
;;; dumpbin / objdump.
;;;
;;; (dump-coff-file pathname &key stream disassemble hex-limit) => format keyword
;;;
;;; The file kind is detected from its first bytes: an "MZ" stub starts a PE image,
;;; anything else is read as a COFF object.  Both dumps list the headers, the section
;;; table and (for objects) the relocations and symbol table; PE dumps also list the data
;;; directories, imports and exports.  Executable sections of AMD64 files are
;;; disassembled with DISASSEMBLE's decoder, annotating relocations and branch targets;
;;; other sections are hex dumped, up to HEX-LIMIT bytes each (NIL for all).

(in-package "LAP")

;;; Names

(defparameter *machine-names*
  '((#x14C . "I386") (#x8664 . "AMD64") (#xAA64 . "ARM64") (#x1C4 . "ARMNT") (0 . "UNKNOWN")))

(defparameter *section-flag-names*
  '((#x00000020 . "CODE") (#x00000040 . "INITIALIZED_DATA") (#x00000080 . "UNINITIALIZED_DATA")
    (#x00000200 . "LNK_INFO") (#x00000800 . "LNK_REMOVE") (#x00001000 . "LNK_COMDAT")
    (#x01000000 . "LNK_NRELOC_OVFL") (#x02000000 . "DISCARDABLE") (#x04000000 . "NOT_CACHED")
    (#x08000000 . "NOT_PAGED") (#x10000000 . "SHARED") (#x20000000 . "EXECUTE")
    (#x40000000 . "READ") (#x80000000 . "WRITE")))

(defparameter *file-flag-names*
  '((#x0001 . "RELOCS_STRIPPED") (#x0002 . "EXECUTABLE_IMAGE") (#x0004 . "LINE_NUMS_STRIPPED")
    (#x0008 . "LOCAL_SYMS_STRIPPED") (#x0020 . "LARGE_ADDRESS_AWARE")
    (#x0100 . "32BIT_MACHINE") (#x0200 . "DEBUG_STRIPPED") (#x1000 . "SYSTEM")
    (#x2000 . "DLL")))

(defparameter *dll-flag-names*
  '((#x0020 . "HIGH_ENTROPY_VA") (#x0040 . "DYNAMIC_BASE") (#x0080 . "FORCE_INTEGRITY")
    (#x0100 . "NX_COMPAT") (#x0200 . "NO_ISOLATION") (#x0400 . "NO_SEH") (#x0800 . "NO_BIND")
    (#x4000 . "GUARD_CF") (#x8000 . "TERMINAL_SERVER_AWARE")))

(defparameter *subsystem-names*
  '((1 . "native") (2 . "Windows GUI") (3 . "Windows console") (9 . "Windows CE")
    (10 . "EFI application")))

(defparameter *directory-names*
  '("Export" "Import" "Resource" "Exception" "Certificate" "Base relocation" "Debug"
    "Architecture" "Global ptr" "TLS" "Load config" "Bound import" "IAT" "Delay import"
    "CLR header" "Reserved"))

(defparameter *relocation-type-names*
  #("ABSOLUTE" "ADDR64" "ADDR32" "ADDR32NB" "REL32" "REL32_1" "REL32_2" "REL32_3" "REL32_4"
    "REL32_5" "SECTION" "SECREL" "SECREL7" "TOKEN" "SREL32" "PAIR" "SSPAN32"))

(defparameter *storage-class-names*
  '((0 . "NULL") (2 . "EXTERNAL") (3 . "STATIC") (6 . "LABEL") (101 . "FUNCTION")
    (103 . "FILE") (105 . "WEAK_EXTERNAL") (104 . "SECTION")))

(defun flag-names (value table)
  (loop for (bit . name) in table when (logtest value bit) collect name))

(defun machine-name (machine)
  (or (cdr (assoc machine *machine-names*)) (format nil "~4,'0X" machine)))

(defun relocation-type-name (type)
  (if (< type (length *relocation-type-names*))
      (aref *relocation-type-names* type)
      (format nil "TYPE_~D" type)))

;;; Helpers

(defun dump-flags (stream label value table)
  (format stream "  ~A: 0x~X~@[ (~{~A~^ | ~})~]~%" label value (flag-names value table)))

(defun c-string-at (bytes offset)
  (if (< offset (length bytes))
      (bytes-string bytes offset (or (position 0 bytes :start offset) (length bytes)))
      ""))

(defun dump-hex (stream bytes start end limit &optional (address start))
  "Prints BYTES from START below END as address, hex and ASCII columns."
  (let ((stop (if limit (min end (+ start limit)) end)))
    (loop for line from start below stop by 16
          do (let ((count (min 16 (- stop line))))
               (format stream "    ~8,'0X  " (+ address (- line start)))
               (dotimes (i 16)
                 (if (< i count)
                     (format stream "~2,'0X " (aref bytes (+ line i)))
                     (write-string "   " stream)))
               (write-string " " stream)
               (dotimes (i count)
                 (let ((code (aref bytes (+ line i))))
                   (write-char (if (<= 32 code 126) (code-char code) #\.) stream)))
               (terpri stream)))
    (when (< stop end)
      (format stream "    ... ~D more bytes~%" (- end stop)))))

(defun dump-disassembly (stream bytes start end address annotations)
  "Disassembles BYTES from START below END.  ADDRESS is the address of START.
ANNOTATIONS is a function from (offset length) to a list of strings printed after the line."
  (let ((cursor (make-cursor bytes start end))
        (*package* (find-package "LAP"))
        (*print-case* :downcase)
        (*print-pretty* nil))
    (loop while (< (cursor-position cursor) end)
          do (let ((here (cursor-position cursor)))
               (multiple-value-bind (instruction target)
                   (handler-case (decode-instruction! cursor)
                     (decode-failure ()
                       (setf (cursor-position cursor) (1+ here))
                       (values (list :data :byte (aref bytes here)) nil)))
                 (let ((length (- (cursor-position cursor) here)))
                   (format stream "    ~8,'0X  ~{~2,'0X~^ ~}~VT~S~@[  ; -> ~8,'0X~]~{  ; ~A~}~%"
                           (+ address (- here start))
                           (coerce (subseq bytes here (+ here length)) 'list)
                           (+ 14 (* 3 8))
                           instruction
                           (and target (+ address (- target start)))
                           (funcall annotations (- here start) length))))))))

;;; COFF objects

(defun coff-symbol-label (object index)
  (let ((symbol (and (< -1 index (length (coff-object-symbols object)))
                     (aref (coff-object-symbols object) index))))
    (if symbol (coff-symbol-name symbol) (format nil "<bad symbol ~D>" index))))

(defun dump-object-section (stream object bytes section index disassemble hex-limit)
  (let* ((header (+ +coff-header-size+ (le-field bytes 16 2) (* +coff-section-header-size+ index)))
         (characteristics (coff-section-characteristics section))
         (contents (coff-section-bytes section))
         (relocations (coff-section-relocations section))
         (alignment-power (ldb (byte 4 20) characteristics)))
    (format stream "~%SECTION #~D ~A~%" (1+ index) (coff-section-name section))
    (format stream "  size: 0x~X  file offset: 0x~X  relocations: ~D (at 0x~X)~%"
            (length contents) (le-field bytes (+ header 20) 4) (length relocations)
            (le-field bytes (+ header 24) 4))
    (dump-flags stream "flags" characteristics *section-flag-names*)
    (when (plusp alignment-power)
      (format stream "  alignment: ~D bytes~%" (ash 1 (1- alignment-power))))
    (when relocations
      (format stream "  Relocations:~%    OFFSET    TYPE        SYMBOL~%")
      (dolist (relocation relocations)
        (destructuring-bind (offset symbol type) relocation
          (format stream "    ~8,'0X  ~10A  ~A~%" offset (relocation-type-name type)
                  (coff-symbol-label object symbol)))))
    (cond ((logtest characteristics #x80) nil)
          ((zerop (length contents)) nil)
          ((and disassemble (logtest characteristics #x20000000)
                (= (le-field bytes 0 2) +coff-machine-amd64+))
           (format stream "  Disassembly:~%")
           (dump-disassembly
            stream contents 0 (length contents) 0
            (lambda (offset length)
              (loop for (relocation-offset symbol type) in relocations
                    when (< (1- offset) relocation-offset (+ offset length))
                      collect (format nil "reloc ~A ~A" (relocation-type-name type)
                                      (coff-symbol-label object symbol))))))
          (t (format stream "  Raw data:~%")
             (dump-hex stream contents 0 (length contents) hex-limit)))))

(defun dump-object-symbols (stream object)
  (format stream "~%SYMBOL TABLE (~D entries)~%" (length (coff-object-symbols object)))
  (format stream "  INDEX  VALUE     SECTION  CLASS          NAME~%")
  (loop for symbol across (coff-object-symbols object)
        for index from 0
        when symbol
          do (let ((section (coff-symbol-section symbol)))
               (format stream "  ~5D  ~8,'0X  ~A  ~14A ~A~%" index (coff-symbol-value symbol)
                       (case section
                         (0 "UNDEF  ")
                         (-1 "ABS    ")
                         (-2 "DEBUG  ")
                         (t (format nil "~3D    " section)))
                       (or (cdr (assoc (coff-symbol-class symbol) *storage-class-names*))
                           (coff-symbol-class symbol))
                       (coff-symbol-name symbol)))))

(defun dump-coff-object (stream bytes name disassemble hex-limit)
  (let ((object (parse-coff-object bytes name))
        (machine (le-field bytes 0 2)))
    (format stream "COFF OBJECT ~A~%" name)
    (format stream "  machine: ~A (0x~4,'0X)~%" (machine-name machine) machine)
    (format stream "  sections: ~D~%  timestamp: ~D~%  symbols: ~D (at 0x~X)~%"
            (le-field bytes 2 2) (le-field bytes 4 4) (le-field bytes 12 4) (le-field bytes 8 4))
    (dump-flags stream "characteristics" (le-field bytes 18 2) *file-flag-names*)
    (loop for section across (coff-object-sections object)
          for index from 0
          do (dump-object-section stream object bytes section index disassemble hex-limit))
    (dump-object-symbols stream object)
    object))

;;; PE images

(defstruct (pe-header (:constructor make-pe-header
                          (pe-offset machine section-count plus? entry image-base
                           sections directories subsystem)))
  (pe-offset 0 :read-only t)
  (machine 0 :read-only t)
  (section-count 0 :read-only t)
  (plus? t :read-only t)
  (entry 0 :read-only t)
  (image-base 0 :read-only t)
  (sections '() :read-only t)
  (directories '() :read-only t)
  (subsystem 0 :read-only t))

(defstruct (pe-section-info (:constructor make-pe-section-info
                                (name virtual-size rva raw-size raw-offset characteristics)))
  (name "" :read-only t)
  (virtual-size 0 :read-only t)
  (rva 0 :read-only t)
  (raw-size 0 :read-only t)
  (raw-offset 0 :read-only t)
  (characteristics 0 :read-only t))

(defun parse-pe-header (bytes)
  (unless (and (>= (length bytes) #x40) (= (le-field bytes 0 2) #x5A4D))
    (assembly-failure "Missing MZ header"))
  (let ((pe (le-field bytes #x3C 4)))
    (unless (and (<= (+ pe 24) (length bytes)) (= (le-field bytes pe 4) #x00004550))
      (assembly-failure "Missing PE signature"))
    (let* ((section-count (le-field bytes (+ pe 6) 2))
           (optional-size (le-field bytes (+ pe 20) 2))
           (optional (+ pe 24))
           (magic (le-field bytes optional 2))
           (plus? (= magic #x20B))
           (directory-count-offset (+ optional (if plus? 108 92)))
           (directory-count (min 16 (le-field bytes directory-count-offset 4)))
           (sections-start (+ optional optional-size)))
      (unless (member magic '(#x10B #x20B))
        (assembly-failure "Unknown optional header magic 0x~X" magic))
      (make-pe-header
       pe (le-field bytes (+ pe 4) 2) section-count plus?
       (le-field bytes (+ optional 16) 4)
       (if plus? (le-field bytes (+ optional 24) 8) (le-field bytes (+ optional 28) 4))
       (loop for i below section-count
             for header = (+ sections-start (* 40 i))
             collect (make-pe-section-info
                      (string-right-trim '(#\Nul) (bytes-string bytes header (+ header 8)))
                      (le-field bytes (+ header 8) 4) (le-field bytes (+ header 12) 4)
                      (le-field bytes (+ header 16) 4) (le-field bytes (+ header 20) 4)
                      (le-field bytes (+ header 36) 4)))
       (loop for i below directory-count
             for base = (+ directory-count-offset 4 (* 8 i))
             collect (list (le-field bytes base 4) (le-field bytes (+ base 4) 4)))
       (le-field bytes (+ optional 68) 2)))))

(defun pe-rva-offset (header rva)
  "The file offset of RVA, or NIL when no section holds it."
  (loop for section in (pe-header-sections header)
        when (and (<= (pe-section-info-rva section) rva)
                  (< rva (+ (pe-section-info-rva section)
                            (max (pe-section-info-virtual-size section)
                                 (pe-section-info-raw-size section)))))
          return (+ (pe-section-info-raw-offset section) (- rva (pe-section-info-rva section)))))

(defun dump-pe-imports (stream bytes header)
  (destructuring-bind (rva size) (or (second (pe-header-directories header)) '(0 0))
    (when (and (plusp rva) (plusp size) (pe-rva-offset header rva))
      (format stream "~%IMPORTS~%")
      (let ((thunk-size (if (pe-header-plus? header) 8 4)))
        (loop for descriptor = (pe-rva-offset header rva) then (+ descriptor 20)
              for lookup = (le-field bytes descriptor 4)
              for name = (le-field bytes (+ descriptor 12) 4)
              for iat = (le-field bytes (+ descriptor 16) 4)
              until (and (zerop lookup) (zerop name) (zerop iat))
              do (format stream "  ~A  (import address table at RVA 0x~X)~%"
                         (c-string-at bytes (or (pe-rva-offset header name) 0)) iat)
                 (let ((table (pe-rva-offset header (if (zerop lookup) iat lookup))))
                   (loop for entry-offset from table by thunk-size
                         for entry = (le-field bytes entry-offset thunk-size)
                         for slot from iat by thunk-size
                         until (zerop entry)
                         do (if (logbitp (1- (* 8 thunk-size)) entry)
                                (format stream "    0x~X  ordinal ~D~%" slot (ldb (byte 16 0) entry))
                                (let ((hint-name (pe-rva-offset header (ldb (byte 31 0) entry))))
                                  (format stream "    0x~X  ~A  (hint ~D)~%" slot
                                          (c-string-at bytes (+ hint-name 2))
                                          (le-field bytes hint-name 2)))))))))))

(defun dump-pe-exports (stream bytes header)
  (destructuring-bind (rva size) (or (first (pe-header-directories header)) '(0 0))
    (when (and (plusp rva) (plusp size) (pe-rva-offset header rva))
      (let* ((base (pe-rva-offset header rva))
             (name-count (le-field bytes (+ base 24) 4))
             (functions (pe-rva-offset header (le-field bytes (+ base 28) 4)))
             (names (pe-rva-offset header (le-field bytes (+ base 32) 4)))
             (ordinals (pe-rva-offset header (le-field bytes (+ base 36) 4)))
             (ordinal-base (le-field bytes (+ base 16) 4)))
        (format stream "~%EXPORTS (~A)~%"
                (c-string-at bytes (or (pe-rva-offset header (le-field bytes (+ base 12) 4)) 0)))
        (dotimes (i name-count)
          (let ((ordinal (le-field bytes (+ ordinals (* 2 i)) 2)))
            (format stream "  ~5D  ~8,'0X  ~A~%" (+ ordinal-base ordinal)
                    (le-field bytes (+ functions (* 4 ordinal)) 4)
                    (c-string-at bytes (pe-rva-offset header
                                                      (le-field bytes (+ names (* 4 i)) 4))))))))))

(defun dump-pe-image (stream bytes name disassemble hex-limit)
  (let* ((header (parse-pe-header bytes))
         (pe (pe-header-pe-offset header))
         (optional (+ pe 24))
         (plus? (pe-header-plus? header))
         (machine (pe-header-machine header)))
    (format stream "PE IMAGE ~A~%" name)
    (format stream "  machine: ~A (0x~4,'0X)~%  format: ~A~%  sections: ~D~%  timestamp: ~D~%"
            (machine-name machine) machine (if plus? "PE32+" "PE32")
            (pe-header-section-count header) (le-field bytes (+ pe 8) 4))
    (dump-flags stream "characteristics" (le-field bytes (+ pe 22) 2) *file-flag-names*)
    (format stream "  entry point: 0x~X~%  image base: 0x~X~%  section alignment: 0x~X~%  file alignment: 0x~X~%  image size: 0x~X~%  headers size: 0x~X~%"
            (pe-header-entry header) (pe-header-image-base header)
            (le-field bytes (+ optional 32) 4) (le-field bytes (+ optional 36) 4)
            (le-field bytes (+ optional 56) 4) (le-field bytes (+ optional 60) 4))
    (format stream "  subsystem: ~A (~D)~%"
            (or (cdr (assoc (pe-header-subsystem header) *subsystem-names*)) "unknown")
            (pe-header-subsystem header))
    (dump-flags stream "dll characteristics" (le-field bytes (+ optional 70) 2) *dll-flag-names*)
    (format stream "~%DATA DIRECTORIES~%")
    (loop for (rva size) in (pe-header-directories header)
          for directory-name in *directory-names*
          when (or (plusp rva) (plusp size))
            do (format stream "  ~16A RVA 0x~8,'0X  size 0x~X~%" directory-name rva size))
    (dolist (section (pe-header-sections header))
      (let ((characteristics (pe-section-info-characteristics section))
            (start (pe-section-info-raw-offset section))
            (size (min (pe-section-info-raw-size section) (pe-section-info-virtual-size section)
                       (max 0 (- (length bytes) (pe-section-info-raw-offset section)))))
            (rva (pe-section-info-rva section))
            (image-base (pe-header-image-base header)))
        (format stream "~%SECTION ~A~%" (pe-section-info-name section))
        (format stream "  virtual size: 0x~X  RVA: 0x~X  raw size: 0x~X  file offset: 0x~X~%"
                (pe-section-info-virtual-size section) rva (pe-section-info-raw-size section)
                start)
        (dump-flags stream "flags" characteristics *section-flag-names*)
        (cond ((zerop size))
              ((and disassemble (logtest characteristics #x20000000)
                    (= machine +coff-machine-amd64+))
               (format stream "  Disassembly (addresses are RVAs; entry point is 0x~X):~%"
                       (pe-header-entry header))
               (dump-disassembly stream bytes start (+ start size) rva
                                 (lambda (offset length)
                                   (declare (ignore length))
                                   (and (= (+ rva offset) (pe-header-entry header))
                                        (list (format nil "entry point (VA 0x~X)"
                                                      (+ image-base rva offset)))))))
              (t (format stream "  Raw data:~%")
                 (dump-hex stream bytes start (+ start size) hex-limit rva)))))
    (dump-pe-imports stream bytes header)
    (dump-pe-exports stream bytes header)
    header))

;;; Entry point

(defun dump-coff-file (pathname &key (stream *standard-output*) (disassemble t)
                                  (hex-limit 256))
  "Prints a description of the COFF object or PE image at PATHNAME to STREAM.  Returns
:OBJECT or :IMAGE."
  (let ((bytes (read-binary-file pathname))
        (name (file-namestring pathname)))
    (cond ((and (>= (length bytes) 2) (= (le-field bytes 0 2) #x5A4D))
           (dump-pe-image stream bytes name disassemble hex-limit)
           :image)
          (t (dump-coff-object stream bytes name disassemble hex-limit)
             :object))))
