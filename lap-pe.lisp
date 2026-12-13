;;; -*- mode: lisp; -*-

;;; Linking a LAP program into a PE32+ (x86-64) executable.
;;;
;;; (read-lap-program source) => program
;;; (assemble-pe-executable program imports pathname &key entry image-base subsystem)
;;;
;;; The image has two sections: .text (the program, including its data) at RVA #x1000 and
;;; .idata (import tables, see lap-pe-imports.lisp) after it.  The program refers to import
;;; address table slots with the symbols named in IMPORTS, for example
;;; (call (@ (+ :rip :__iat_messageboxa))); they are resolved as external labels.

(in-package "LAP")

(defconstant +pe-section-alignment+ #x1000)
(defconstant +pe-file-alignment+ #x200)
(defconstant +pe-text-rva+ #x1000)

;;; Reading C-style string escapes

(defun read-escaped-string (stream character)
  "Reads a string in which \\0 \\n \\r \\t \\\\ \\\" and \\xHH are escapes."
  (declare (ignore character))
  (with-output-to-string (out)
    (loop for char = (read-char stream t nil t)
          do (cond ((char= char #\") (return))
                   ((char= char #\\)
                    (let ((escape (read-char stream t nil t)))
                      (case escape
                        (#\0 (write-char (code-char 0) out))
                        (#\n (write-char (code-char 10) out))
                        (#\r (write-char (code-char 13) out))
                        (#\t (write-char (code-char 9) out))
                        (#\x (let ((digits (coerce (list (read-char stream t nil t)
                                                         (read-char stream t nil t))
                                                   'string)))
                               (write-char (code-char (parse-integer digits :radix 16)) out)))
                        (t (write-char escape out)))))
                   (t (write-char char out))))))

(defparameter *lap-readtable*
  (let ((readtable (copy-readtable nil)))
    (set-macro-character #\" #'read-escaped-string nil readtable)
    readtable))

(defun read-lap-program (source)
  "Reads the LAP items in SOURCE (a string, pathname or stream) in the LAP package.
Strings accept C-style escapes such as \\0."
  (flet ((read-items (stream)
           (let ((*package* (find-package "LAP"))
                 (*readtable* *lap-readtable*))
             (loop for item = (read stream nil stream)
                   until (eq item stream)
                   collect item))))
    (etypecase source
      (string (with-input-from-string (stream source) (read-items stream)))
      (pathname (with-open-file (stream source) (read-items stream)))
      (stream (read-items source)))))

;;; The executable writer

(defun pe-subsystem-number (subsystem)
  (ecase subsystem (:native 1) (:gui 2) (:console 3) (:efi-application 10)))

(defstruct (pe-section (:constructor make-pe-section (name rva bytes characteristics)))
  (name "" :read-only t)
  (rva 0 :read-only t)
  (bytes #() :read-only t)
  (characteristics 0 :read-only t))

(defun pe-section-raw-size (section)
  (round-up (length (pe-section-bytes section)) +pe-file-alignment+))

(defun write-pe-image (stream sections entry-rva image-base subsystem directories)
  "Writes a PE32+ image of SECTIONS (a list of PE-SECTIONs in RVA order, the first holding
the code at +PE-TEXT-RVA+).  The headers occupy the first file-alignment-sized block."
  (let* ((headers-size (round-up (+ #x40 4 20 240 (* 40 (length sections)))
                                 +pe-file-alignment+))
         (last-section (car (last sections)))
         (code-size (reduce #'+ (remove-if-not (lambda (section)
                                                 (logtest #x20 (pe-section-characteristics
                                                                section)))
                                               sections)
                            :key #'pe-section-raw-size))
         (data-size (reduce #'+ (remove-if (lambda (section)
                                             (logtest #x20 (pe-section-characteristics
                                                            section)))
                                           sections)
                            :key #'pe-section-raw-size))
         (image-size (+ (pe-section-rva last-section)
                        (round-up (length (pe-section-bytes last-section))
                                  +pe-section-alignment+))))
    ;; DOS header
    (write-u16-le #x5A4D stream)
    (write-zero-pad 58 stream)
    (write-u32-le #x40 stream)
    ;; PE signature and COFF header
    (write-u32-le #x00004550 stream)
    (write-u16-le #x8664 stream)
    (write-u16-le (length sections) stream)
    (write-u32-le 0 stream)
    (write-u32-le 0 stream)
    (write-u32-le 0 stream)
    (write-u16-le 240 stream)
    ;; EFI images must stay loadable at any address, so RELOCS_STRIPPED is cleared; they have
    ;; no relocation directory and rely on position-independent code.  Native images (drivers)
    ;; are loaded anywhere too, with a base relocation directory of their own.
    (write-u16-le (if (member subsystem '(:efi-application :native)) #x0022 #x0023) stream)
    ;; Optional header (PE32+)
    (write-u16-le #x20B stream)
    (write-u8 14 stream)
    (write-u8 0 stream)
    (write-u32-le code-size stream)
    (write-u32-le data-size stream)
    (write-u32-le 0 stream)
    (write-u32-le entry-rva stream)
    (write-u32-le +pe-text-rva+ stream)
    (write-u64-le image-base stream)
    (write-u32-le +pe-section-alignment+ stream)
    (write-u32-le +pe-file-alignment+ stream)
    (dolist (version '(6 0 0 0 6 0)) (write-u16-le version stream))
    (write-u32-le 0 stream)
    (write-u32-le image-size stream)
    (write-u32-le headers-size stream)
    (write-u32-le 0 stream)
    (write-u16-le (pe-subsystem-number subsystem) stream)
    (write-u16-le #x8100 stream)
    (write-u64-le #x100000 stream)
    (write-u64-le #x1000 stream)
    (write-u64-le #x100000 stream)
    (write-u64-le #x1000 stream)
    (write-u32-le 0 stream)
    (write-u32-le 16 stream)
    (dotimes (index 16)
      (destructuring-bind (&optional (rva 0) (size 0)) (cdr (assoc index directories))
        (write-u32-le rva stream)
        (write-u32-le size stream)))
    ;; Section headers
    (let ((raw-offset headers-size))
      (dolist (section sections)
        (let ((name (pe-section-name section)))
          (write-byte-sequence (map 'vector #'char-code name) stream)
          (write-zero-pad (- 8 (length name)) stream)
          (write-u32-le (length (pe-section-bytes section)) stream)
          (write-u32-le (pe-section-rva section) stream)
          (write-u32-le (pe-section-raw-size section) stream)
          (write-u32-le raw-offset stream)
          (write-zero-pad 12 stream)
          (write-u32-le (pe-section-characteristics section) stream)
          (incf raw-offset (pe-section-raw-size section)))))
    (write-zero-pad (- headers-size (+ #x40 4 20 240 (* 40 (length sections)))) stream)
    (dolist (section sections)
      (write-byte-sequence (pe-section-bytes section) stream)
      (write-zero-pad (- (pe-section-raw-size section) (length (pe-section-bytes section)))
                      stream))))

(defun assemble-pe-executable (program imports pathname
                               &key (entry :main) (image-base #x140000000) (subsystem :gui))
  "Assembles PROGRAM, links it against IMPORTS (see BUILD-IMPORT-SECTION) and writes a PE32+
executable to PATHNAME whose entry point is the label ENTRY.  Returns the pathname and the
alist of (label . rva) for the program's labels."
  (let ((program (copy-list program)))
    (multiple-value-bind (trial-bytes)
        (multiple-value-bind (idata symbols) (build-import-section imports +pe-text-rva+)
          (declare (ignore idata))
          (assemble program :origin +pe-text-rva+ :externs symbols))
      (let ((idata-rva (+ +pe-text-rva+ (round-up (length trial-bytes) +pe-section-alignment+))))
        (multiple-value-bind (idata symbols directories) (build-import-section imports idata-rva)
          (multiple-value-bind (text labels) (assemble program :origin +pe-text-rva+
                                                               :externs symbols)
            (unless (= (length text) (length trial-bytes))
              (assembly-failure "Code size changed while linking"))
            (let ((entry-rva (cdr (assoc entry labels))))
              (unless entry-rva
                (assembly-failure "Entry label ~S is not defined" entry))
              (with-open-file (stream pathname :direction :output
                                               :element-type '(unsigned-byte 8)
                                               :if-exists :supersede)
                (write-pe-image stream
                                (list (make-pe-section ".text" +pe-text-rva+ text #x60000020)
                                      (make-pe-section ".idata" idata-rva idata #xC0000040))
                                entry-rva image-base subsystem
                                (list (cons 1 (getf directories :import-directory))
                                      (cons 12 (getf directories :iat)))))
              (values pathname labels))))))))
