;;; -*- mode: lisp; -*-

(in-package "LAP")

(fiveam:in-suite lap-suite)

(defun dump-to-string (pathname &rest arguments)
  (with-output-to-string (stream)
    (apply #'dump-coff-file pathname :stream stream arguments)))

(fiveam:test (dump-object-and-image :suite lap-suite)
  (let ((object (merge-pathnames "lap-dump-test.obj" (uiop:temporary-directory)))
        (other (merge-pathnames "lap-dump-other.obj" (uiop:temporary-directory)))
        (exe (merge-pathnames "lap-dump-test.exe" (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (assemble-to-object
            '((:global :main) (:label :main) (sub :rsp 40) (call :elsewhere)
              (call (@ (+ :rip :__iat_exitprocess))) (:data :ascii :msg "hi\0"))
            object)
           (let ((text (dump-to-string object)))
             (fiveam:is (eq :object (dump-coff-file object :stream (make-broadcast-stream))))
             (dolist (expected '("COFF OBJECT" "AMD64" "SECTION #1 .text" "(sub :rsp 40)"
                                 "reloc REL32 ELSEWHERE" "reloc REL32 __IAT_EXITPROCESS"
                                 "SYMBOL TABLE" "EXTERNAL" "UNDEF"))
               (fiveam:is (search expected text) "missing ~S" expected)))
           (assemble-to-object '((:global :elsewhere) (:label :elsewhere) (ret)) other)
           (link-objects (list object other) exe
                         :imports '((:dll "KERNEL32.DLL"
                                     :functions (("ExitProcess" :__iat_exitprocess))))
                         :subsystem :console)
           (fiveam:is (eq :image (dump-coff-file exe :stream (make-broadcast-stream))))
           (let ((text (dump-to-string exe)))
             (dolist (expected '("PE IMAGE" "PE32+" "Windows console" "DATA DIRECTORIES"
                                 "Import" "SECTION .text" "SECTION .idata" "(sub :rsp 40)"
                                 "entry point" "IMPORTS" "KERNEL32.DLL" "ExitProcess"))
               (fiveam:is (search expected text) "missing ~S" expected))))
      (ignore-errors (delete-file object))
      (ignore-errors (delete-file other))
      (ignore-errors (delete-file exe)))))
