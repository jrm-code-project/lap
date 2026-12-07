;;; -*- mode: lisp; -*-

(in-package "LAP")

(fiveam:in-suite lap-suite)

(fiveam:test (assemble-relocatable :suite lap-suite)
  (multiple-value-bind (code labels relocations)
      (assemble '((call :elsewhere) (lea :rax (@ (+ :rip :elsewhere))) (cmp (@ (+ :rip :flag)) 7 :byte)
                  (:data :qword :elsewhere) :here)
                :relocatable t)
    (declare (ignore labels))
    (fiveam:is (equal '((1 :elsewhere :rel32) (8 :elsewhere :rel32) (14 :flag :rel32)
                        (19 :elsewhere :addr64))
                      (mapcar (lambda (r) (list (first r) (second r) (third r))) relocations)))
    ;; the REL32 addend compensates for the bytes that follow the field
    (fiveam:is (equalp #(0 0 0 0) (subseq code 1 5)))
    (fiveam:is (equalp #(#xFF #xFF #xFF #xFF) (subseq code 14 18))))
  (fiveam:signals assembly-error (assemble '((call :elsewhere)))))

(defun link-test-program (name)
  (merge-pathnames name (uiop:temporary-directory)))

(fiveam:test (link-objects-executable :suite lap-suite)
  (let ((main-object (link-test-program "lap-link-main.obj"))
        (helper-object (link-test-program "lap-link-helper.obj"))
        (exe (link-test-program "lap-link-test.exe")))
    (unwind-protect
         (progn
           (assemble-to-object
            '((:global :main)
              (:label :main)
              (sub :rsp 40)
              (call (@ (+ :rip :helper-pointer)))
              (mov :ecx :eax)
              (call (@ (+ :rip :__iat_exitprocess)))
              (:label :helper-pointer)
              (:data :qword :helper))
            main-object)
           (assemble-to-object
            '((:global :helper)
              (:label :helper)
              (mov :eax (@ (+ :rip :answer)))
              (ret)
              (:align 4)
              (:label :answer)
              (:data :dword 42))
            helper-object)
           (multiple-value-bind (pathname symbols)
               (link-objects (list main-object helper-object) exe
                             :imports '((:dll "KERNEL32.DLL"
                                         :functions (("ExitProcess" :__iat_exitprocess))))
                             :subsystem :console)
             (declare (ignore pathname))
             (fiveam:is (< (cdr (assoc "HELPER" symbols :test #'string-equal))
                           (+ #x1000 #x100))))
           (let ((bytes (read-binary-file exe)))
             (fiveam:is (= #x5A4D (le-field bytes 0 2)))
             (fiveam:is (= 3 (le-field bytes (+ #x58 68) 2))))
           (fiveam:is (= 42 (nth-value 2 (uiop:run-program (namestring exe)
                                                           :ignore-error-status t)))))
      (dolist (file (list main-object helper-object exe))
        (ignore-errors (delete-file file))))))

(fiveam:test (link-objects-errors :suite lap-suite)
  (let ((object (link-test-program "lap-link-error.obj"))
        (exe (link-test-program "lap-link-error.exe")))
    (unwind-protect
         (progn
           (assemble-to-object '((:global :main) (:label :main) (call :missing) (ret)) object)
           (fiveam:signals assembly-error (link-objects (list object) exe))
           (fiveam:signals assembly-error (link-objects (list object object) exe)))
      (ignore-errors (delete-file object))
      (ignore-errors (delete-file exe)))))
