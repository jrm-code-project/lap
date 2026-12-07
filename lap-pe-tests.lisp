;;; -*- mode: lisp; -*-

(in-package "LAP")

(fiveam:in-suite lap-suite)

(fiveam:test (lap-source-reader :suite lap-suite)
  (fiveam:is (equal (list (list :data :ascii :title (format nil "A~CB" (code-char 0))))
                    (read-lap-program "(:data :ascii :title \"A\\0B\")")))
  (fiveam:is (equal (list (string (code-char 65)) (format nil "~C" #\Newline))
                    (read-lap-program "\"\\x41\" \"\\n\"")))
  (fiveam:is (equal '((xor :ecx :ecx)) (read-lap-program "(xor :ECX :ecx) ; comment"))))

(fiveam:test (assembler-data-and-externs :suite lap-suite)
  (fiveam:is (equalp #(104 105 0)
                     (assemble '((:data :asciz "hi")))))
  (fiveam:is (equalp #(104 105 0 111)
                     (assemble '((:data :ascii :s "hi") (:data :byte 0) (:data :ascii "o")))))
  (fiveam:is (equal '((:s . 0)) (nth-value 1 (assemble '((:data :ascii :s "hi"))))))
  (fiveam:is (equal '(#xFF #x15 #xFA #x0F 0 0)
                    (coerce (assemble '((call (@ (+ :rip :slot)))) :origin #x1000
                                      :externs '((:slot . #x2000)))
                            'list)))
  (fiveam:signals assembly-error
    (assemble '(:slot) :externs '((:slot . 0)))))

(fiveam:test (pe-executable :suite lap-suite)
  (let* ((path (merge-pathnames "lap-pe-test.exe" (uiop:temporary-directory)))
         (program (read-lap-program
                   "(:data :ascii :msg \"hi\\0\") (:label :main) (xor :ecx :ecx)
                    (lea :rdx (@ (+ :rip :msg))) (call (@ (+ :rip :__iat_exitprocess))) (ret)"))
         (imports '((:dll "KERNEL32.DLL" :functions (("ExitProcess" :__iat_exitprocess))))))
    (unwind-protect
         (multiple-value-bind (pathname labels) (assemble-pe-executable program imports path)
           (declare (ignore pathname))
           (let ((bytes (read-object path)))
             (fiveam:is (= #x5A4D (u16 bytes 0)))
             (fiveam:is (= #x00004550 (u32 bytes #x40)))
             (fiveam:is (= #x8664 (u16 bytes #x44)))
             (fiveam:is (= 2 (u16 bytes #x46)))
             (fiveam:is (= #x20B (u16 bytes #x58)))
             (fiveam:is (= (cdr (assoc :main labels)) (u32 bytes (+ #x58 16))))
             (fiveam:is (zerop (mod (length bytes) #x200)))
             (fiveam:is (string= ".text" (section-name bytes #x148)))
             (fiveam:is (string= ".idata" (section-name bytes (+ #x148 40))))
             (fiveam:is (= #x2000 (u32 bytes (+ #x148 40 12))))
             ;; xor (2) + lea (7) precede the call; its target must be inside .idata
             (let* ((main (cdr (assoc :main labels)))
                    (call-offset (+ #x200 (- main #x1000) 2 7))
                    (rva-after (+ main 2 7 6))
                    (target (+ rva-after (let ((disp (u32 bytes (+ call-offset 2))))
                                           (if (>= disp #x80000000) (- disp #x100000000) disp)))))
               (fiveam:is (= #xFF (aref bytes call-offset)))
               (fiveam:is (<= #x2000 target (+ #x2000 (u32 bytes (+ #x148 40 8))))))))
      (ignore-errors (delete-file path)))))
