;;; -*- mode: lisp; -*-

(in-package "LAP")

(fiveam:in-suite lap-suite)

(defparameter *sample-imports*
  '((:dll "USER32.DLL" :functions (("MessageBoxA" :__iat_messageboxa)))
    (:dll "KERNEL32.DLL" :functions (("ExitProcess" :__iat_exitprocess)))))

(defun c-string-at (bytes offset)
  (map 'string #'code-char (subseq bytes offset (position 0 bytes :start offset))))

(fiveam:test (pe-imports :suite lap-suite)
  (multiple-value-bind (bytes symbols directories) (build-import-section *sample-imports* #x2000)
    (flet ((u32-at (offset) (u32 bytes offset))
           (u64-at (offset) (logior (u32 bytes offset) (ash (u32 bytes (+ offset 4)) 32)))
           (offset (rva) (- rva #x2000)))
      (fiveam:is (equal '(:import-directory (#x2000 60)) (subseq directories 0 2)))
      ;; USER32 descriptor
      (let ((ilt (offset (u32-at 0)))
            (name (offset (u32-at 12)))
            (iat (offset (u32-at 16))))
        (fiveam:is (= 0 (u32-at 4)))
        (fiveam:is (= 0 (u32-at 8)))
        (fiveam:is (string= "USER32.DLL" (c-string-at bytes name)))
        (fiveam:is (= (u64-at ilt) (u64-at iat)))
        (fiveam:is (zerop (u64-at (+ ilt 8))))
        (fiveam:is (zerop (u64-at (+ iat 8))))
        (let ((entry (offset (u64-at ilt))))
          (fiveam:is (zerop (logand entry 1)))
          (fiveam:is (zerop (u16 bytes entry)))
          (fiveam:is (string= "MessageBoxA" (c-string-at bytes (+ entry 2)))))
        (fiveam:is (= (cdr (assoc :__iat_messageboxa symbols)) (+ #x2000 iat))))
      ;; KERNEL32 descriptor and terminator
      (let ((iat (offset (u32-at 36))))
        (fiveam:is (string= "KERNEL32.DLL" (c-string-at bytes (offset (u32-at 32)))))
        (fiveam:is (= (cdr (assoc :__iat_exitprocess symbols)) (+ #x2000 iat)))
        (fiveam:is (string= "ExitProcess"
                            (c-string-at bytes (+ 2 (offset (u64-at iat)))))))
      (fiveam:is (every #'zerop (subseq bytes 40 60)))
      (fiveam:is (= 2 (length symbols)))
      (fiveam:is (zerop (mod (second (getf directories :iat)) 8))))))

(fiveam:test (pe-imports-errors :suite lap-suite)
  (fiveam:signals assembly-error
    (build-import-section '((:dll "A.DLL" :functions (("f" :x) ("g" :x)))) 0))
  (fiveam:signals assembly-error
    (build-import-section `((:dll "A.DLL" :functions ((,(string (code-char 233)) :x)))) 0))
  (multiple-value-bind (bytes symbols) (build-import-section '() #x1000)
    (fiveam:is (= 24 (length bytes)))
    (fiveam:is (null symbols))))
