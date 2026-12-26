;;; -*- mode: lisp; -*-

(in-package "LAP")

(fiveam:in-suite lap-suite)

(deflapmacro constant-sections (value)
  `(:progn (def amount ,value)
           (:section :data) (:data :byte (1+ amount))
           (:section :text) (mov :eax amount)))

(fiveam:test (section-macro-constants :suite lap-suite)
  (let ((image (assemble-sections '((constant-sections 7)))))
    (fiveam:is (equalp '(#(8) #(#xB8 7 0 0 0))
                       (mapcar #'section-image-bytes (object-image-sections image)))))
  (fiveam:is (not (constant-form? 'amount))))

(deflapmacro alias-section ()
  '(:splice (:alias :result :eax) (:section :data) (:data :byte 7)))

(fiveam:test (section-macro-aliases :suite lap-suite)
  (let ((image (assemble-sections '((alias-section) (:section :text) (mov :result 7)))))
    (fiveam:is (equalp '(#(7) #(#xB8 7 0 0 0))
                       (mapcar #'section-image-bytes (object-image-sections image))))))

(fiveam:test (data-directives :suite lap-suite)
  (fiveam:is (equalp #(0 0 0) (assemble '((:data :zero 3)))))
  (fiveam:is (equalp #(5 0 0 0 0 0 0 0 0) (assemble '((:data :dword (:diff :b :a)) :a (:data :zero 5) :b))))
  (fiveam:is (equalp #(4 0 0 0 0 0 0 0) (assemble '((:data :dword (:rel :x)) (:data :zero 4) :x)))))

(fiveam:test (sections-uninterned-labels :suite lap-suite)
  "Uninterned labels get symbols by their names, so two in one object cannot share one."
  (flet ((program (first second) `(,first (ret) ,second (ret))))
    (fiveam:is (equal '("ONE" "TWO")
                      (mapcar #'object-symbol-name
                              (object-image-symbols (assemble-sections (program (make-symbol "ONE") (make-symbol "TWO")))))))
    (fiveam:signals assembly-error (assemble-sections (program (make-symbol "SAME") (make-symbol "SAME"))))))

(fiveam:test (sections-object :suite lap-suite)
  (let* ((program '((:section :text) (:global :f) (:type :f :function)
                    :f (call :g) (ret)
                    (:section :data) (:local :tbl) :tbl (:data :qword :f)
                    (:section :bss) :buf (:bss 64)))
         (path (merge-pathnames "lap-sections-test.obj" (uiop:temporary-directory))))
    (assemble-sections-to-object program path)
    (let* ((bytes (read-object path))
           (symbol-table (u32 bytes 8))
           (strings (+ symbol-table (* 18 (u32 bytes 12))))
           (entries (loop for i below (u32 bytes 12)
                          collect (symbol-entry bytes symbol-table i strings))))
      (unwind-protect
           (progn
             (fiveam:is (= 3 (u16 bytes 2)))
             (fiveam:is (string= ".text" (section-name bytes 20)))
             (fiveam:is (string= ".data" (section-name bytes 60)))
             (fiveam:is (string= ".bss" (section-name bytes 100)))
             (fiveam:is (= 64 (u32 bytes (+ 100 16))))
             (fiveam:is (zerop (u32 bytes (+ 100 20))))
             (fiveam:is (logtest #x80 (u32 bytes (+ 100 36))))
             (fiveam:is (equal '(2 3 3 2) (mapcar #'fourth (list (first entries) (second entries)
                                                                  (third entries) (fourth entries)))))
             (fiveam:is (equal '(1 2 3 0) (mapcar #'third entries)))
             (fiveam:is (= 1 (u16 bytes (+ 20 32))))
             (fiveam:is (= 1 (u16 bytes (+ 60 32)))))
        (ignore-errors (delete-file path))))))
