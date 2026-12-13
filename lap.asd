;;; -*- mode: lisp; -*-

(defsystem "lap"
  :description "Lisp Assembly Program"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("alexandria" "fold" "function" "named-let" "series")
  :components ((:file "package")
               (:file "lap" :depends-on ("package"))
               (:file "lap-disassembler" :depends-on ("lap" "package"))
               (:file "lap-disassembler-system" :depends-on ("lap-disassembler"))
               (:file "lap-disassembler-legacy" :depends-on ("lap-disassembler"))
               (:file "lap-disassembler-evex" :depends-on ("lap-disassembler"))
               (:file "lap-disassembler-extra" :depends-on ("lap-disassembler-evex"))
               (:file "lap-assembler-core" :depends-on ("lap"))
               (:file "lap-assembler-table" :depends-on ("lap-assembler-core"
                                                         "lap-disassembler-extra"
                                                         "lap-disassembler-system"
                                                         "lap-disassembler-legacy"))
               (:file "lap-assembler" :depends-on ("lap-assembler-table"))
               (:file "lap-peephole" :depends-on ("lap-assembler"))
               (:file "lap-coff" :depends-on ("lap-assembler"))
               (:file "lap-sections" :depends-on ("lap-coff"))
               (:file "lap-pe-imports" :depends-on ("lap-assembler"))
               (:file "lap-pe" :depends-on ("lap-coff" "lap-pe-imports"))
               (:file "lap-linker" :depends-on ("lap-pe"))
               (:file "lap-dump" :depends-on ("lap-linker" "lap-disassembler"))))

(defsystem "lap-test"
  :description "Tests for the Lisp Assembly Program"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("alexandria" "fiveam" "fold" "function" "lap" "named-let" "series")
  :components ((:file "lap-test")
               (:file "lap-coff-tests" :depends-on ("lap-test"))
               (:file "lap-sections-tests" :depends-on ("lap-coff-tests"))
               (:file "lap-pe-imports-tests" :depends-on ("lap-sections-tests"))
               (:file "lap-pe-tests" :depends-on ("lap-pe-imports-tests"))
               (:file "lap-linker-tests" :depends-on ("lap-pe-tests"))
               (:file "lap-dump-tests" :depends-on ("lap-linker-tests"))))
