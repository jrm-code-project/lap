;;; -*- mode: lisp; -*-

(defpackage "LAP"
  (:shadow "DISASSEMBLE")
  (:shadowing-import-from "FUNCTION" "COMPOSE" "INVERSE")
  (:shadowing-import-from "NAMED-LET" "LET" "NAMED-LAMBDA")
  (:shadowing-import-from "SERIES"
                          "DEFUN"
                          "FUNCALL"
                          ;; "LET"
                          "LET*"
                          "MULTIPLE-VALUE-BIND")
  (:use "COMMON-LISP" "ALEXANDRIA" "FOLD" "FUNCTION" "NAMED-LET" "SERIES")
  (:export "ASSEMBLE"
           "ASSEMBLE-PE-EXECUTABLE"
           "ASSEMBLE-TO-FILE"
           "ASSEMBLE-TO-OBJECT"
           "ASSEMBLY-ERROR"
           "BUILD-IMPORT-SECTION"
           "DISASSEMBLE"
           "DUMP-COFF-FILE"
           "EMIT-COFF-OBJECT"
           "LINK-OBJECTS"
           "PEEPHOLE"
           "PROGRAM-COFF-SYMBOLS"
           "READ-COFF-OBJECT"
           "READ-LAP-PROGRAM"))
