;;; -*- mode: lisp; -*-

(in-package "COMMON-LISP-USER")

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
           "CONSTANT-FORM?"
           "DEFLAPALIAS"
           "DEFLAPCONSTANT"
           "DEFLAPMACRO"
           "DISASSEMBLE"
           "DUMP-COFF-FILE"
           "EMIT-COFF-OBJECT"
           "EVAL-CONSTANT"
           "EXPAND-LAP-MACROS"
           "LAP-MACRO?"
           "LAP-MACROEXPAND-1"
           "LAP-MACROEXPAND-ITEM"
           "LINK-OBJECTS"
           "MAP-INSTRUCTIONS"
           "PEEPHOLE"
           "PROGRAM-COFF-SYMBOLS"
           "READ-COFF-OBJECT"
           "READ-LAP-PROGRAM"
           "SUBSTITUTE-ALIASES"))
