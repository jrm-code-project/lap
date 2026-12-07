;;; -*- mode: lisp; -*-

;;; Peephole optimizer for LAP programs.
;;;
;;; (peephole program) => program
;;;
;;; PROGRAM is a list of LAP items (see lap-grammar.md).  The result is a list of items
;;; with the same behavior that assembles to fewer or equal bytes.  Rules that change the
;;; arithmetic flags only fire when the flags are dead: the instructions that follow
;;; overwrite them before anything can read them.  A label, a directive, a branch or the
;;; end of the program counts as "flags may be read".

(in-package "LAP")

;;; Item predicates

(defun item-name (item)
  "The mnemonic (a string) of a plain instruction item, else NIL."
  (and (consp item)
       (car item)
       (symbolp (car item))
       (not (keywordp (car item)))
       (not (wrapper-prefix-byte (car item)))
       (symbol-name (car item))))

(defun item-named? (item name)
  (let ((actual (item-name item)))
    (and actual (string= actual name))))

(defun label-item? (item)
  (or (and item (keywordp item))
      (and (consp item) (eq (car item) :label))))

(defun label-item-name (item)
  (if (consp item) (second item) item))

(defun label-operand? (operand)
  (and operand (keywordp operand) (not (register? operand)) (not (segment-register? operand))))

;;; Registers

(defun general-register? (register)
  (and register (symbolp register) (register? register)
       (member (register-width register) '(:byte :word :dword :qword))
       (not (member register '(:rip :eip)))
       t))

(defun register-family (register)
  (if (member register *legacy-high-byte-registers*)
      (position register *legacy-high-byte-registers*)
      (register-index register)))

(defun mentions-family? (form family)
  (cond ((and form (symbolp form))
         (and (general-register? form) (eql (register-family form) family)))
        ((consp form)
         (or (mentions-family? (car form) family)
             (mentions-family? (cdr form) family)))))

(defun same-family? (a b)
  (and (general-register? a) (general-register? b)
       (eql (register-family a) (register-family b))))

(defun register-width-of (register)
  (and (general-register? register) (register-width register)))

;;; Flags liveness

(defparameter *flag-writers* '("ADD" "SUB" "AND" "OR" "XOR" "CMP" "TEST" "NEG"))

(defparameter *flag-reader-prefixes*
  '("J" "CMOV" "SET" "PUSHF" "LOOP" "FCMOV" "CALL" "RET" "IRET" "SYS" "INT" "UD" "HLT"))

(defparameter *flag-readers*
  '("ADC" "SBB" "RCL" "RCR" "CMC" "LAHF" "ADCX" "ADOX" "SALC"))

(defun flags-may-be-read? (name)
  (or (member name *flag-readers* :test #'string=)
      (some (lambda (prefix) (eql 0 (search prefix name))) *flag-reader-prefixes*)))

(defun flags-dead-after? (items)
  "True when ITEMS overwrite every arithmetic flag before anything can read one."
  (dolist (item items nil)
    (let ((name (item-name item)))
      (cond ((null name) (return nil))
            ((member name *flag-writers* :test #'string=) (return t))
            ((flags-may-be-read? name) (return nil))))))

;;; Window rules.  Each takes the item list starting at the current item and returns
;;; (values replacement consumed), or NIL when it does not apply.

(defun operands-of (item)
  (cdr item))

(defun rule-self-move (items)
  (let ((item (first items)))
    (when (and (item-named? item "MOV")
               (= (length item) 3)
               (eq (second item) (third item))
               (general-register? (second item))
               (not (eq (register-width (second item)) :dword)))
      (values nil 1))))

(defun rule-nop (items)
  (when (item-named? (first items) "NOP")
    (values nil 1)))

(defun rule-identity-arithmetic (items)
  (let ((item (first items)))
    (when (and (consp item)
               (= (length item) 3)
               (general-register? (second item))
               (not (eq (register-width (second item)) :dword)))
      (let ((name (item-name item))
            (value (third item)))
        (cond ((and name (member name '("SHL" "SHR" "SAR" "ROL" "ROR" "SAL") :test #'string=)
                    (eql value 0))
               (values nil 1))
              ((and name
                    (or (and (member name '("ADD" "SUB" "OR" "XOR") :test #'string=)
                             (eql value 0))
                        (and (string= name "AND") (eql value -1)))
                    (flags-dead-after? (rest items)))
               (values nil 1)))))))

(defun rule-zero-register (items)
  (let ((item (first items)))
    (when (and (item-named? item "MOV")
               (= (length item) 3)
               (general-register? (second item))
               (member (register-width (second item)) '(:dword :qword))
               (eql (third item) 0)
               (flags-dead-after? (rest items)))
      (let ((register (register-for :dword (register-index (second item)))))
        (values (list (list (intern "XOR" "LAP") register register)) 1)))))

(defun rule-narrow-move (items)
  (let ((item (first items)))
    (when (and (item-named? item "MOV")
               (= (length item) 3)
               (general-register? (second item))
               (eq (register-width (second item)) :qword)
               (integerp (third item))
               (<= 0 (third item) #xFFFFFFFF))
      (values (list (list (first item)
                          (register-for :dword (register-index (second item)))
                          (third item)))
              1))))

(defun rule-compare-zero (items)
  (let ((item (first items)))
    (when (and (item-named? item "CMP")
               (= (length item) 3)
               (general-register? (second item))
               (eql (third item) 0))
      (values (list (list (intern "TEST" "LAP") (second item) (second item))) 1))))

(defun rule-increment (items)
  (let ((item (first items)))
    (when (and (or (item-named? item "ADD") (item-named? item "SUB"))
               (= (length item) 3)
               (general-register? (second item))
               (member (third item) '(1 -1))
               (flags-dead-after? (rest items)))
      (let ((up? (eq (string= (item-name item) "ADD") (eql (third item) 1))))
        (values (list (list (intern (if up? "INC" "DEC") "LAP") (second item))) 1)))))

(defun rule-push-pop (items)
  (let ((a (first items))
        (b (second items)))
    (when (and (item-named? a "PUSH") (item-named? b "POP")
               (= (length a) 2) (= (length b) 2)
               (eq (second a) (second b))
               (general-register? (second a))
               (eq (register-width (second a)) :qword))
      (values nil 2))))

(defun rule-swap-move (items)
  (let ((a (first items))
        (b (second items)))
    (when (and (item-named? a "MOV") (item-named? b "MOV")
               (= (length a) 3) (= (length b) 3)
               (general-register? (second a)) (general-register? (third a))
               (eq (second a) (third b)) (eq (third a) (second b))
               (member (register-width (second a)) '(:byte :word :qword))
               (eq (register-width (second a)) (register-width (third a))))
      (values (list a) 2))))

(defun rule-dead-store (items)
  (let ((a (first items))
        (b (second items)))
    (when (and (item-named? a "MOV") (item-named? b "MOV")
               (= (length a) 3) (= (length b) 3)
               (general-register? (second a))
               (member (register-width (second a)) '(:dword :qword))
               (or (integerp (third a)) (general-register? (third a)))
               (general-register? (second b))
               (member (register-width (second b)) '(:dword :qword))
               (same-family? (second a) (second b))
               (not (mentions-family? (third b) (register-family (second a)))))
      (values (list b) 2))))

(defun conditional-branch-target (item)
  (and (consp item)
       (let ((name (item-name item)))
         (and name
              (eql 0 (search "J" name))
              (= (length item) 2)
              (label-operand? (second item))
              (second item)))))

(defun rule-jump-to-next (items)
  (let ((target (conditional-branch-target (first items))))
    (when target
      (dolist (item (rest items))
        (cond ((not (label-item? item)) (return nil))
              ((eq (label-item-name item) target) (return (values nil 1))))))))

(defparameter *peephole-rules*
  (list #'rule-self-move #'rule-nop #'rule-identity-arithmetic #'rule-zero-register
        #'rule-narrow-move #'rule-compare-zero #'rule-increment #'rule-push-pop
        #'rule-swap-move #'rule-dead-store #'rule-jump-to-next))

(defun peephole-pass (items)
  "One left-to-right sweep of the window rules.  Returns (values items changed?)."
  (let ((result '())
        (changed? nil))
    (loop while items
          do (let ((applied? nil))
               (dolist (rule *peephole-rules*)
                 (multiple-value-bind (replacement consumed) (funcall rule items)
                   (when consumed
                     (setf applied? t
                           changed? t
                           items (append replacement (nthcdr consumed items)))
                     (return))))
               (unless applied?
                 (push (pop items) result))))
    (values (nreverse result) changed?)))

;;; Whole-program rules

(defun jump-chains (items)
  "Hash table: label => label that an unconditional jump at that label leads to."
  (let ((table (make-hash-table :test #'eq))
        (pending '()))
    (dolist (item items)
      (cond ((label-item? item) (push (label-item-name item) pending))
            ((and (item-named? item "JMP") (= (length item) 2) (label-operand? (second item)))
             (dolist (label pending)
               (setf (gethash label table) (second item)))
             (setf pending '()))
            (t (setf pending '()))))
    table))

(defun resolve-jump (label table)
  (let ((seen (list label)))
    (loop
      (let ((next (gethash label table)))
        (when (or (null next) (member next seen))
          (return label))
        (push next seen)
        (setf label next)))))

(defun thread-jumps (items)
  (let ((table (jump-chains items)))
    (mapcar (lambda (item)
              (let ((target (conditional-branch-target item)))
                (if (and target
                         (not (member (item-name item) '("JRCXZ" "JECXZ") :test #'string=)))
                    (let ((final (resolve-jump target table)))
                      (if (eq final target)
                          item
                          (list (first item) final)))
                    item)))
            items)))

(defun terminator? (item)
  (let ((name (item-name item)))
    (and name
         (member name '("JMP" "RET" "RETF" "RETFQ" "IRET" "IRETD" "IRETQ") :test #'string=)
         t)))

(defun remove-unreachable (items)
  (let ((dead? nil)
        (result '()))
    (dolist (item items)
      (cond ((label-item? item)
             (setf dead? nil)
             (push item result))
            ((null (item-name item)) (push item result))
            (dead? nil)
            (t (push item result)
               (when (terminator? item) (setf dead? t)))))
    (nreverse result)))

;;; Driver

(defun peephole (program)
  "Returns an optimized copy of the LAP PROGRAM."
  (let ((items (copy-list program)))
    (loop repeat 100
          do (let ((before items))
               (multiple-value-bind (next changed?)
                   (peephole-pass (remove-unreachable (thread-jumps items)))
                 (setf items next)
                 (when (and (not changed?) (equal items before))
                   (return)))))
    items))
