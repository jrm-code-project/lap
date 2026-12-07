;;; -*- mode: lisp; -*-

(in-package "LAP")

;;; Further vector-table entries: legacy-only SSE instructions with an implicit XMM0
;;; operand (blendv, SHA), VSIB gathers and scatters, EVEX down-converting moves,
;;; mask/vector moves, and AVX512-FP16.

(defun add-legacy-only-ops (table)
  (flet ((define (map opcode name form)
           (setf (gethash (+ (* map 256) opcode) table)
                 (make-vop :form form :nds nil :names (list name nil nil nil)
                           :legacy-only? t))))
    (flet ((blend (opcode name)
             (setf (gethash (+ 512 opcode) table)
                   (make-vop :form :load-xmm0 :nds nil :names (list nil name nil nil)
                             :legacy-only? t))))
      (blend #x10 "PBLENDVB")
      (blend #x14 "BLENDVPS")
      (blend #x15 "BLENDVPD"))
    (define 2 #xC8 "SHA1NEXTE" :load)
    (define 2 #xC9 "SHA1MSG1" :load)
    (define 2 #xCA "SHA1MSG2" :load)
    (define 2 #xCB "SHA256RNDS2" :load-xmm0)
    (define 2 #xCC "SHA256MSG1" :load)
    (define 2 #xCD "SHA256MSG2" :load)
    (define 3 #xCC "SHA1RNDS4" :load-imm)))

(add-legacy-only-ops *vector-ops*)

(defun add-gather-ops (table)
  (loop for (opcode names) in '((#x90 ("VPGATHERDD" . "VPGATHERDQ"))
                                 (#x91 ("VPGATHERQD" . "VPGATHERQQ"))
                                 (#x92 ("VGATHERDPS" . "VGATHERDPD"))
                                 (#x93 ("VGATHERQPS" . "VGATHERQPD")))
        do (setf (gethash (+ 512 opcode) table)
                 (make-vop :form :gather :nds nil :names (list nil names nil nil)
                           :vex-only? t :tuple :t1s))))

(add-gather-ops *vector-ops*)

(defun add-scatter-ops (table)
  (loop for (opcode names) in '((#xA0 ("VPSCATTERDD" . "VPSCATTERDQ"))
                                (#xA1 ("VPSCATTERQD" . "VPSCATTERQQ"))
                                (#xA2 ("VSCATTERDPS" . "VSCATTERDPD"))
                                (#xA3 ("VSCATTERQPS" . "VSCATTERQPD")))
        do (setf (gethash (+ 512 opcode) table)
                 (make-vop :form :scatter :nds nil :names (list nil names nil nil)
                           :vex-only? t :tuple :t1s))))

(add-scatter-ops *evex-ops*)

;;; Adding one prefix-key variant to an EVEX entry

(defun evex-base-entry (map opcode)
  (let* ((key (+ (* map 256) opcode))
         (entry (or (gethash key *evex-ops*)
                    (and (not (member key *evex-invalid*)) (gethash key *vector-ops*)))))
    (and entry (not (vop-legacy-only? entry)) (listp (vop-names entry)) entry)))

(defun spread-spec (spec index value)
  "A by-prefix-key vector like SPEC (a value or a vector) with VALUE at INDEX."
  (coerce (loop for i below 4
                collect (cond ((= i index) value)
                              ((vectorp spec) (aref spec i))
                              (t spec)))
          'vector))

(defun qualify-names (names prefix?)
  (cond ((not prefix?) names)
        ((stringp names) (concatenate 'string "V" names))
        ((consp names) (cons (qualify-names (car names) t) (qualify-names (cdr names) t)))
        (t names)))

(defun add-evex-key! (map opcode key name
                      &key (form :load) nds tuple reg-class rm-class)
  "Define NAME (a string or a (W0 . W1) cons) for prefix KEY of an EVEX opcode,
keeping whatever the opcode already decodes for the other keys."
  (let* ((index (position key *prefix-keys*))
         (old (evex-base-entry map opcode))
         (qualify? (and old (not (vop-vex-only? old))))
         (old-nds (and old (listp (vop-nds old)) (vop-nds old))))
    (setf (gethash (+ (* map 256) opcode) *evex-ops*)
          (make-vop :form (spread-spec (and old (vop-form old)) index form)
                    :nds (cond ((eq nds :move-scalar) nds)
                               (nds (adjoin key old-nds))
                               (t old-nds))
                    :names (loop for i below 4
                                 collect (if (= i index)
                                             name
                                             (and old
                                                  (qualify-names (nth i (vop-names old))
                                                                 qualify?))))
                    :vex-only? t
                    :suffixes (and old (vop-suffixes old))
                    :mmx? (and old (vop-mmx? old))
                    :tuple (spread-spec (and old (vop-tuple old)) index tuple)
                    :reg-class (spread-spec (and old (vop-reg-class old)) index reg-class)
                    :rm-class (spread-spec (and old (vop-rm-class old)) index rm-class)))))

(defun w0-only (name) (cons name nil))
(defun w1-only (name) (cons nil name))

;;; Down-converting moves (VPMOV*) and the mask/vector moves

(defun add-vpmov-ops ()
  (loop for (offset widening narrowing tuple)
          in '((0 "BW" "WB" :hvm) (1 "BD" "DB" :qvm) (2 "BQ" "QB" :ovm)
               (3 "WD" "DW" :hvm) (4 "WQ" "QW" :qvm) (5 "DQ" "QD" :hvm))
        do (add-evex-key! 2 (+ #x10 offset) :f3 (w0-only (format nil "VPMOVUS~A" narrowing))
                          :form :store :tuple tuple)
           (add-evex-key! 2 (+ #x20 offset) :66
                          (if (= offset 5)
                              (w0-only (format nil "VPMOVSX~A" widening))
                              (format nil "VPMOVSX~A" widening))
                          :tuple tuple)
           (add-evex-key! 2 (+ #x20 offset) :f3 (w0-only (format nil "VPMOVS~A" narrowing))
                          :form :store :tuple tuple)
           (add-evex-key! 2 (+ #x30 offset) :66
                          (if (= offset 5)
                              (w0-only (format nil "VPMOVZX~A" widening))
                              (format nil "VPMOVZX~A" widening))
                          :tuple tuple)
           (add-evex-key! 2 (+ #x30 offset) :f3 (w0-only (format nil "VPMOV~A" narrowing))
                          :form :store :tuple tuple))
  (add-evex-key! 2 #x10 :66 (w1-only "VPSRLVW") :nds t)
  (add-evex-key! 2 #x11 :66 (w1-only "VPSRAVW") :nds t)
  (add-evex-key! 2 #x12 :66 (w1-only "VPSLLVW") :nds t)
  (add-evex-key! 2 #x13 :66 (w0-only "VCVTPH2PS") :tuple :hvm)
  (add-evex-key! 2 #x14 :66 (cons "VPRORVD" "VPRORVQ") :nds t)
  (add-evex-key! 2 #x15 :66 (cons "VPROLVD" "VPROLVQ") :nds t)
  (add-evex-key! 2 #x28 :f3 (cons "VPMOVM2B" "VPMOVM2W") :form :vec-from-k)
  (add-evex-key! 2 #x38 :f3 (cons "VPMOVM2D" "VPMOVM2Q") :form :vec-from-k)
  (add-evex-key! 2 #x29 :f3 (cons "VPMOVB2M" "VPMOVW2M") :form :k-from-vec)
  (add-evex-key! 2 #x39 :f3 (cons "VPMOVD2M" "VPMOVQ2M") :form :k-from-vec))

(add-vpmov-ops)

(defun add-avx512-unary-ops ()
  (loop for (opcode packed scalar) in '((#x26 ("VGETMANTPS" . "VGETMANTPD")
                                         ("VGETMANTSS" . "VGETMANTSD"))
                                        (#x56 ("VREDUCEPS" . "VREDUCEPD")
                                         ("VREDUCESS" . "VREDUCESD")))
        do (add-evex-key! 3 opcode :66 packed :form :load-imm)
           (add-evex-key! 3 (1+ opcode) :66 scalar :form :load-imm :nds t
                          :tuple (cons :d4 :q8)))
  (add-evex-key! 3 #x66 :66 (cons "VFPCLASSPS" "VFPCLASSPD") :form :kdst-load-imm)
  (add-evex-key! 3 #x67 :66 (cons "VFPCLASSSS" "VFPCLASSSD") :form :kdst-load-imm
                 :tuple (cons :d4 :q8)))

(add-avx512-unary-ops)

;;; AVX512-FP16

(defun add-fp16-ops ()
  (flet ((packed (map opcode key name &rest options)
           (apply #'add-evex-key! map opcode key (w0-only name) :tuple :fv16 options))
         (scalar (map opcode key name &rest options)
           (apply #'add-evex-key! map opcode key (w0-only name) :tuple :w2 options)))
    (packed 5 #x51 :none "VSQRTPH")
    (scalar 5 #x51 :f3 "VSQRTSH" :nds t)
    (loop for (opcode stem) in '((#x58 "ADD") (#x59 "MUL") (#x5C "SUB") (#x5D "MIN")
                                 (#x5E "DIV") (#x5F "MAX"))
          do (packed 5 opcode :none (format nil "V~APH" stem) :nds t)
             (scalar 5 opcode :f3 (format nil "V~ASH" stem) :nds t))
    ;; Conversions
    (add-evex-key! 5 #x5A :none (w0-only "VCVTPH2PD") :tuple :qv16)
    (add-evex-key! 5 #x5A :66 (w1-only "VCVTPD2PH") :tuple :fv64 :reg-class :quarter)
    (add-evex-key! 5 #x5A :f3 (w0-only "VCVTSH2SD") :nds t :tuple :w2)
    (add-evex-key! 5 #x5A :f2 (w1-only "VCVTSD2SH") :nds t :tuple :q8)
    (add-evex-key! 5 #x5B :none (cons "VCVTDQ2PH" "VCVTQQ2PH")
                   :tuple (cons :fv32 :fv64) :reg-class (cons :half :quarter))
    (add-evex-key! 5 #x5B :66 (w0-only "VCVTPH2DQ") :tuple :hv16)
    (add-evex-key! 5 #x5B :f3 (w0-only "VCVTTPH2DQ") :tuple :hv16)
    (add-evex-key! 5 #x1D :none (w0-only "VCVTSS2SH") :nds t :tuple :d4)
    (add-evex-key! 5 #x1D :66 (w0-only "VCVTPS2PHX") :tuple :fv32 :reg-class :half)
    (add-evex-key! 6 #x13 :none (w0-only "VCVTSH2SS") :nds t :tuple :w2)
    (add-evex-key! 6 #x13 :66 (w0-only "VCVTPH2PSX") :tuple :hv16)
    (add-evex-key! 5 #x78 :none (w0-only "VCVTTPH2UDQ") :tuple :hv16)
    (add-evex-key! 5 #x78 :66 (w0-only "VCVTTPH2UQQ") :tuple :qv16)
    (add-evex-key! 5 #x78 :f3 "VCVTTSH2USI" :form :gpr-from-vec :tuple :w2)
    (add-evex-key! 5 #x79 :none (w0-only "VCVTPH2UDQ") :tuple :hv16)
    (add-evex-key! 5 #x79 :66 (w0-only "VCVTPH2UQQ") :tuple :qv16)
    (add-evex-key! 5 #x79 :f3 "VCVTSH2USI" :form :gpr-from-vec :tuple :w2)
    (add-evex-key! 5 #x7A :66 (w0-only "VCVTTPH2QQ") :tuple :qv16)
    (add-evex-key! 5 #x7A :f2 (cons "VCVTUDQ2PH" "VCVTUQQ2PH")
                   :tuple (cons :fv32 :fv64) :reg-class (cons :half :quarter))
    (add-evex-key! 5 #x7B :66 (w0-only "VCVTPH2QQ") :tuple :qv16)
    (add-evex-key! 5 #x7B :f3 "VCVTUSI2SH" :form :vec-from-gpr :nds t :tuple :t1s)
    (add-evex-key! 5 #x7C :none (w0-only "VCVTTPH2UW") :tuple :fv16)
    (add-evex-key! 5 #x7C :66 (w0-only "VCVTTPH2W") :tuple :fv16)
    (add-evex-key! 5 #x7D :none (w0-only "VCVTPH2UW") :tuple :fv16)
    (add-evex-key! 5 #x7D :66 (w0-only "VCVTPH2W") :tuple :fv16)
    (add-evex-key! 5 #x7D :f3 (w0-only "VCVTW2PH") :tuple :fv16)
    (add-evex-key! 5 #x7D :f2 (w0-only "VCVTUW2PH") :tuple :fv16)
    (add-evex-key! 5 #x2A :f3 "VCVTSI2SH" :form :vec-from-gpr :nds t :tuple :t1s)
    (add-evex-key! 5 #x2C :f3 "VCVTTSH2SI" :form :gpr-from-vec :tuple :w2)
    (add-evex-key! 5 #x2D :f3 "VCVTSH2SI" :form :gpr-from-vec :tuple :w2)
    ;; Moves and comparisons
    (add-evex-key! 5 #x10 :f3 (w0-only "VMOVSH") :nds :move-scalar :tuple :w2)
    (add-evex-key! 5 #x11 :f3 (w0-only "VMOVSH") :form :store :nds :move-scalar :tuple :w2)
    (add-evex-key! 5 #x6E :66 "VMOVW" :form :vec-from-gpr :tuple :w2)
    (add-evex-key! 5 #x7E :66 "VMOVW" :form :gpr-to-rm :tuple :w2)
    (scalar 5 #x2E :none "VUCOMISH")
    (scalar 5 #x2F :none "VCOMISH")
    (add-evex-key! 3 #xC2 :none (w0-only "VCMPPH")
                   :form :kdst-load-imm :nds t :tuple :fv16)
    (add-evex-key! 3 #xC2 :f3 (w0-only "VCMPSH")
                   :form :kdst-load-imm :nds t :tuple :w2)
    (add-evex-key! 3 #x66 :none (w0-only "VFPCLASSPH")
                   :form :kdst-load-imm :tuple :fv16)
    (add-evex-key! 3 #x67 :none (w0-only "VFPCLASSSH")
                   :form :kdst-load-imm :tuple :w2)
    ;; Unary operations with an immediate
    (loop for (opcode packed scalar) in '((#x08 "VRNDSCALEPH" "VRNDSCALESH")
                                          (#x26 "VGETMANTPH" "VGETMANTSH")
                                          (#x56 "VREDUCEPH" "VREDUCESH"))
          do (add-evex-key! 3 opcode :none (w0-only packed) :form :load-imm :tuple :fv16)
             (add-evex-key! 3 (if (= opcode #x08) #x0A (1+ opcode)) :none (w0-only scalar)
                            :form :load-imm :nds t :tuple :w2))
    ;; Map 6: scale, exponent, reciprocal, fused multiply-add and complex arithmetic
    (loop for (opcode name) in '((#x2C "VSCALEFPH") (#x42 "VGETEXPPH")
                                 (#x4C "VRCPPH") (#x4E "VRSQRTPH"))
          do (packed 6 opcode :66 name :nds (= opcode #x2C)))
    (loop for (opcode name) in '((#x2D "VSCALEFSH") (#x43 "VGETEXPSH") (#x4D "VRCPSH")
                                 (#x4F "VRSQRTSH"))
          do (scalar 6 opcode :66 name :nds t))
    (loop for (opcode stem scalar?) in '((#x96 "FMADDSUB" nil) (#x97 "FMSUBADD" nil)
                                         (#x98 "FMADD" t) (#x9A "FMSUB" t)
                                         (#x9C "FNMADD" t) (#x9E "FNMSUB" t))
          do (loop for (delta order) in '((#x00 "132") (#x10 "213") (#x20 "231"))
                   do (packed 6 (+ opcode delta) :66 (format nil "V~A~APH" stem order) :nds t)
                      (when scalar?
                        (scalar 6 (+ opcode delta 1) :66 (format nil "V~A~ASH" stem order)
                                :nds t))))
    (loop for (opcode packed scalar) in '((#x56 "VFMADDCPH" "VFMADDCSH")
                                          (#xD6 "VFMULCPH" "VFMULCSH"))
          do (add-evex-key! 6 opcode :f3 (w0-only packed) :nds t :tuple :fv32)
             (add-evex-key! 6 (1+ opcode) :f3 (w0-only scalar) :nds t :tuple :d4))
    (add-evex-key! 6 #x56 :f2 (w0-only "VFCMADDCPH") :nds t :tuple :fv32)
    (add-evex-key! 6 #x57 :f2 (w0-only "VFCMADDCSH") :nds t :tuple :d4)
    (add-evex-key! 6 #xD6 :f2 (w0-only "VFCMULCPH") :nds t :tuple :fv32)
    (add-evex-key! 6 #xD7 :f2 (w0-only "VFCMULCSH") :nds t :tuple :d4)))

(add-fp16-ops)

;;; Conversions between element widths: the narrowing forms write a half- or
;;; quarter-width register and the widening forms read one.

(defun set-vector-classes! (map opcode &key reg-class rm-class)
  (let* ((key (+ (* map 256) opcode))
         (entry (gethash key *vector-ops*)))
    (setf (gethash key *vector-ops*)
          (vop-with entry :reg-class reg-class :rm-class rm-class))))

(defun add-conversion-ops ()
  (set-vector-classes! 1 #x5A :reg-class (vector nil :half nil nil)
                              :rm-class (vector :half nil nil nil))
  (set-vector-classes! 1 #xE6 :reg-class (vector nil :half nil :half)
                              :rm-class (vector nil nil :half nil))
  (flet ((narrowing (map opcode key name &rest options)
           (apply #'add-evex-key! map opcode key name :reg-class :half options)))
    (add-evex-key! 1 #x5A :none (w0-only "VCVTPS2PD") :tuple :hv)
    (narrowing 1 #x5A :66 (w1-only "VCVTPD2PS") :tuple :fv)
    (add-evex-key! 1 #x5A :f3 (w0-only "VCVTSS2SD") :nds t :tuple :d4)
    (add-evex-key! 1 #x5A :f2 (w1-only "VCVTSD2SS") :nds t :tuple :q8)
    (add-evex-key! 1 #x5B :none (cons "VCVTDQ2PS" "VCVTQQ2PS") :tuple :fv
                   :reg-class (cons nil :half))
    (add-evex-key! 1 #x5B :66 (w0-only "VCVTPS2DQ") :tuple :fv)
    (add-evex-key! 1 #x5B :f3 (w0-only "VCVTTPS2DQ") :tuple :fv)
    (narrowing 1 #xE6 :66 (w1-only "VCVTTPD2DQ") :tuple :fv)
    (add-evex-key! 1 #xE6 :f3 (cons "VCVTDQ2PD" "VCVTQQ2PD") :tuple (cons :hv :fv))
    (narrowing 1 #xE6 :f2 (w1-only "VCVTPD2DQ") :tuple :fv)
    (loop for (opcode truncate) in '((#x78 "T") (#x79 ""))
          do (add-evex-key! 1 opcode :none
                            (cons (format nil "VCVT~APS2UDQ" truncate)
                                  (format nil "VCVT~APD2UDQ" truncate))
                            :tuple :fv :reg-class (cons nil :half))
             (add-evex-key! 1 opcode :66
                            (cons (format nil "VCVT~APS2UQQ" truncate)
                                  (format nil "VCVT~APD2UQQ" truncate))
                            :tuple (cons :hv :fv))
             (add-evex-key! 1 opcode :f3 (format nil "VCVT~ASS2USI" truncate)
                            :form :gpr-from-vec :tuple :d4)
             (add-evex-key! 1 opcode :f2 (format nil "VCVT~ASD2USI" truncate)
                            :form :gpr-from-vec :tuple :q8))
    (add-evex-key! 1 #x7A :66 (cons "VCVTTPS2QQ" "VCVTTPD2QQ") :tuple (cons :hv :fv))
    (add-evex-key! 1 #x7A :f3 (cons "VCVTUDQ2PD" "VCVTUQQ2PD") :tuple (cons :hv :fv))
    (add-evex-key! 1 #x7A :f2 (cons "VCVTUDQ2PS" "VCVTUQQ2PS") :tuple :fv
                   :reg-class (cons nil :half))
    (add-evex-key! 1 #x7B :66 (cons "VCVTPS2QQ" "VCVTPD2QQ") :tuple (cons :hv :fv))
    (add-evex-key! 1 #x7B :f3 "VCVTUSI2SS" :form :vec-from-gpr :nds t :tuple :t1s)
    (add-evex-key! 1 #x7B :f2 "VCVTUSI2SD" :form :vec-from-gpr :nds t :tuple :t1s)
    (add-evex-key! 3 #x1D :66 (w0-only "VCVTPS2PH") :form :store-imm :tuple :hvm
                   :rm-class :half)))

(add-conversion-ops)

;;; Instructions whose EVEX form is valid for only one value of EVEX.W

(defun add-w-strict-ops ()
  (add-evex-key! 2 #x28 :66 (w1-only "VPMULDQ") :nds t)
  (add-evex-key! 2 #x2A :66 (w0-only "VMOVNTDQA"))
  (add-evex-key! 2 #x2B :66 (w0-only "VPACKUSDW") :nds t)
  (add-evex-key! 2 #x29 :66 (w1-only "VPCMPEQQ") :form :kdst-load :nds t)
  (add-evex-key! 2 #x37 :66 (w1-only "VPCMPGTQ") :form :kdst-load :nds t)
  (add-evex-key! 3 #x08 :66 (w0-only "VRNDSCALEPS") :form :load-imm)
  (add-evex-key! 3 #x09 :66 (w1-only "VRNDSCALEPD") :form :load-imm))

(add-w-strict-ops)

;;; Broadcasts from an opmask register

(add-evex-key! 2 #x2A :f3 (w1-only "VPBROADCASTMB2Q") :form :vec-from-k)
(add-evex-key! 2 #x3A :f3 (w0-only "VPBROADCASTMW2D") :form :vec-from-k)

;;; Broadcasts whose EVEX.W selects a different instruction

(add-evex-key! 2 #x18 :66 (w0-only "VBROADCASTSS") :tuple :d4 :rm-class :xmm)
(add-evex-key! 2 #x19 :66 (cons "VBROADCASTF32X2" "VBROADCASTSD") :tuple :q8 :rm-class :xmm)
(add-evex-key! 2 #x58 :66 (w0-only "VPBROADCASTD") :tuple :d4 :rm-class :xmm)
(add-evex-key! 2 #x59 :66 (cons "VBROADCASTI32X2" "VPBROADCASTQ") :tuple :q8 :rm-class :xmm)

;;; EVEX shifts whose EVEX.W selects the 32- or 64-bit element form

(add-evex-key! 1 #xE2 :66 (cons "VPSRAD" "VPSRAQ") :nds t :tuple :m128 :rm-class :xmm)

(setf (gethash (+ 256 #x72) *evex-ops*)
      (make-vop :form (vector nil :shift-imm nil nil) :nds '(:66) :vex-only? t
                :names (vector (cons "VPRORD" "VPRORQ") (cons "VPROLD" "VPROLQ") "VPSRLD" nil
                               (cons "VPSRAD" "VPSRAQ") nil "VPSLLD" nil)))

;;; Gather and scatter prefetches: the opcode extension in ModRM.reg picks the
;;; operation (see PREFETCH-NAME).

(loop for opcode in '(#xC6 #xC7)
      do (setf (gethash (+ 512 opcode) *evex-ops*)
               (make-vop :form :prefetch :nds nil :names (list nil "VGATHERPF0DPS" nil nil)
                         :vex-only? t :tuple :t1s)))

               ;;; AVX-512 extensions: VNNI, IFMA, GFNI, VBMI2, BITALG, VPOPCNTDQ, CD, BF16, VP2INTERSECT,
               ;;; ER and the remaining blend, shuffle, range and fix-up operations.

               (defun define-evex-op! (map opcode names &key (form :load) nds tuple reg-class rm-class)
                 "Define a fresh EVEX opcode; NAMES is a list by prefix key and NDS the keys that use vvvv."
                 (setf (gethash (+ (* map 256) opcode) *evex-ops*)
                       (make-vop :form form :nds nds :names names :vex-only? t :tuple tuple
                                 :reg-class reg-class :rm-class rm-class)))

               (defun define-evex-66! (map opcode name &rest options &key (nds t) &allow-other-keys)
                 (apply #'define-evex-op! map opcode (list nil name nil nil)
                        :nds (and nds '(:66))
                        (loop for (key value) on options by #'cddr
                              unless (eq key :nds) append (list key value))))

               (defun add-avx512-extension-ops ()
                 (loop for (opcode name) in '((#x50 "VPDPBUSD") (#x51 "VPDPBUSDS") (#x53 "VPDPWSSDS"))
                       do (define-evex-66! 2 opcode (w0-only name)))
                 (define-evex-66! 2 #x83 (w1-only "VPMULTISHIFTQB"))
                 (define-evex-66! 2 #x8F (w0-only "VPSHUFBITQMB") :form :kdst-load)
                 (define-evex-66! 2 #xB4 (w1-only "VPMADD52LUQ"))
                 (define-evex-66! 2 #xB5 (w1-only "VPMADD52HUQ"))
                 (define-evex-66! 2 #xCF (w0-only "VGF2P8MULB"))
                 (define-evex-66! 3 #xCE (w1-only "VGF2P8AFFINEQB") :form :load-imm)
                 (define-evex-66! 3 #xCF (w1-only "VGF2P8AFFINEINVQB") :form :load-imm)
                 ;; BF16
                 (define-evex-op! 2 #x52 (list nil (w0-only "VPDPWSSD") (w0-only "VDPBF16PS") nil)
                   :nds '(:66 :f3))
                 (define-evex-op! 2 #x72 (list nil (w1-only "VPSHRDVW") (w0-only "VCVTNEPS2BF16")
                                               (w0-only "VCVTNE2PS2BF16"))
                   :nds '(:66 :f2) :reg-class (vector nil nil :half nil))
                 ;; VBMI2 and BITALG
                 (define-evex-66! 2 #x70 (w1-only "VPSHLDVW"))
                 (define-evex-66! 2 #x71 (cons "VPSHLDVD" "VPSHLDVQ"))
                 (define-evex-66! 2 #x73 (cons "VPSHRDVD" "VPSHRDVQ"))
                 (define-evex-66! 3 #x70 (w1-only "VPSHLDW") :form :load-imm)
                 (define-evex-66! 3 #x71 (cons "VPSHLDD" "VPSHLDQ") :form :load-imm)
                 (define-evex-66! 3 #x72 (w1-only "VPSHRDW") :form :load-imm)
                 (define-evex-66! 3 #x73 (cons "VPSHRDD" "VPSHRDQ") :form :load-imm)
                 (define-evex-66! 2 #x62 (cons "VPEXPANDB" "VPEXPANDW") :nds nil :tuple (cons :b1 :w2))
                 (define-evex-66! 2 #x63 (cons "VPCOMPRESSB" "VPCOMPRESSW") :form :store :nds nil
                                  :tuple (cons :b1 :w2))
                 (define-evex-66! 2 #x54 (cons "VPOPCNTB" "VPOPCNTW") :nds nil)
                 (define-evex-66! 2 #x55 (cons "VPOPCNTD" "VPOPCNTQ") :nds nil)
                 ;; Conflict detection, blends, intersections
                 (define-evex-66! 2 #xC4 (cons "VPCONFLICTD" "VPCONFLICTQ") :nds nil)
                 (define-evex-66! 2 #x64 (cons "VPBLENDMD" "VPBLENDMQ"))
                 (define-evex-66! 2 #x65 (cons "VBLENDMPS" "VBLENDMPD"))
                 (define-evex-66! 2 #x66 (cons "VPBLENDMB" "VPBLENDMW"))
                 (define-evex-op! 2 #x68 (list nil nil nil (cons "VP2INTERSECTD" "VP2INTERSECTQ"))
                   :form :kdst-load :nds '(:f2))
                 ;; ER: exponential and reciprocal approximations
                 (define-evex-66! 2 #xC8 (cons "VEXP2PS" "VEXP2PD") :nds nil)
                 (define-evex-66! 2 #xCA (cons "VRCP28PS" "VRCP28PD") :nds nil)
                 (define-evex-66! 2 #xCC (cons "VRSQRT28PS" "VRSQRT28PD") :nds nil)
                 (define-evex-66! 2 #xCB (cons "VRCP28SS" "VRCP28SD") :tuple (cons :d4 :q8))
                 (define-evex-66! 2 #xCD (cons "VRSQRT28SS" "VRSQRT28SD") :tuple (cons :d4 :q8))
                 ;; Lane shuffles, range, fix-up and double-block SAD
                 (define-evex-66! 3 #x23 (cons "VSHUFF32X4" "VSHUFF64X2") :form :load-imm)
                 (define-evex-66! 3 #x43 (cons "VSHUFI32X4" "VSHUFI64X2") :form :load-imm)
                 (define-evex-66! 3 #x42 (w0-only "VDBPSADBW") :form :load-imm)
                 (define-evex-66! 3 #x50 (cons "VRANGEPS" "VRANGEPD") :form :load-imm)
                 (define-evex-66! 3 #x51 (cons "VRANGESS" "VRANGESD") :form :load-imm
                                  :tuple (cons :d4 :q8))
                 (define-evex-66! 3 #x54 (cons "VFIXUPIMMPS" "VFIXUPIMMPD") :form :load-imm)
                 (define-evex-66! 3 #x55 (cons "VFIXUPIMMSS" "VFIXUPIMMSD") :form :load-imm
                                  :tuple (cons :d4 :q8)))

               (add-avx512-extension-ops)

               ;;; The VEX encodings of VNNI, IFMA and GFNI

               (defun add-vex-extension-ops ()
                 (flet ((define (map opcode names &key (form :load) (nds '(:none :66 :f3 :f2)) reg-class (vex-only? t))
                          (setf (gethash (+ (* map 256) opcode) *vector-ops*)
                                (make-vop :form form :nds nds :vex-only? vex-only? :names names :reg-class reg-class))))
                   (define 2 #x50 '("VPDPBUUD" "VPDPBUSD" "VPDPBSUD" "VPDPBSSD"))
                   (define 2 #x51 '("VPDPBUUDS" "VPDPBUSDS" "VPDPBSUDS" "VPDPBSSDS"))
                   (define 2 #x52 '(nil "VPDPWSSD" nil nil) :nds '(:66))
                   (define 2 #x53 '(nil "VPDPWSSDS" nil nil) :nds '(:66))
                   (define 2 #xD2 '("VPDPWUUD" "VPDPWUSD" "VPDPWSUD" nil))
                   (define 2 #xD3 '("VPDPWUUDS" "VPDPWUSDS" "VPDPWSUDS" nil))
                   (define 2 #xB4 '(nil "VPMADD52LUQ" nil nil) :nds '(:66))
                   (define 2 #xB5 '(nil "VPMADD52HUQ" nil nil) :nds '(:66))
                   (define 2 #xCF '(nil "GF2P8MULB" nil nil) :nds '(:66) :vex-only? nil)
                   (define 3 #xCE '(nil "GF2P8AFFINEQB" nil nil) :form :load-imm :nds '(:66) :vex-only? nil)
                   (define 3 #xCF '(nil "GF2P8AFFINEINVQB" nil nil) :form :load-imm :nds '(:66) :vex-only? nil)
                   (define 2 #x72 '(nil nil "VCVTNEPS2BF16" nil) :nds nil
                                     :reg-class (vector nil nil :half nil))
                   (define 2 #xB0 '("VCVTNEOPH2PS" "VCVTNEEPH2PS" "VCVTNEEBF162PS" "VCVTNEOBF162PS")
                                  :nds nil)
                   (define 2 #xB1 '(nil "VBCSTNESH2PS" "VBCSTNEBF162PS" nil) :nds nil)
                   (define 2 #xDA '("VSM3MSG1" "VSM3MSG2" "VSM4KEY4" "VSM4RNDS4"))
                   (define 3 #xDE '(nil "VSM3RNDS2" nil nil) :form :load-imm :nds '(:66))
    (loop for (opcode name) in '((#x5C "VFMADDSUBPS") (#x5D "VFMADDSUBPD")
                                 (#x5E "VFMSUBADDPS") (#x5F "VFMSUBADDPD")
                                 (#x68 "VFMADDPS") (#x69 "VFMADDPD")
                                 (#x6A "VFMADDSS") (#x6B "VFMADDSD")
                                 (#x6C "VFMSUBPS") (#x6D "VFMSUBPD")
                                 (#x6E "VFMSUBSS") (#x6F "VFMSUBSD")
                                 (#x78 "VFNMADDPS") (#x79 "VFNMADDPD")
                                 (#x7A "VFNMADDSS") (#x7B "VFNMADDSD")
                                 (#x7C "VFNMSUBPS") (#x7D "VFNMSUBPD")
                                 (#x7E "VFNMSUBSS") (#x7F "VFNMSUBSD"))
          do (define 3 opcode (list nil name nil nil) :form :fma4 :nds '(:66)))
    (define 3 #x48 '(nil "VPERMIL2PS" nil nil) :form :fma4-imm :nds '(:66))
    (define 3 #x49 '(nil "VPERMIL2PD" nil nil) :form :fma4-imm :nds '(:66))))

               (add-vex-extension-ops)

(setf *evex-invalid*
      (append *evex-invalid*
              (mapcar (lambda (opcode) (+ 512 opcode)) '(#xB0 #xB1 #xD2 #xD3 #xDA))
              (list (+ 768 #xDE) (+ 768 #x48) (+ 768 #x49))
              (loop for opcode from #x5C to #x7F collect (+ 768 opcode))))
