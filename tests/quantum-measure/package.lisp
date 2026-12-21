;;;; tests/quantum-measure/package.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package :cl-user)

(defpackage #:hyperlattices/quantum-measure-test
  (:use #:common-lisp #:cl-falsify #:hyperlattices)
  (:import-from #:hyperlattices/probabilistic-lattice-test
                #:iota #:model-n #:model-leq #:model-lt #:model-join #:model-meet
                #:model-zero #:model-unit #:model-modular-p #:model-distributive-p
                #:model-lattice #:lattices-up-to-8 #:valuation-space #:null-space)
  (:export #:all
           ;; The search of check 2, which tests/tools/sum-rules.lisp prints
           #:sum-rule-search #:result-model #:result-distributive #:result-modular
           #:result-triples #:result-hypothesis-fails #:result-measures #:result-forms
           #:result-measure-failure #:result-form-failure
           #:form-diagonal #:normalized-witness #:disjoint-pairs #:model-i2 #:model-i3
           #:covering-pairs))
