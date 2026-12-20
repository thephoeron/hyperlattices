;;;; hyperlattices.asd

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(defsystem "hyperlattices"
  :description "Finite lattices, hyperlattices, superlattices and Morgado hyperlattices,
following the axioms of the hyperstructure literature."
  :author "\"the Phoeron\" Colin J.E. Lupton"
  :mailto "thephoeron@protonmail.com"
  :license "MIT"
  :version (:read-file-form "VERSION")
  :homepage "https://thephoeron.github.io/hyperlattices/"
  :source-control (:git "https://github.com/thephoeron/hyperlattices.git")
  :bug-tracker "https://github.com/thephoeron/hyperlattices/issues"
  :depends-on ()
  :serial t
  :pathname "src/"
  :components ((:file "package")
               (:file "bitset")
               (:file "conditions")
               (:file "core")
               (:file "axioms")
               (:file "order")
               (:file "properties")
               (:file "morphisms")
               (:file "constructions")
               (:file "examples"))
  :in-order-to ((test-op (test-op "hyperlattices/test"))))

(defsystem "hyperlattices/test"
  :description "The cl-falsify test suite for HYPERLATTICES."
  :author "\"the Phoeron\" Colin J.E. Lupton"
  :mailto "thephoeron@protonmail.com"
  :license "MIT"
  :version (:read-file-form "VERSION")
  :depends-on ("hyperlattices" "cl-falsify")
  :serial t
  :pathname "t/"
  :components ((:file "package")
               (:file "suite")
               (:file "known-answers")
               (:file "properties")
               (:file "hardening"))
  :perform (test-op (op c)
             (uiop:symbol-call :cl-falsify :test-system "HYPERLATTICES-TEST:ALL")))

(defsystem "hyperlattices/probability"
  :description "Probabilistic lattices in the sense of Narens, and the lattice
properties they rest on: modularity, pseudocomplements, Heyting implication,
the refutation lattice and Stone lattices."
  :author "Claude (Anthropic)"
  :maintainer "\"the Phoeron\" Colin J.E. Lupton"
  :mailto "thephoeron@protonmail.com"
  :license "MIT"
  :version (:read-file-form "VERSION")
  :homepage "https://thephoeron.github.io/hyperlattices/"
  :source-control (:git "https://github.com/thephoeron/hyperlattices.git")
  :bug-tracker "https://github.com/thephoeron/hyperlattices/issues"
  :depends-on ("hyperlattices")
  :serial t
  :pathname "src/probability/"
  :components ((:file "package")
               (:file "lattice-properties")
               (:file "probabilistic-lattice"))
  :in-order-to ((test-op (test-op "hyperlattices/probability/test"))))

(defsystem "hyperlattices/probability/test"
  :description "The cl-falsify test suite for HYPERLATTICES/PROBABILITY."
  :author "Claude (Anthropic)"
  :maintainer "\"the Phoeron\" Colin J.E. Lupton"
  :mailto "thephoeron@protonmail.com"
  :license "MIT"
  :version (:read-file-form "VERSION")
  :depends-on ("hyperlattices/probability" "cl-falsify")
  :serial t
  :pathname "t/probability/"
  :components ((:file "package")
               (:file "models")
               (:file "known-answers")
               (:file "checks")
               (:file "hardening"))
  :perform (test-op (op c)
             (uiop:symbol-call :cl-falsify :test-system "HYPERLATTICES/PROBABILITY-TEST:ALL")))
