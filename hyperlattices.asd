;;;; hyperlattices.asd

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(defsystem "hyperlattices"
  :description "Posets, lattices, hyperlattices, superlattices, Morgado hyperlattices,
multilattices, probabilistic lattices and hyperlattices, quantum measures,
ortholattices, quantum lattices and quantum hyperlattices, finite or computed on
demand, organized by algebraic data type in a class hierarchy that follows from
the axioms, behind one generic interface."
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
  :components ((:file "packages")
               (:file "generic-interface")
               (:file "conditions")
               (:file "hyperstructure")
               (:file "matrices")
               (:file "root-two")
               (:file "root-two-matrices")
               (:module "finite-hyperstructure"
                :serial t
                :components ((:file "bitset")
                             (:file "operations")
                             (:file "bit-vectors")
                             (:file "hyperjoin")
                             (:file "state-vectors")
                             (:file "encoding")
                             (:file "structure")
                             (:file "axioms")
                             (:file "order")
                             (:file "properties")
                             (:file "morphisms")
                             (:file "tables")))
               (:file "preordered-set")
               (:file "poset")
               (:file "generalized-lattice")
               (:file "multilattice")
               (:file "superlattice")
               (:file "ordered-superlattice")
               (:file "hyperlattice")
               (:file "strong-hyperlattice")
               (:file "m-hyperlattice")
               (:module "lattice"
                :serial t
                :components ((:file "lattice")
                             (:file "properties")
                             (:file "examples")))
               (:file "probabilistic-hyperlattice")
               (:file "probabilistic-lattice")
               (:file "quantum-measure")
               (:file "orthomodular-hyperlattice")
               (:file "ortholattice")
               (:file "quantum-hyperlattice")
               (:module "quantum-lattice"
                :serial t
                :components ((:file "linear")
                             (:file "quantum-lattice")
                             (:file "decoherence")))
               (:file "linear-map")
               (:file "joined-maps")
               (:file "root-two-map")
               (:file "draws")
               (:file "tensor-train")
               (:file "flat-rows")
               (:file "flat-basis")
               (:module "projection-hyperlattice"
                :serial t
                :components ((:file "projection")
                             (:file "structure")
                             (:file "index")
                             (:file "states")
                             (:file "composites")
                             (:file "root-two-states"))))
  :in-order-to ((test-op (test-op "hyperlattices/test"))))

(defsystem "hyperlattices/test"
  :description "The cl-falsify test suite for HYPERLATTICES."
  :author "\"the Phoeron\" Colin J.E. Lupton"
  :mailto "thephoeron@protonmail.com"
  :license "MIT"
  :version (:read-file-form "VERSION")
  :depends-on ("hyperlattices" "cl-falsify")
  :serial t
  :pathname "tests/"
  :components ((:file "package")
               (:file "suite")
               (:file "known-answers")
               (:file "properties")
               (:file "hardening")
               (:file "generic-interface")
               (:module "poset"
                :serial t
                :components ((:file "package")
                             (:file "models")
                             (:file "known-answers")
                             (:file "checks")))
               (:module "probabilistic-lattice"
                :serial t
                :components ((:file "package")
                             (:file "models")
                             (:file "known-answers")
                             (:file "checks")
                             (:file "hardening")))
               (:module "probabilistic-hyperlattice"
                :serial t
                :components ((:file "package")
                             (:file "models")
                             (:file "known-answers")
                             (:file "checks")
                             (:file "hardening")))
               (:module "quantum-measure"
                :serial t
                :components ((:file "package")
                             (:file "models")
                             (:file "known-answers")
                             (:file "checks")
                             (:file "hardening")))
               (:module "ortholattice"
                :serial t
                :components ((:file "package")
                             (:file "models")
                             (:file "known-answers")
                             (:file "checks")
                             (:file "hardening")))
               (:module "quantum-lattice"
                :serial t
                :components ((:file "package")
                             (:file "models")
                             (:file "known-answers")
                             (:file "checks")
                             (:file "properties")
                             (:file "hardening")))
               (:module "orthomodular-hyperlattice"
                :serial t
                :components ((:file "package")
                             (:file "search")
                             (:file "models")
                             (:file "known-answers")
                             (:file "checks")
                             (:file "hardening")))
               (:module "quantum-hyperlattice"
                :serial t
                :components ((:file "package")
                             (:file "models")
                             (:file "known-answers")
                             (:file "checks")
                             (:file "hardening")))
               (:module "projection-hyperlattice"
                :serial t
                :components ((:file "package")
                             (:file "models")
                             (:file "known-answers")
                             (:file "checks")
                             (:file "states")
                             (:file "composites")
                             (:file "theorems")
                             (:file "linear-maps")
                             (:file "wide-states")
                             (:file "draws")
                             (:file "flat-basis")
                             (:file "root-two-models")
                             (:file "root-two")
                             (:file "hardening")))
               (:module "encodings"
                :serial t
                :components ((:file "package")
                             (:file "tables")
                             (:file "samples")
                             (:file "checks")
                             (:file "infinite")))
               (:module "hierarchy"
                :serial t
                :components ((:file "package")
                             (:file "definitions")
                             (:file "samples")
                             (:file "checks"))))
  :perform (test-op (op c)
             (uiop:symbol-call :cl-falsify :test-system "HYPERLATTICES-TEST:ALL")))
