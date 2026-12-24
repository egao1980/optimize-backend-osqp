(defsystem "optimize-backend-osqp"
  :version "0.1.0"
  :description "optimize-protocol backend on the OSQP solver (native, convex quadratic problems)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "optimize-protocol" "0.3.0")
               (:version "cl-stack-osqp" "1.0.0.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")))
