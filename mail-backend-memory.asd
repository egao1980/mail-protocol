(defsystem "mail-backend-memory"
  :version "0.4.0"
  :description "mail-protocol backend — record sends in memory"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("mail-protocol")
  :serial t
  :pathname "src/backend-memory"
  :components ((:file "package")
               (:file "backend")))
