(defsystem "mail-backend-smtp"
  :version "0.5.0"
  :description "mail-protocol backend — SMTP over io-socket (deadline-bounded sockets), AUTH PLAIN/LOGIN, STARTTLS and implicit TLS through cl-stack-ssl (smtplib-shaped)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "mail-protocol" "0.4.0") "usocket" (:version "io-socket" "0.2.0") "cl-stack-ssl" "flexi-streams"
               "encoding-protocol")
  :serial t
  :pathname "src/backend-smtp"
  :components ((:file "package")
               (:file "smtp")
               (:file "backend")))
