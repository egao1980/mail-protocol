(defsystem "mail-protocol"
  :version "0.6.1"
  :description "Email message + send GFs + IMAP (stack-mail); MIME via mime-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "mime-protocol" "0.6.0") (:version "encoding-protocol" "0.18.0")
               "datetime-protocol" "bordeaux-threads" (:version "cl-stack-idna" "0.2.0") (:version "ip-protocol" "0.2.0"))
  :properties (:cl-repo (:ci (:with ("mail-backend-memory" "mail-backend-smtp"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "address")
               (:file "addr-spec")
               (:file "message")
               (:file "protocol")
               (:file "imap"))
  :in-order-to ((test-op (test-op "mail-protocol/tests"))))

(defsystem "mail-protocol/tests"
  :depends-on ("mail-protocol" "mail-backend-memory" "mail-backend-smtp"
               (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2")
               "usocket" "io-socket" "cl-stack-ssl" "datetime-protocol" "cl-stack-idna" "ip-protocol")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "message-test")
               (:file "send-test")
               (:file "smtp-test")
               (:file "imap-test")
               (:file "compose-send-test")
               (:file "compose-unit-test")
               (:file "message-id-threads-test")
               (:file "evidence-r2-test")
               (:file "round3-test")
               (:file "evidence-r3-test")
               (:file "utf8-wire-test")
               (:file "envelope-header-test")
               (:file "adversarial-r4-test")
               (:file "round4-fixes-test")
               (:file "issue-11-test")
               (:file "issue-11-break-3-test")
               (:file "imap-injection-test")
               (:file "imap-live-test")
               (:file "imap-leftovers-test")
               (:file "address-leftovers-test")
               (:file "charset-test")
               (:file "io-timeout-test")
               (:file "addr-spec-test")
               (:file "review-1217-test")
               (:file "tls-client-test")
               (:file "hygiene-test")
               (:module "certs" :components ((:static-file "server.crt") (:static-file "server.key")
                                             (:static-file "other-host.crt") (:static-file "other-host.key"))))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
