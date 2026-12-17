(in-package #:mail-protocol/tests)

;;; SMTP TLS through cl-stack-ssl:make-tls-client-stream (#30), implicit TLS
;;; and STARTTLS, against %SMTP-SCRIPT-SERVER (io-timeout-test.lisp) on
;;; loopback. tests/certs: server.crt (CN and SAN localhost, SAN IP
;;; 127.0.0.1; cl-stack-ssl's test certificate) and other-host.crt (SAN DNS
;;; db.example.org only), both self-signed, each its own CA file.

(defun %test-cert (name)
  (asdf:system-relative-pathname "mail-protocol" (format nil "tests/certs/~A" name)))

(defun %tls-send (mode &rest keys &key (cert "server") &allow-other-keys)
  "Send one message over MODE (:TLS or :STARTTLS) to a script server with
CERT. → the condition, or NIL when sent."
  (let ((keys (loop for (k v) on keys by #'cddr unless (eq k :cert) nconc (list k v))))
    (multiple-value-bind (port thread)
        (%smtp-script-server :tls (eq mode :tls) :starttls (eq mode :starttls)
                             :cert (%test-cert (format nil "~A.crt" cert))
                             :key (%test-cert (format nil "~A.key" cert)))
      (prog1 (apply #'%timed-send (make-message :from "s@x.example" :to "r@x.example"
                                                :subject "s" :body "over TLS")
                    :host "127.0.0.1" :port port mode t
                    :connect-timeout 5 :read-timeout 5 keys)
        (bt2:join-thread thread)))))

(defun %send-cause (err)
  (and (typep err 'mail-send-error) (mail-send-error-cause err)))

(deftest-parametrize smtp-tls-good-chain-and-ip-host
    ((mode) (:tls) (:starttls))
  (let ((err (%tls-send mode :tls-ca-file (%test-cert "server.crt"))))
    (ok (null err) (format nil "~A: CA file, 127.0.0.1 in the IP entries (~A)" mode err))))

(deftest-parametrize smtp-tls-host-is-checked
    ((mode) (:tls) (:starttls))
  (let* ((err (%tls-send mode :cert "other-host" :tls-ca-file (%test-cert "other-host.crt")
                              :username "u" :password "S3cr3t-pw!"))
         (cause (%send-cause err)))
    (ok (typep cause 'cl-stack-ssl:ssl-verify-error)
        (format nil "~A: a trusted chain for another name" mode))
    (ok (equal "127.0.0.1" (and cause (cl-stack-ssl:tls-error-hostname cause))))
    (ng (search "S3cr3t" (princ-to-string err)) "no password in the error")))

(deftest-parametrize smtp-tls-untrusted-chain-by-default
    ((mode) (:tls) (:starttls))
  (ok (typep (%send-cause (%tls-send mode)) 'cl-stack-ssl:ssl-verify-error)
      (format nil "~A: OS trust store, :tls-verify :required by default" mode)))

(deftest smtp-tls-non-tls-peer
  (multiple-value-bind (port thread)
      (%one-connection-server "smtp-plain" (lambda (s) (%send-line s "220 not TLS")))
    (let ((cause (%send-cause (%timed-send (make-message :from "s@x.example" :to "r@x.example"
                                                         :subject "s" :body "b")
                                           :host "127.0.0.1" :port port :tls t
                                           :tls-ca-file (%test-cert "server.crt")
                                           :connect-timeout 5 :read-timeout 5))))
      (bt2:join-thread thread)
      (ok (typep cause 'cl-stack-ssl:tls-handshake-error))
      (ok (typep (and cause (cl-stack-ssl:tls-error-cause cause)) 'cl-stack-ssl:cl+ssl-error)
          "cl+ssl's condition is kept"))))
