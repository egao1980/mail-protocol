(in-package #:mail-protocol/tests)

;;; SMTP over io-socket (egao1980/io-protocol#7): every wait of the backend is
;;; bounded on every OS, Windows included. Local in-process TCP servers only.

(defun %one-connection-server (name serve)
  "Listen on an ephemeral 127.0.0.1 port and call SERVE with the octet stream
of the first connection (closed afterwards). The client may take a while
to connect (PRINT-MESSAGE of a large message runs first), and
usocket:wait-for-input can return early (a GC signal interrupts the poll),
so it is asked again until 120 s have passed. → (values port thread)."
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t
                                                        :element-type '(unsigned-byte 8)))
         (port (usocket:get-local-port listener)))
    (values port
            (bt2:make-thread
             (lambda ()
               (unwind-protect
                    (when (loop with end = (+ (get-internal-real-time)
                                              (* 120 internal-time-units-per-second))
                                thereis (usocket:wait-for-input listener :timeout 1
                                                                         :ready-only t)
                                until (> (get-internal-real-time) end))
                      (let ((sock (usocket:socket-accept listener)))
                        (unwind-protect
                             (handler-case (funcall serve (usocket:socket-stream sock))
                               (error () nil))
                          (handler-case (usocket:socket-close sock)
                            (error () nil)))))
                 (usocket:socket-close listener)))
             :name name))))

(defun %send-line (s text)
  (write-sequence (map '(vector (unsigned-byte 8)) #'char-code (%crlf-text text "")) s)
  (force-output s))

(defun %receive-line (s)
  "One line from octet stream S without its CR LF, or NIL at EOF."
  (let ((bytes (loop for b = (read-byte s nil nil)
                     while b collect b until (= b 10))))
    (and bytes (string-right-trim '(#\Return #\Newline) (map 'string #'code-char bytes)))))

(defun %timed-send (message &rest keys)
  "BACKEND-SEND MESSAGE with an SMTP backend made from KEYS.
→ (values condition-or-nil seconds)."
  (let* ((start (get-internal-real-time))
         (err (handler-case
                  (progn (backend-send (apply #'mail-backend-smtp:make-smtp-backend keys)
                                       message)
                         nil)
                (error (e) e))))
    (values err (/ (- (get-internal-real-time) start) internal-time-units-per-second))))

(deftest smtp-no-greeting-is-a-read-timeout
  ;; The server accepts and never writes: the wait for the 220 ends after
  ;; :READ-TIMEOUT as MAIL-SEND-ERROR naming the greeting, the io-socket
  ;; timeout as its cause.
  (multiple-value-bind (port thread)
      (%one-connection-server "smtp-mute"
                              (lambda (s) (loop while (read-byte s nil nil))))
    (multiple-value-bind (err seconds)
        (%timed-send (make-message :from "s@x.example" :to "r@x.example"
                                   :subject "s" :body "b")
                     :host "127.0.0.1" :port port :connect-timeout 5 :read-timeout 1)
      (bt2:join-thread thread)
      (ok (typep err 'mail-send-error) (format nil "no greeting → MAIL-SEND-ERROR (~A)" err))
      (ok (and err (search "greeting" (princ-to-string err)))
          (format nil "naming the greeting (~A)" err))
      (ok (and (typep err 'mail-send-error)
               (typep (mail-send-error-cause err) 'io-socket:io-timeout))
          (format nil "the io-socket timeout is the cause (~S)"
                  (and (typep err 'mail-send-error)
                       (type-of (mail-send-error-cause err)))))
      (ok (< 0.9 seconds 10) (format nil "after the 1 s read timeout, not forever (~,1Fs)" seconds)))))

(deftest smtp-server-that-stops-reading-during-data-is-a-write-timeout
  ;; The server takes the envelope, says 354, then reads nothing more: a 16 MB
  ;; message cannot fit in the socket buffers, so the write stalls and ends
  ;; after :READ-TIMEOUT without progress. Every OS, Windows included.
  (let* ((stop nil)
         (go-ahead nil)
         (message (make-message :from "s@x.example" :to "r@x.example" :subject "big"
                                :body (with-output-to-string (out)
                                        (let ((line (make-string 76 :initial-element #\a)))
                                          (loop repeat (floor (* 16 1024 1024) 78)
                                                do (write-string line out)
                                                   (terpri out)))))))
    (multiple-value-bind (port thread)
        (%one-connection-server
         "smtp-deaf-data"
         (lambda (s)
           (%send-line s "220 deaf ESMTP")
           (loop for cmd = (%receive-line s)
                 while cmd
                 do (cond ((string-equal "DATA" cmd)
                           (%send-line s "354 go ahead")
                           (setf go-ahead (get-internal-real-time))
                           ;; Stop reading until the client has given up.
                           (loop repeat 600 until stop do (sleep 1/10))
                           (return))
                          ((string-equal "QUIT" cmd)
                           (%send-line s "221 bye")
                           (return))
                          (t (%send-line s "250 ok"))))))
      (let ((err (%timed-send message :host "127.0.0.1" :port port
                                      :connect-timeout 5 :read-timeout 1))
            (seconds (and go-ahead
                          (/ (- (get-internal-real-time) go-ahead)
                             internal-time-units-per-second))))
        (setf stop t)
        (bt2:join-thread thread)
        (ok (typep err 'mail-send-error)
            (format nil "a server that stops reading DATA → MAIL-SEND-ERROR (~A)" err))
        (ok (and (typep err 'mail-send-error)
                 (typep (mail-send-error-cause err) 'io-socket:io-timeout))
            (format nil "the io-socket timeout is the cause (~S)"
                    (and (typep err 'mail-send-error)
                         (type-of (mail-send-error-cause err)))))
        (ok (and err (search "message" (princ-to-string err)))
            (format nil "naming the message (~A)" err))
        (ok (and seconds (< seconds 15))
            (format nil "from the 354, within the read timeout + margin, not a hang (~@[~,1Fs~])"
                    seconds))))))

;;; TLS: cl+ssl over the deadline-stream's raw descriptor. The server side is
;;; cl+ssl with the certificate cl+ssl ships for its own tests.

(defun %tls-test-files ()
  "→ (values certificate key) pathnames, or NIL when cl+ssl's test
certificate is not installed or cl+ssl cannot load OpenSSL here."
  (let ((cert (asdf:system-relative-pathname "cl+ssl" "test/client-server-certificate.pem"))
        (key (asdf:system-relative-pathname "cl+ssl" "test/client-server-private-key.pem")))
    (and (probe-file cert) (probe-file key)
         (handler-case (progn (cl-stack-ssl:ensure-ssl) t)
           (error () nil))
         (values cert key))))

(defun %smtp-script-server (&key tls starttls mute-after (cert nil) (key nil) seen)
  "A one-connection SMTP server that accepts everything. TLS: implicit TLS
from the start; STARTTLS: offer it and upgrade on request. MUTE-AFTER: a
command (\"EHLO\") after which the server reads on but never answers.
SEEN, a cons, gets each line pushed onto its car. → (values port thread)."
  (%one-connection-server
   "smtp-script"
   (lambda (s)
     (flet ((upgrade (s)
              (cl+ssl:make-ssl-server-stream s :certificate (namestring cert)
                                               :key (namestring key))))
       (when tls
         (setf s (upgrade s)))
       (%send-line s "220 script ESMTP")
       (loop with in-data = nil
             with muted = nil
             for cmd = (%receive-line s)
             while cmd
             do (when seen (push cmd (car seen)))
                (cond
                  (muted)
                  (in-data (when (string= cmd ".")
                             (setf in-data nil)
                             (%send-line s "250 queued")))
                  ((and mute-after (string-equal mute-after cmd :end2 (min (length cmd)
                                                                           (length mute-after))))
                   (setf muted t))
                  ((string-equal "EHLO" cmd :end2 (min 4 (length cmd)))
                   (if starttls
                       (progn (%send-line s "250-script")
                         (%send-line s "250 STARTTLS"))
                       (%send-line s "250 script")))
                  ((string-equal "STARTTLS" cmd)
                   (%send-line s "220 go ahead")
                   (setf s (upgrade s)))
                  ((string-equal "DATA" cmd)
                   (setf in-data t)
                   (%send-line s "354 go ahead"))
                  ((string-equal "QUIT" cmd)
                   (%send-line s "221 bye")
                   (return))
                  (t (%send-line s "250 ok"))))
       (close s)))))

(deftest-parametrize smtp-tls-send-over-io-socket
    ((mode)
     (:tls)
     (:starttls))
  (multiple-value-bind (cert key) (%tls-test-files)
    (if (not cert)
        (skip "cl+ssl's test certificate or OpenSSL is not available")
        (let ((seen (list nil)))
          (multiple-value-bind (port thread)
              (%smtp-script-server :tls (eq mode :tls) :starttls (eq mode :starttls)
                                   :cert cert :key key :seen seen)
            (let ((err (%timed-send (make-message :from "s@x.example" :to "r@x.example"
                                                  :subject "s" :body "over TLS")
                                    :host "127.0.0.1" :port port
                                    (if (eq mode :tls) :tls :starttls) t
                                    :tls-verify nil
                                    :connect-timeout 5 :read-timeout 5)))
              (bt2:join-thread thread)
              (ok (null err) (format nil "~A: sent (~A)" mode err))
              (ok (member "over TLS" (car seen) :test #'string=)
                  (format nil "~A: the server read the body" mode))
              (ok (member "QUIT" (car seen) :test #'string=)
                  (format nil "~A: and QUIT" mode))))))))

(deftest-parametrize smtp-tls-silent-server-is-a-timeout
    ((mode)
     (:handshake)
     (:reply))
  ;; :HANDSHAKE: a server that never answers the ClientHello, bounded by
  ;; :CONNECT-TIMEOUT. :REPLY: after the TLS handshake the server never
  ;; answers EHLO, bounded by :READ-TIMEOUT. Both deadlines reach cl+ssl's
  ;; waits through WITH-IO-DEADLINE, which only SBCL honours.
  (multiple-value-bind (cert key) (%tls-test-files)
    (cond
      ((not cert) (skip "cl+ssl's test certificate or OpenSSL is not available"))
      #-sbcl
      (t (skip "WITH-IO-DEADLINE bounds cl+ssl's waits on SBCL only"))
      #+sbcl
      (t
       (multiple-value-bind (port thread)
           (if (eq mode :handshake)
               (%one-connection-server "smtp-mute-tls"
                                       (lambda (s) (loop while (read-byte s nil nil))))
               (%smtp-script-server :tls t :mute-after "EHLO" :cert cert :key key))
         (multiple-value-bind (err seconds)
             (%timed-send (make-message :from "s@x.example" :to "r@x.example"
                                        :subject "s" :body "b")
                          :host "127.0.0.1" :port port :tls t :tls-verify nil
                          :connect-timeout 1 :read-timeout 1)
           (bt2:join-thread thread)
           (ok (typep err 'mail-send-error) (format nil "~A: MAIL-SEND-ERROR (~A)" mode err))
           (ok (and (typep err 'mail-send-error)
                    (typep (mail-send-error-cause err) 'io-socket:io-timeout))
               (format nil "~A: the io-socket timeout is the cause (~S)" mode
                       (and (typep err 'mail-send-error)
                            (type-of (mail-send-error-cause err)))))
           (when (eq mode :reply)
             (ok (and err (search "EHLO" (princ-to-string err)))
                 (format nil "naming the EHLO reply (~A)" err)))
           (ok (< 0.9 seconds 10)
               (format nil "~A: after the 1 s timeout, not forever (~,1Fs)" mode seconds))))))))
