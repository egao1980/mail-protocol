(in-package #:mail-backend-smtp)

(defclass smtp-backend (mail-backend)
  ((host :initarg :host :accessor smtp-host :initform "127.0.0.1")
   (port :initarg :port :accessor smtp-port :initform 25)
   (ehlo-host :initarg :ehlo-host :accessor smtp-ehlo-host :initform "localhost")
   (username :initarg :username :accessor smtp-username :initform nil)
   (password :initarg :password :initform nil)
   (starttls :initarg :starttls :accessor smtp-starttls :initform nil)
   (tls :initarg :tls :accessor smtp-tls :initform nil)
   (allow-plaintext-auth :initarg :allow-plaintext-auth :accessor smtp-allow-plaintext-auth
                         :initform nil
                         :documentation "True: AUTH may go over a connection without TLS.")
   (tls-verify :initarg :tls-verify :accessor smtp-tls-verify :initform :required)
   (tls-ca-file :initarg :tls-ca-file :accessor smtp-tls-ca-file :initform nil
                :documentation "NIL (the OS trust store), or a PEM file whose
certificates are the only ones trusted.")
   (connect-timeout :initarg :connect-timeout :accessor smtp-connect-timeout
                    :initform 30)
   (read-timeout :initarg :read-timeout :accessor smtp-read-timeout :initform 600
                 :documentation "Seconds to wait for each server reply (NIL: no
limit). 600, the longest of RFC 5321 4.5.3.2's client timeouts (the reply to
the end of DATA), so a slow server that has taken the message is not given
up on and sent the message again."))
  (:documentation
   "SMTP submission (smtplib-shaped). One connection per BACKEND-SEND.
TLS through CL-STACK-SSL:MAKE-TLS-CLIENT-STREAM: implicit (TLS, port 465)
or STARTTLS (port 587); AUTH PLAIN / LOGIN with USERNAME and PASSWORD."))

(defun make-smtp-backend (&key (host "127.0.0.1") port (ehlo-host "localhost")
                            username password starttls tls allow-plaintext-auth
                            (tls-verify :required)
                            tls-ca-file
                            (connect-timeout 30) (read-timeout 600))
  "An SMTP backend. PORT defaults to 465 with :TLS (implicit TLS, Python
SMTP_SSL), else 25. :STARTTLS T upgrades after EHLO and refuses to go on
in the clear when the server does not offer it. :USERNAME / :PASSWORD
authenticate (AUTH PLAIN, else LOGIN), only over :TLS or :STARTTLS unless
:ALLOW-PLAINTEXT-AUTH is true (0.6.0): else a send signals MAIL-AUTH-ERROR
before anything is written. TLS-VERIFY :REQUIRED (default) checks the
server's chain and host name (an IP address: the certificate's IP
entries); :OPTIONAL, or NIL for no check. TLS-CA-FILE (PEM, 0.7.0) trusts
only its certificates, with the stack's TLS defaults. A failed handshake is
MAIL-SEND-ERROR whose CAUSE is a CL-STACK-SSL:TLS-ERROR.
CONNECT-TIMEOUT bounds the connect and the TLS handshake, READ-TIMEOUT
(seconds, NIL for none) the wait for each reply and each write (a command,
64 KiB of DATA): a server that stops answering or stops reading is
MAIL-SEND-ERROR, on every OS."
  (when (and tls starttls)
    (error 'mail-send-error :message ":tls and :starttls are exclusive"))
  (make-instance 'smtp-backend :host host :port (or port (if tls 465 25))
                               :ehlo-host ehlo-host
                               :username username :password password
                               :starttls starttls :tls tls :tls-verify tls-verify
                               :tls-ca-file tls-ca-file
                               :allow-plaintext-auth allow-plaintext-auth
                               :connect-timeout connect-timeout
                               :read-timeout read-timeout))

(defun use-smtp-backend (&rest keys)
  (setf *mail-backend* (apply #'make-smtp-backend keys)))

(defun %endpoint (backend)
  (format nil "~A:~D" (smtp-host backend) (smtp-port backend)))

(defmacro %with-transport-errors ((backend) &body body)
  "Run BODY; a socket, stream or TLS failure becomes MAIL-SEND-ERROR with
the original condition as its CAUSE (the report prints it)."
  `(handler-case (progn ,@body)
     ;; io-socket: IO-TIMEOUT (connect timeout, an idle window or the
     ;; deadline passed) and IO-SOCKET-ERROR (refused connect, reset).
     ;; cl-stack-ssl: TLS-ERROR for a failed handshake, cl+ssl's own
     ;; conditions on reads and writes. io-socket's SBCL connect makes its
     ;; sockets with sb-bsd-sockets, whose own errors can escape it (no
     ;; address family, no descriptors).
     ((or io-socket:io-timeout io-socket:io-socket-error
          usocket:socket-error usocket:ns-error stream-error
          cl-stack-ssl:tls-error cl-stack-ssl:cl+ssl-error
          #+sbcl sb-bsd-sockets:socket-error
          #+sbcl sb-bsd-sockets:name-service-error)
         (e)
       (error 'mail-send-error :message (%endpoint ,backend) :cause e))))

(defun %text-stream (binary)
  "SMTP lines over BINARY, one character per octet (ISO-8859-1): the
dialogue writes PRINT-MESSAGE's octets as they are and commands as UTF-8,
so nothing is encoded twice (#5). #\\Newline is a bare LF (the dialogue
writes CR LF itself)."
  (flexi-streams:make-flexi-stream
   binary :external-format (flexi-streams:make-external-format :latin-1 :eol-style :lf)))

(defun %tls-stream (backend socket)
  "A TLS client stream (CL-STACK-SSL:MAKE-TLS-CLIENT-STREAM: SNI, chain and
host name checked unless TLS-VERIFY is NIL) over SOCKET, an
IO-SOCKET:DEADLINE-STREAM: it runs over the raw descriptor (the socket's
own usocket stream on a Lisp where io-socket has none). The handshake runs
under WITH-IO-DEADLINE of CONNECT-TIMEOUT seconds."
  (flet ((handshake ()
           (cl-stack-ssl:make-tls-client-stream
            (or (io-socket:deadline-stream-fd socket)
                (usocket:socket-stream (io-socket:deadline-stream-socket socket)))
            :hostname (smtp-host backend)
            :verify (smtp-tls-verify backend)
            :ca-file (smtp-tls-ca-file backend))))
    (let ((seconds (smtp-connect-timeout backend)))
      (if seconds
          (io-socket:with-io-deadline (seconds) (handshake))
          (handshake)))))

(defun %close-quietly (streams socket abort)
  "Teardown: STREAMS (the text and TLS streams, newest first), then SOCKET,
the IO-SOCKET:DEADLINE-STREAM under them. ABORT (a send that failed half
way, a timeout included) resets the connection, so the close never waits
for a server that stopped reading; the connection is being dropped, so its
own transport errors are of no further use."
  (unwind-protect
       (dolist (s streams)
         (handler-case (close s :abort abort)
           ((or stream-error usocket:socket-error cl-stack-ssl:cl+ssl-error) () nil)))
    (handler-case (close socket :abort abort)
      ((or stream-error usocket:socket-error) ()
        (close socket :abort t)))))

(defmethod backend-send ((backend smtp-backend) message &key)
  "Send MESSAGE over one SMTP connection. The envelope is the addr-specs of
ENVELOPE-SENDER and ENVELOPE-RECIPIENTS (smtplib's send_message), worked
out before connecting: an address that does not parse signals
MAIL-ADDRESS-ERROR and nothing is sent. The connection is an
IO-SOCKET:DEADLINE-STREAM on every OS: CONNECT-TIMEOUT bounds the connect
and the TLS handshake; READ-TIMEOUT is its idle read and write window and
bounds each command, each reply and each 64 KiB of DATA with
WITH-IO-DEADLINE (*STEP-TIMEOUT*), over TLS too. A timeout is
MAIL-SEND-ERROR with the IO-TIMEOUT as its CAUSE, and the connection is
dropped."
  (unless (message-p message)
    (error 'mail-send-error :message "send expects a message"))
  (let ((from (envelope-sender message))
        (rcpts (envelope-recipients message))
        (data (print-message message)))
    (unless from
      (error 'mail-send-error :message "message has no From"))
    (unless rcpts
      (error 'mail-send-error :message "no recipients"))
    (let* ((read-timeout (smtp-read-timeout backend))
           (socket (%with-transport-errors (backend)
                     (io-socket:socket-connect (smtp-host backend) (smtp-port backend)
                                               :connect-timeout (smtp-connect-timeout backend)
                                               :read-timeout read-timeout
                                               :write-timeout read-timeout)))
           (streams '())
           (done nil))
      (flet ((text (binary)
               (let ((s (%text-stream binary)))
                 (push s streams)
                 s))
             (tls ()
               (let ((s (%tls-stream backend socket)))
                 (push s streams)
                 s)))
        (unwind-protect
             (%with-transport-errors (backend)
               (let ((stream (text (if (smtp-tls backend) (tls) socket)))
                     (*step-timeout* read-timeout))
                 (smtp-dialogue stream stream
                                :from from
                                :recipients rcpts
                                :data data
                                :ehlo-host (smtp-ehlo-host backend)
                                :username (smtp-username backend)
                                :password (slot-value backend 'password)
                                :starttls (and (smtp-starttls backend)
                                               (lambda ()
                                                 (let ((s (text (tls))))
                                                   (values s s))))
                                :tls
                                (smtp-tls backend)
                                :allow-plaintext-auth
                                (smtp-allow-plaintext-auth backend))
                 (setf done t)))
          (%close-quietly streams socket (not done))))))
  message)
