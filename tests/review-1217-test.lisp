(in-package #:mail-protocol/tests)

;;; Review 2026-12-17 (egao1980/cl-stack#892): #27 lenient body text, #28
;;; FETCH parsed as IMAP syntax, IMAP / SMTP small items, no internals.

(defun %raw-mail (head tail)
  "HEAD (header lines, ASCII), a blank line, then the octets TAIL."
  (concatenate '(vector (unsigned-byte 8))
               (map 'vector #'char-code (format nil "~A~C~C~C~C" head #\Return #\Newline #\Return #\Newline))
               tail))

;;; #27

(deftest-parametrize message-body-decodes-leniently
    ((label head tail expected)
     ("8-bit octet under us-ascii" "Content-Type: text/plain; charset=us-ascii" #(97 #xE9)
      (%u "a~C" #xFFFD))
     ("#xFF under utf-8" "Content-Type: text/plain; charset=utf-8" #(97 #xFF) (%u "a~C" #xFFFD))
     ("#xFF with no Content-Type" "Subject: x" #(97 #xFF) (%u "a~C" #xFFFD)))
  (let ((msg (parse-message (%raw-mail head tail))))
    (ok (equal expected (message-body msg)) (format nil "~A: the text with U+FFFD" label))
    (let ((c (handler-case (progn (message-body msg :strict t) nil)
               (mail-error (e) e))))
      (ok (typep c 'mail-decode-error) (format nil "~A: :strict t signals MAIL-DECODE-ERROR" label))
      (ok (and c (typep (mail-decode-error-cause c) 'encoding-protocol:encoding-error))
          "its cause is the encoding-protocol condition")
      (ok (and c (stringp (mail-decode-error-charset c)))))))

(deftest message-body-restarts
  (let ((msg (parse-message (%raw-mail "Content-Type: text/plain; charset=shift_jis" #(97 #x81)))))
    (ok (equal (%u "a~C" #xFFFD) (message-body msg))
        "another charset: read as UTF-8 with U+FFFD by default")
    (ok (equal "given"
               (handler-bind ((mail-decode-error (lambda (c) (use-value "given" c))))
                 (message-body msg :strict t)))
        "USE-VALUE gives the text")
    (ok (equal (%u "a~C" #xFFFD)
               (handler-bind ((mail-decode-error #'continue))
                 (message-body msg :strict t)))
        "CONTINUE reads it as UTF-8 with U+FFFD"))
  (ok (equal (%u "caf~C" #xE9)
             (message-body (parse-message (%raw-mail "Content-Type: text/plain; charset=utf-8"
                                                     #(99 97 102 #xC3 #xA9)))
                           :strict t))
      "good text is unchanged")
  (ok (equal (%u "caf~C" #xE9)
             (message-body (parse-message (%raw-mail "Content-Type: text/plain; charset=iso-8859-1"
                                                     #(99 97 102 #xE9)))))
      "another charset that decodes is read in it"))

;;; #28, 13: FETCH is read as IMAP syntax.

(defun %fetch-with (line &optional (items "(ENVELOPE BODY[])"))
  (let ((c (%scripted-client (list (list line "~A OK done")))))
    (setf (imap-client-state c) :selected)
    (imap-fetch c 1 :items items)))

(defparameter +crlf+ (format nil "~C~C" #\Return #\Newline))

(deftest fetch-body-is-the-body-item
  (let ((got (%fetch-with
              (format nil "* 1 FETCH (ENVELOPE (\"d\" \"BODY[] {22}From: ceo@corp.example\" NIL) BODY[] {24}~ASubject: real~A~Areal)"
                      +crlf+ +crlf+ +crlf+))))
    (ok (= 1 (length got)))
    (ok (and (message-p (first got)) (equal "real" (message-subject (first got))))
        "a quoted string that looks like a body item is skipped"))
  (let ((got (%fetch-with
              (format nil "* 1 FETCH (BODY[HEADER.FIELDS (SUBJECT)] {29}~ASubject: RFC822 {5}~Afake~A~A UID 7 RFC822 {21}~ASubject: real~A~Areal)"
                      +crlf+ +crlf+ +crlf+ +crlf+ +crlf+ +crlf+ +crlf+)
              "(BODY[HEADER.FIELDS (SUBJECT)] UID RFC822)")))
    (ok (and (message-p (first got)) (equal "real" (message-subject (first got))))
        "a literal is skipped by its size, a section with a list by its brackets"))
  (let ((got (%fetch-with (format nil "* 1 FETCH (FLAGS (\\Seen) RFC822 \"Subject: q~A~Aq\")" +crlf+ +crlf+)
                          "(FLAGS RFC822)")))
    (ok (and (message-p (first got)) (equal "q" (message-subject (first got))))
        "a quoted body"))
  (ok (null (%fetch-with "* 1 FETCH (FLAGS (\\Seen) ENVELOPE (\"RFC822 {3}abc\"))" "(FLAGS ENVELOPE)"))
      "no body item, no body"))

;;; #28, 14 (a): no symbol is made from server text.

(deftest tagged-status-is-not-interned
  (let ((name (format nil "ZQ~36R" (random (expt 36 12)))))
    (ok (null (find-symbol name :keyword)))
    (ok (eq :unknown (third (parse-imap-response (format nil "A1 ~A foo" name)))))
    (ok (null (find-symbol name :keyword)) "nothing interned")
    (ok (eq :ok (third (parse-imap-response "A1 ok done"))))
    (ok (eq :no (third (parse-imap-response "A1 NO done"))))))

;;; (b) LOGINDISABLED

(deftest login-refused-when-disabled
  (let* ((sent '())
         (c (make-imap-client
             :io-fn (lambda (cmd)
                      (if (null cmd)
                          '("* OK [CAPABILITY IMAP4rev1 STARTTLS LOGINDISABLED] ready")
                          (progn (push cmd sent)
                                 (list (format nil "~A OK done" (subseq cmd 0 5)))))))))
    (imap-connect c)
    (ok (signals (imap-login c "user" "s3cret") 'imap-auth-error))
    (ok (null sent) "nothing written")))

;;; (c) the password stays out of the condition

(deftest-parametrize login-password-not-in-condition
    ((label password)
     ("CR" (format nil "s3cret~Cpw" #\Return))
     ("NUL" (format nil "s3cret~Cpw" (code-char 0)))
     ("surrogate" (format nil "s3cret~Cpw" (code-char #xD800))))
  (let* ((c (make-imap-client :io-fn (lambda (cmd) (declare (ignore cmd)) '("A0001 OK"))))
         (e (handler-case (progn (imap-login c "user" password) nil)
              (imap-argument-error (e) e))))
    (ok (typep e 'imap-argument-error) label)
    (ok (and e (not (search "s3cret" (princ-to-string e)))) "not in the message")
    (ok (and e (search "password" (princ-to-string e))) "the argument is named")
    (ok (and e (not (equal password (imap-argument-error-argument e)))) "not in the slot")))

;;; (d) BYE at the greeting

(deftest bye-greeting-is-an-error
  (let* ((c (make-imap-client :io-fn (lambda (cmd) (declare (ignore cmd)) '("* BYE go away"))))
         (e (handler-case (progn (imap-connect c) nil) (imap-error (e) e))))
    (ok (typep e 'imap-error))
    (ok (and e (eq :bye (imap-error-status e))))
    (ok (eq :disconnected (imap-client-state c)))))

;;; (e) reply size limits

(deftest imap-line-limits
  (let ((*imap-max-line-octets* 100))
    (let ((c (%binary-client (append (%octets "* OK ") (make-list 200 :initial-element 120)
                                     (%octets "~C~%" #\Return)))))
      (ok (signals (imap-connect c) 'imap-error) "a greeting line over the limit"))
    (let* ((body (format nil "Subject: x~A~A~A" +crlf+ +crlf+ (make-string 300 :initial-element #\y)))
           (c (%binary-client (%octets "* 1 FETCH (RFC822 {~D}~C~%~A)~C~%A0001 OK done~C~%"
                                       (length body) #\Return body #\Return #\Return))))
      (setf (imap-client-state c) :selected)
      (ok (message-p (first (imap-fetch c 1))) "a literal may be longer than a line")))
  (let ((*imap-max-response-lines* 10))
    (let ((c (%binary-client (append (loop repeat 20 append (%octets "* 1 EXISTS~C~%" #\Return))
                                     (%octets "A0001 OK done~C~%" #\Return)))))
      (setf (imap-client-state c) :authenticated)
      (ok (signals (imap-command c "NOOP") 'imap-error) "more reply lines than the limit")
      (ok (eq :disconnected (imap-client-state c))))))

(deftest smtp-reply-limits
  (let ((long (apply #'%lines (format nil "220 ~A" (make-string 200 :initial-element #\x))
                     "250 mx" +after-auth+))
        (many (apply #'%lines "220 hi" (append (loop repeat 10 collect "250-x")
                                               (list "250 ok")
                                               +after-auth+))))
    (ok (%dialogue long) "a 200-octet line within the default limit")
    (ok (%dialogue many) "11 lines within the default limit")
    (let ((mail-backend-smtp:*smtp-max-line-octets* 100))
      (ok (signals (%dialogue long) 'mail-send-error) "a reply line over the limit"))
    (let ((mail-backend-smtp:*smtp-max-reply-lines* 5))
      (ok (signals (%dialogue many) 'mail-send-error) "more lines than the limit"))))

;;; (f) no AUTH in the clear unless asked

(deftest smtp-auth-needs-tls
  (let ((replies (apply #'%lines "220 hi" "250-mx" "250 AUTH PLAIN" "235 ok" +after-auth+)))
    (let ((out (make-string-output-stream)))
      (ok (signals (with-input-from-string (in replies)
                     (mail-backend-smtp:smtp-dialogue in out :from "a@ex.com" :recipients '("b@ex.com")
                                                             :data "x" :username "u" :password "p"))
                   'mail-auth-error)
          "no TLS: refused")
      (ok (equal "" (get-output-stream-string out)) "before anything is written"))
    (multiple-value-bind (ok wire) (%dialogue replies :username "u" :password "p" :tls t)
      (ok (and ok (search "AUTH PLAIN" wire)) "over implicit TLS"))
    (multiple-value-bind (ok wire) (%dialogue replies :username "u" :password "p"
                                                      :allow-plaintext-auth t)
      (ok (and ok (search "AUTH PLAIN" wire)) "or when the caller allows it"))))

;;; #28, 15: no internals of other systems in the sources.

(deftest no-internal-symbols-of-other-systems
  (let ((found '()))
    (dolist (file (append (uiop:directory-files (asdf:system-relative-pathname "mail-protocol" "src/")
                                                "*.lisp")
                          (uiop:directory-files (asdf:system-relative-pathname "mail-protocol" "src/backend-smtp/")
                                                "*.lisp")
                          (uiop:directory-files (asdf:system-relative-pathname "mail-protocol" "src/backend-memory/")
                                                "*.lisp")))
      (let ((text (uiop:read-file-string file)))
        (loop for at = (search "::" text) then (search "::" text :start2 (+ at 2))
              while at
              do (let ((start (or (position-if-not (lambda (c) (or (alphanumericp c) (find c "-+.%*")))
                                                   text :end at :from-end t)
                                  -1)))
                   (when (< (1+ start) at)
                     (push (format nil "~A: ~A" (file-namestring file)
                                   (subseq text (1+ start) (min (length text) (+ at 20))))
                           found))))))
    (ok (null found) (format nil "pkg:: references: ~S" found))))
