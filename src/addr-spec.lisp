(in-package #:mail-protocol)

;;; Strict addr-spec check (#25): an RFC 5321 Mailbox, RFC 6531 with IDN.
;;; PARSE-ADDRESS reads what smtplib reads (display names, comments, a bare
;;; local part); this one answers "is this string one mailbox and nothing
;;; else", as JSON Schema "email" / "idn-email" asks.
;;;   Mailbox       = Local-part "@" ( Domain / address-literal )
;;;   Local-part    = Dot-string / Quoted-string        (at most 64 octets)
;;;   Domain        = sub-domain *("." sub-domain)      (UTS #46 via cl-stack-idna)
;;;   address-literal = "[" IPv4 / "IPv6:" IPv6 "]"   (via ip-protocol)
;;; The whole mailbox is at most 254 octets (a 256-octet Path less < >).

(defun %addr-spec-fail (address cause format-control &rest args)
  (error 'mail-address-error :address address :cause cause
                             :message (apply #'format nil format-control args)))

(defun %utf-8-length (string)
  "Octets of STRING in UTF-8."
  (loop for c across string
        sum (let ((code (char-code c)))
              (cond ((< code #x80) 1)
                    ((< code #x800) 2)
                    ((< code #x10000) 3)
                    (t 4)))))

(defun %smtp-atext-p (c idn)
  "RFC 5321 atext: ALPHA DIGIT and !#$%&'*+-/=?^_`{|}~; with IDN also
UTF8-non-ascii (RFC 6531 3.3)."
  (let ((code (char-code c)))
    (if (< code 128)
        (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9)
            (find c "!#$%&'*+-/=?^_`{|}~"))
        idn)))

(defun %quoted-local-end (address)
  "ADDRESS starts with a quoted string: the index after its closing quote.
qtextSMTP is %d32-33 / %d35-91 / %d93-126, quoted-pairSMTP a backslash and
%d32-126; with UTF8-non-ascii in both when IDN is on (checked by the
caller). Signals MAIL-ADDRESS-ERROR when the quote is not closed."
  (let ((n (length address)))
    (loop with i = 1
          while (< i n)
          do (case (char address i)
               (#\\ (incf i 2))
               (#\" (return-from %quoted-local-end (1+ i)))
               (t (incf i))))
    (%addr-spec-fail address nil "the quoted local part is not closed")))

(defun %check-quoted-local (address local idn)
  (loop with n = (1- (length local))
        with i = 1
        while (< i n)
        do (let* ((c (char local i))
                  (code (char-code c)))
             (cond
               ((char= c #\\)
                (let ((code (char-code (char local (1+ i)))))
                  (unless (or (<= 32 code 126) (and idn (>= code 128)))
                    (%addr-spec-fail address nil "quoted-pair of U+~4,'0X" code)))
                (incf i 2))
               ((or (= code 32) (= code 33) (<= 35 code 91) (<= 93 code 126)
                    (and idn (>= code 128)))
                (incf i))
               (t
                (%addr-spec-fail address nil "U+~4,'0X in the quoted local part" code))))))

(defun %check-dot-string (address local idn)
  (loop for start = 0 then (1+ end)
        for end = (position #\. local :start start)
        for atom = (subseq local start end)
        do (when (zerop (length atom))
             (%addr-spec-fail address nil "an empty atom in the local part (a dot at its start or end, or two dots)"))
           (let ((bad (find-if-not (lambda (c) (%smtp-atext-p c idn)) atom)))
             (when bad
               (%addr-spec-fail address nil "U+~4,'0X in the local part" (char-code bad))))
        while end))

(defun %check-address-literal (address literal)
  "LITERAL, the domain \"[...]\": an IPv4 address, or \"IPv6:\" (any case)
and an IPv6 address. Other tags (General-address-literal) have no
registered Standardized-tag and are refused."
  (let* ((inner (subseq literal 1 (1- (length literal))))
         (ipv6 (and (>= (length inner) 5) (string-equal "IPv6:" inner :end2 5)))
         (text (if ipv6 (subseq inner 5) inner)))
    (when (and (not ipv6) (find #\: inner))
      (%addr-spec-fail address nil "an address literal with a tag other than IPv6"))
    (let ((ip (handler-case (ip-protocol:parse-ip text)
                (ip-protocol:ip-error (e)
                  (%addr-spec-fail address e "the address literal ~A is not an IP address" literal)))))
      (unless (if ipv6 (ip-protocol:ipv6-address-p ip) (ip-protocol:ipv4-address-p ip))
        (%addr-spec-fail address nil "the address literal ~A is not an ~:[IPv4~;IPv6~] address"
                         literal ipv6)))))

(defun %check-domain (address domain idn)
  "DOMAIN: labels split at ASCII dots, none empty, the name through UTS #46
ToASCII (cl-stack-idna: hyphens, bidi, joiners, DNS lengths). Without IDN
the domain is ASCII."
  (when (and (not idn) (not (%ascii-p domain)))
    (%addr-spec-fail address nil "a non-ASCII domain (an idn-email domain)"))
  (let ((labels (1+ (count #\. domain))))
    (loop for start = 0 then (1+ end)
          for end = (position #\. domain :start start)
          do (when (= start (or end (length domain)))
               (%addr-spec-fail address nil "an empty label in the domain"))
          while end)
    (let ((ascii (handler-case (cl-stack-idna:to-ascii domain)
                   (cl-stack-idna:idna-error (e)
                     (%addr-spec-fail address e "the domain ~A is not a host name: ~A" domain e)))))
      (unless (= labels (1+ (count #\. ascii)))
        (%addr-spec-fail address nil "the domain has a label separator other than the full stop")))))

(defun %parse-addr-spec (address idn)
  "→ (values local-part domain) of strict Mailbox ADDRESS."
  (let* ((quoted (and (plusp (length address)) (char= #\" (char address 0))))
         (at (if quoted
                 (let ((end (%quoted-local-end address)))
                   (if (and (< end (length address)) (char= #\@ (char address end)))
                       end
                       (%addr-spec-fail address nil "no @ right after the quoted local part")))
                 (position #\@ address))))
    (unless at
      (%addr-spec-fail address nil "no @"))
    (let ((local (subseq address 0 at))
          (domain (subseq address (1+ at))))
      (cond ((zerop (length local)) (%addr-spec-fail address nil "empty local part"))
            (quoted (%check-quoted-local address local idn))
            (t (%check-dot-string address local idn)))
      (when (> (%utf-8-length local) 64)
        (%addr-spec-fail address nil "the local part is over 64 octets"))
      (cond ((zerop (length domain)) (%addr-spec-fail address nil "empty domain"))
            ((char= #\[ (char domain 0))
             (unless (and (char= #\] (char domain (1- (length domain))))
                          (= 1 (count #\[ domain)) (= 1 (count #\] domain)))
               (%addr-spec-fail address nil "a broken address literal"))
             (%check-address-literal address domain))
            (t (%check-domain address domain idn)))
      (when (> (%utf-8-length address) 254)
        (%addr-spec-fail address nil "the mailbox is over 254 octets"))
      (values local domain))))

(defun parse-addr-spec (address &key (idn t))
  "Local part and domain of ADDRESS when it is one strict RFC 5321 Mailbox
and nothing else: no display name, comment, blank or angle bracket, no
bare local part. Local part: a dot-string of atext, or a quoted string
(quoted-pairs of %d32-126), at most 64 octets. Domain: LDH labels through
UTS #46 ToASCII (cl-stack-idna), or an address literal [1.2.3.4] /
[IPv6:...] (ip-protocol). At most 254 octets in all. With IDN (default)
non-ASCII is allowed as RFC 6531 allows it: UTF8-non-ascii in the local
part, U-labels in the domain; without it the address is ASCII (JSON Schema
\"email\" against \"idn-email\"). Domain labels are split at the ASCII full
stop only and an @ is only U+0040.
Signals MAIL-ADDRESS-ERROR (its cause the IDNA-ERROR or IP-PARSE-ERROR
under it, if any); restart USE-VALUE takes another address, which is
checked again. → (values local-part domain), as written."
  (check-type address string)
  (loop
    (restart-case (return-from parse-addr-spec (%parse-addr-spec address idn))
      (use-value (new-address)
        :report "Use another address."
        :interactive %read-address
        (check-type new-address string)
        (setf address new-address)))))

(defun valid-addr-spec-p (address &key (idn t))
  "T when ADDRESS is a string PARSE-ADDR-SPEC takes, else NIL."
  (and (stringp address)
       (handler-case (progn (%parse-addr-spec address idn) t)
         (mail-address-error () nil))))
