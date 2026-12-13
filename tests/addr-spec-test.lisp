(in-package #:mail-protocol/tests)

;;; egao1980/mail-protocol#25: strict addr-spec check (RFC 5321 Mailbox,
;;; RFC 6531 with :IDN). Rows in reference/addr-spec-cases.sexp, made by
;;; reference/generate.py: JSON-Schema-Test-Suite e2a68a15 format-email
;;; (idn NIL) and format-idn-email (idn T), then this repo's own cases.
;;; Each row also holds Python email-validator 2.3.0's verdict (strict,
;;; quoted local parts and domain literals allowed), the secondary check.

(defparameter *addr-spec-cases*
  (with-open-file (in (asdf:system-relative-pathname
                       "mail-protocol" "tests/reference/addr-spec-cases.sexp")
                      :external-format :utf-8)
    (let ((*read-eval* nil))
      (read in)))
  "Rows (address idn expected email-validator note).")

(deftest-parametrize addr-spec-cases
    ((address idn expected email-validator note) :rows *addr-spec-cases*)
  (ok (eq (eq expected :valid) (valid-addr-spec-p address :idn idn))
      (format nil "~S (idn ~A) is ~(~A~) (email-validator: ~(~A~)): ~A"
              address idn expected email-validator note)))

(defparameter *email-validator-differs*
  `(("\"\"@iana.org" "RFC 5321 Quoted-string may be empty; email-validator wants one character")
    ("a@é.org" "email-validator takes a U-label domain without SMTPUTF8")
    ("a@[ipv6:::1]" "the IPv6 tag is case-insensitive (RFC 5321 4.1.3, ABNF strings)")
    (,(format nil "~C@example.com" (code-char #x85)) "UTF8-non-ascii takes C1 controls (RFC 6532 3.1)")
    (,(format nil "~C@example.com" (code-char #xFFFF)) "UTF8-non-ascii takes noncharacters")
    (,(format nil "~Aa@example.com" (make-string 32 :initial-element (code-char #xE9)))
     "the 64 limit is octets (RFC 5321 4.5.3.1.1); email-validator counts characters")
    ("a@xn--bcher.de" "UTS #46 takes the A-label of U+2246 U+224E U+2248; IDNA2008 (Python idna) does not")
    ("a@[IPv6:fe80::1%en0]" "no zone in an IPv6-address-literal")
    ("a@bücher.de" "email-validator takes a U-label domain without SMTPUTF8")
    (,(format nil "a@ex~Ccom" (code-char #x3002)) "labels are split at the ASCII full stop only")
    (,(format nil "a~Cb@example.com" (code-char #xA0)) "UTF8-non-ascii takes U+00A0 (RFC 6531 3.3)"))
  "Rows where the RFC / suite verdict and email-validator's differ, with why.")

(deftest addr-spec-email-validator-parity
  (let ((differs (loop for (address idn expected email-validator) in *addr-spec-cases*
                       unless (eq expected email-validator)
                         collect address)))
    (ok (equal differs (mapcar #'first *email-validator-differs*))
        (format nil "~D of ~D rows agree with email-validator; the rest are listed"
                (- (length *addr-spec-cases*) (length differs))
                (length *addr-spec-cases*)))))

(deftest parse-addr-spec-parts
  (ok (equal '("\"a\\ b\"" "Example.ORG")
             (multiple-value-list (parse-addr-spec "\"a\\ b\"@Example.ORG"))))
  (ok (equal '("joe" "[IPv6:::1]")
             (multiple-value-list (parse-addr-spec "joe@[IPv6:::1]"))))
  (ok (equal '("δοκιμή" "παράδειγμα.δοκιμή")
             (multiple-value-list (parse-addr-spec "δοκιμή@παράδειγμα.δοκιμή"))))
  (ok (signals (parse-addr-spec "δοκιμή@example.com" :idn nil) 'mail-address-error))
  (ok (signals (parse-addr-spec 2962) 'type-error)))

(deftest parse-addr-spec-conditions
  (testing "a bare local part is refused"
    (ok (signals (parse-addr-spec "2962") 'mail-address-error)))
  (testing "an IDNA failure is the cause"
    (let ((c (handler-case (parse-addr-spec "a@-iana.org")
               (mail-address-error (c) c))))
      (ok (typep c 'mail-address-error))
      (ok (equal "a@-iana.org" (mail-address-error-address c)))
      (ok (typep (mail-address-error-cause c) 'cl-stack-idna:idna-error))))
  (testing "a bad IP literal is the cause"
    (let ((c (handler-case (parse-addr-spec "a@[127.0.0.300]")
               (mail-address-error (c) c))))
      (ok (typep (mail-address-error-cause c) 'ip-protocol:ip-parse-error))))
  (testing "USE-VALUE checks another address"
    (ok (equal '("ann" "ex.example")
               (handler-bind ((mail-address-error
                                (lambda (c) (use-value "ann@ex.example" c))))
                 (multiple-value-list (parse-addr-spec "ann@-ex.example"))))))
  (testing "VALID-ADDR-SPEC-P only answers"
    (ok (valid-addr-spec-p "ann@ex.example"))
    (ng (valid-addr-spec-p "Ann <ann@ex.example>"))
    (ng (valid-addr-spec-p 2962))))
