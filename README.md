# mail-protocol

Email **compose / parse / send / IMAP** for [cl-stack](https://github.com/egao1980/cl-stack). MIME wire format is [`mime-protocol`](https://github.com/egao1980/mime-protocol).

| System | Role | OCI |
|--------|------|-----|
| `mail-protocol` (`stack-mail`) | `make-message` / `add-alternative` / `add-attachment` / `parse-message` / `send` / IMAP | **0.6.0** |
| `mail-backend-memory` | Default in tests — records sent messages | **0.5.0** |
| `mail-backend-smtp` | SMTP over [io-socket](https://github.com/egao1980/io-protocol#io-socket-deadline-bounded-socket-streams): AUTH PLAIN / LOGIN, STARTTLS, implicit TLS (cl-stack-ssl) | **0.7.0** |

Bcc is envelope-only (stripped from `print-message`).

## Compose (Python `email.message.EmailMessage`)

```lisp
(asdf:load-system "mail-backend-memory")

(let ((msg (stack-mail:make-message
            :from "alice@ex.com" :to "b@ex.com"
            :subject "Report" :body "See the attached report.")))
  (stack-mail:add-alternative msg "<p>See the attached <b>report</b>.</p>")    ; add_alternative
  (stack-mail:add-attachment msg (alexandria:read-file-into-byte-vector "r.pdf") ; add_attachment
                             :filename "r.pdf")                              ; → application/pdf
  (stack-mail:send msg)
  (stack-mail:print-message msg))
```

- `make-message` writes `Date` (RFC 5322, UTC: `Mon, 23 Nov 2026 21:04:05 +0000`) and `Message-ID` (`<time.sequence.pid.nonce@domain-of-From>`: a per-process counter taken under a lock, so IDs never repeat across threads, the process id and 64 random bits per process, drawn again in a forked child or a restored image). `:date` takes `t` (now, from datetime-protocol's clock), a string, an `instant` or `nil`; `:message-id` takes `t`, a string or `nil`. `format-message-date` / `make-message-id` are `email.utils.formatdate` / `make_msgid`.
- Header names print in canonical case (`From`, `Subject`, `MIME-Version`, `Message-ID`). Header lines fold at 78 (RFC 5322 §2.1.1).
- Addresses (`:from` `:to` `:cc` `:bcc`, a string or a list) are RFC 5322 address lists: `address-list` cuts them at the commas between addresses, not inside `"Doe, John" <john@ex.com>`, a comment or a group (`Team: a@ex.com, b@ex.com;`). `parse-address` gives the addr-spec and display name of a mailbox (`"Ann <ann@ex.com>"` → `"ann@ex.com"` `"Ann"`), `address-mailboxes` the members of a group, as `email.utils.getaddresses`. A display name keeps its dots and spacing (`J.R.R. Tolkien`). An address after a group's `;` without a comma (`Team: a@ex.com; b@ex.com`) is refused with `mail-address-error`, never dropped; an address that does not parse, ASCII or not (`Zoe Smith`, `Zoe <z@x.example>;`, `Zoe: a@x.example;;`), is refused when the message is made (#13): Python's `getaddresses` reads `('', '')` for these, so no reader would find a recipient there. A comment separates words as a blank does: `=?utf-8?q?a?= (c) =?utf-8?q?b?= <z@x.example>` reads as `a b`, as Python's headerregistry reads it.
- `parse-addr-spec` / `valid-addr-spec-p` check one strict RFC 5321 Mailbox, for validation (JSON Schema `email` / `idn-email`) rather than for reading headers (#25). Local part: dot-atoms or a quoted string, at most 64 octets. Domain: labels through UTS #46 ToASCII ([cl-stack-idna](https://github.com/egao1980/cl-stack-idna)), or an address literal `[192.0.2.1]` / `[IPv6:2001:db8::1]` ([ip-protocol](https://github.com/egao1980/ip-protocol)). At most 254 octets. No display name, comment, blank, bare local part, or fullwidth `＠`. `:idn nil` keeps the address ASCII; the default allows RFC 6531 non-ASCII. `(parse-addr-spec "\"a b\"@example.org")` → `"\"a b\""` `"example.org"`. Anything else signals `mail-address-error`: `mail-address-error-cause` is the `idna-error` or `ip-parse-error` underneath, and restart `use-value` checks another address. Test rows: JSON-Schema-Test-Suite `format-email` / `format-idn-email` plus RFC edge cases, each with Python `email-validator`'s verdict; 108 of 119 agree, and each difference is listed with its reason (`tests/addr-spec-test.lisp`).
- Non-ASCII goes out as Python's `EmailMessage` sends it: the Subject's non-ASCII words, and a non-ASCII (or unfoldable) display name of a mailbox or a group or a comment (an empty group name too), as RFC 2047 encoded-words, a non-ASCII obsolete route dropped (`=?utf-8?b?...?=`). Comments and blanks stay where they were, as `EmailMessage` keeps them (`Zoë (c) Smith <a@x.example>` → `=?utf-8?b?Wm/Dqw==?= (c) Smith <a@x.example>`, `<a(c)@x.example>` kept); a non-ASCII comment is encoded one nesting level at a time with its quoted-pairs undone, so `(c\(ö)` decodes as `c(ö` and `(Zoë (nested \) ü) x)` keeps its nesting; `message-subject`, `message-from`, `message-to` and `message-cc` decode the display names again. A non-ASCII attachment filename goes out as `filename*=utf-8''…` alone, and a long one (a 400-character CJK or 1100-character ASCII name) as RFC 2231 continuations within 78 octets a line, as Python writes them; continuations from Python or Thunderbird read back (mime-protocol 0.3.4). `add-attachment` and `add-alternative` on a parsed message keep a raw (non-UTF-8) Subject or other field as the octets it came in. A parsed body decodes in its `charset=` through `encoding-protocol:find-encoding` (0.6.0), so IANA names and Python's aliases work (`Shift_JIS`, `windows-31j`, `euc-jp`, `gb2312`, `KOI8-R`), and an unknown name is never interned. `shift_jis` reads as CP932 and `gb2312` as GBK, the supersets mail sends under those labels (`mime-protocol:charset-superset`, 0.6.1). `iso-2022-jp`, `big5`, `euc-kr`, `cp949` and `gb18030` load their encoding-protocol system the first time a message needs one (#21); a charset nothing defines reads as UTF-8 (#17). A delivered image without ASDF at run time should load them before it is saved: `(encoding-protocol:load-charsets :all)` before `save-lisp-and-die`, or depend on `encoding-protocol/cjk`. The body is 8bit text in its charset (`add-alternative … :charset`, a `text/*; charset=` attachment), or quoted-printable when a line is longer than the 998 octets SMTP carries. A string attachment of another type (`application/json`) keeps that type.
- A subtype (`:subtype`) and a disposition (`add-attachment … :disposition`) must be tokens: `"attachment; filename=x.exe"` signals `mail-parse-error` rather than add a parameter.
- CR, LF or NUL in an address signals `mail-address-error` (a `mail-parse-error`, restart `use-value`); in the Subject or another header, mime-protocol's `mime-header-error`. A line break would add header fields or SMTP commands (Python: `ValueError`).
- `print-message` returns octets, one character per octet (mime-protocol's `print-mime`): write it to the wire through ISO-8859-1.
- `add-alternative content &key (subtype "html") charset` makes the body `multipart/alternative`. `add-attachment data &key content-type filename disposition` makes the message `multipart/mixed` (body first). Octets are base64; a string is a text attachment. The content type defaults from the filename. Either order nests as `mixed(alternative(text, html), attachments…)`.
- Reading: `message-body` (`:subtype "html"` for the HTML part), `message-attachments`, `message-date`, `message-id`.
- `message-body` never fails on octets that do not match the charset (0.6.0, #27): received mail often has 8-bit octets under `us-ascii`, none named, or Latin-1 labelled UTF-8. Each ill-formed sequence becomes U+FFFD, as Python's `get_content()` does; in a charset other than UTF-8 and US-ASCII the text is then read as UTF-8 that way. `:strict t` signals `mail-decode-error` (a `mail-parse-error`; `mail-decode-error-charset`, `mail-decode-error-cause` = the encoding-protocol condition) with restarts `use-value` (your text) and `continue` (the UTF-8 reading).

## Send over SMTP (Python `smtplib`)

```lisp
(asdf:load-system "mail-backend-smtp")

;; smtplib.SMTP("smtp.example.com", 587); starttls(); login(user, pw)
(mail-backend-smtp:use-smtp-backend :host "smtp.example.com" :port 587 :starttls t
                                    :username "me@example.com" :password "app-password")
;; smtplib.SMTP_SSL("smtp.example.com")            ; port 465
(mail-backend-smtp:use-smtp-backend :host "smtp.example.com" :tls t
                                    :username "me@example.com" :password "app-password")
(stack-mail:send msg)
```

| keyword | default | |
|---|---|---|
| `:host` `:port` | `"127.0.0.1"`, 465 with `:tls`, else 25 | |
| `:tls` | `nil` | implicit TLS (SMTPS) |
| `:starttls` | `nil` | upgrade after EHLO; a server that does not offer STARTTLS is an error, never a plain send |
| `:username` `:password` | `nil` | AUTH PLAIN, else LOGIN, whichever the server offers first; only over `:tls` or `:starttls` (0.6.0): without either a send is `mail-auth-error` before anything is written |
| `:allow-plaintext-auth` | `nil` | `t` lets AUTH go over a connection without TLS (a local relay) |
| `:tls-verify` | `:required` | `cl-stack-ssl:make-tls-client-stream`'s `:verify`: SNI, chain and host name checked (an IP host against the certificate's IP entries); `:optional`; `nil`: no check |
| `:tls-ca-file` | `nil` | a PEM file whose certificates are the only ones trusted (0.7.0); `nil`: the OS trust store. The stack TLS defaults apply either way |
| `:ehlo-host` | `"localhost"` | |
| `:connect-timeout` | `30` | seconds for the TCP connect and the TLS handshake (implicit or STARTTLS) |
| `:read-timeout` | `600` | seconds to wait for each reply, and for each write (a command, 64 KiB of DATA) to finish (`nil`: no limit); a server that stops answering, or stops reading a large message, is `mail-send-error` naming the reply or the message, the io-socket `io-timeout` as its `cause`, on every OS (Windows included), and the connection is closed. The connection is an io-socket `deadline-stream` with this as its idle read/write window, and each step runs under `io-socket:with-io-deadline` of the same length, which also bounds cl+ssl's waits over TLS (SBCL; on other Lisps TLS waits are not bounded). 600 is RFC 5321 §4.5.3.2's longest client timeout (the reply to the end of DATA), so a slow server that has taken the message is not given up on |

A failed TLS handshake (implicit or STARTTLS) is `mail-send-error` whose `cause` is a `cl-stack-ssl:tls-error` (`ssl-verify-error` for a refused certificate, `tls-handshake-error` for the rest).

Changed in mail-backend-smtp 0.7.0: a host given as an IP address is checked against the certificate's IP entries (before, cl+ssl matched it like a DNS name, so a certificate with the IP only in its CN passed). Such a certificate now fails with `ssl-verify-error`; `:tls-verify nil` sends without the check.

The envelope is what smtplib's `send_message` uses: `envelope-sender` is the addr-spec of `Sender`, else of the first `From` mailbox (`""`, the null reverse-path `MAIL FROM:<>` for bounces, when that field is empty or its mailbox is `<>`, as in `Mailer Daemon <>` or `<> (bounce)`), and `envelope-recipients` the addr-specs of every `To`, `Cc` and `Bcc` mailbox, group members included, each once, `<>` refused (the local part is case-sensitive, the domain is not, RFC 5321 §2.4). `From: Ann <ann@ex.com>` goes out as `MAIL FROM:<ann@ex.com>` (#4). Both are worked out before connecting, so a bad address sends nothing.

No SMTP command carries CR or LF: an address that holds one is refused when the message is made, `smtp-dialogue` reduces every path argument to its addr-spec, and any command line with CR or LF is refused with `mail-send-error` before it is written, as smtplib's `putcmd` does (#8). AUTH PLAIN refuses a NUL in the credentials. Once the server has taken the message (250 after DATA), the send has succeeded: a missing or odd reply to QUIT, or a dropped connection, is not an error, so a retry never delivers twice. `MAIL FROM` gets `BODY=8BITMIME` when the data has 8-bit octets and the server offers it, and `SMTPUTF8` for a non-ASCII envelope address (a server without SMTPUTF8 is an error).

Conditions: `mail-send-error` (`code` = SMTP reply code, `cause` = the io-socket condition (an `io-timeout` subclass, or `io-socket-error` for a refused or reset connection), else the usocket / stream / cl+ssl condition) and its subclass `mail-auth-error` (535, or no common AUTH mechanism). `smtp-dialogue` drives the protocol on any pair of character streams, one character per octet (tests script it), an optional `:await-reply` function called before each reply (the backend passes none: io-socket bounds its waits); the backend's streams are ISO-8859-1, so `print-message`'s octets reach the wire as they are (#5). The DATA payload is sent as smtplib sends it: every line end (CRLF, a bare LF or a bare CR) becomes CRLF before dot-stuffing, so a bare CR never reaches the wire and a body holding `<CR>.<CR>` cannot end the message early (SMTP smuggling, #7).

## IMAP

Since 0.6.0 (#28): a FETCH response is read as IMAP syntax (atoms, quoted strings, literals by their size, lists, sections), so the body is the value of the `RFC822` / `BODY[]` item and never text inside another item (a sender's Subject in `ENVELOPE`). A status word other than OK, NO, BAD, BYE and PREAUTH is `:unknown`: server text is never interned. `imap-login` refuses with `imap-auth-error`, before anything is written, when the server advertises `LOGINDISABLED` (RFC 3501 §6.2.3); a password with CR, LF, NUL or a lone surrogate is refused with a message that names the password and does not show it, and the condition does not keep it. A `* BYE` greeting is `imap-error` (status `:bye`) and leaves the client `:disconnected`. Reply lines are bounded: `*imap-max-line-octets*` (1000000, imaplib's `_MAXLINE`; a literal's content is not counted) and `*imap-max-response-lines*` per command (1000000); over either is `imap-error` and the connection is dropped. SMTP has the same: `mail-backend-smtp:*smtp-max-line-octets*` (8192, smtplib's) and `*smtp-max-reply-lines*` (1000), `mail-send-error`.

IMAP (`imap-client`): `imap-connect` `imap-login` `imap-select` `imap-fetch` `imap-search` `imap-append` `imap-store` `imap-capability` `imap-enable` `imap-idle`, and `imap-command` for any other command. Inject a stream or `io-fn` — no live server required. FETCH RFC822 bodies go through `parse-message`. Conditions: `imap-error`, `imap-auth-error`, `imap-argument-error`.

Every argument is checked before anything is written (#9). CR, LF or NUL in a user, password, mailbox name, search criteria, sequence set or FETCH items is refused with `imap-argument-error`, as Python's `imaplib` refuses it: a line break would end the command and the rest would reach the server as another tagged command. A string goes as an atom when every character is an ASTRING-CHAR, else quoted (`\` and `"` escaped), as `imaplib`'s `_astring` does, with one deliberate difference: `_astring` passes a value that already starts and ends with `"` through as it is, while this client quotes it again (`"\"x\""`), so a value is always a value and never command syntax (use `imap-raw` for syntax); 8-bit text, or more than 1024 octets, goes as a literal (`{n}`, then the value after the server's `+` continuation; a tagged NO instead ends the command there). Mailbox names are text (`"Entwürfe"`) and go in modified UTF-7 (`Entw&APw-rfe`, RFC 3501 §5.1.3; `imap-utf7-encode` / `imap-utf7-decode`), or as UTF-8 quoted strings once `(imap-enable c "UTF8=ACCEPT")` succeeds. `imap-search` takes search-key syntax as a string (`"FROM alice UNSEEN"`, 7-bit) or a list whose strings are quoted for you (`'(:from "Zoe Smith" :subject "Grüße")`, non-ASCII as literals under `CHARSET UTF-8`). Response literals on untagged lines are read by size, so a body line never passes for the tagged reply; raw text that would end the command in `{n}` is refused. Give the client a binary stream (`(unsigned-byte 8)`, e.g. `usocket:socket-connect … :element-type '(unsigned-byte 8)`; the portable choice), a Latin-1 character stream (both are octet mode: UTF-8 octets out, exact literal sizes, and any reply text reads, one character per octet, such as GreenMail's Latin-1 answer to a second `CREATE` of `Entwürfe`), or a strict UTF-8 one; a replacement character or another charset is refused, and an undecodable octet on a UTF-8 stream is an `imap-error` that leaves the client `:disconnected`. Fetched bodies are parsed from their octets.

`imap-select` sets `imap-client-selected` and state `:selected` only on OK; NO or BAD is an `imap-error` and leaves no mailbox selected (a selected client goes back to `:authenticated`, as `imaplib` drops to `AUTH`; RFC 3501 §6.3.1). `imap-utf7-decode` takes only the canonical form `imap-utf7-encode` writes (RFC 3501 §5.1.3): printable ASCII in base64 (`&AGE-`), leftover or non-zero padding bits (`&A-`, `&AOR-`), a `/` or `=` in a run, adjacent runs, a lone surrogate, raw 8-bit or control characters, and a CR, LF or NUL in the result are each an `imap-error` (#16).

`imap-append` sends a message (a `message`, as `print-message` writes it; a string, as UTF-8; or octets) as a literal, its bare CRs and LFs made CRLF as `imaplib`'s `append` does, with optional `:flags` (`'("\\Seen")`) and `:date` (`"27-Nov-2026 10:00:00 +0000"`). `imap-store` sets flags: `(imap-store c 2 '("\\Deleted"))` sends `STORE 2 +FLAGS (\Deleted)`; `:mode :remove` / `:replace`, `:silent t` (`.SILENT`) and `:uid t` (`UID STORE`). A literal is the one place CR LF may go: `imap-literal` makes one for `imap-command` (a string or octets, no NUL), while every other argument, flags and dates included, still refuses CR, LF and NUL. NO or BAD to either is an `imap-error`.

```lisp
(let ((c (stack-mail:make-imap-client
          :io-fn (lambda (cmd) …))))
  (stack-mail:imap-connect c)
  (stack-mail:imap-login c "user" "pass")
  (stack-mail:imap-select c "INBOX")
  (stack-mail:imap-search c "ALL")
  (stack-mail:imap-fetch c "1" :items "RFC822"))
```

## Tests

`cl-repo test --system mail-protocol`. The SMTP tests in `tests/compose-send-test.lisp` run against Mailpit (AUTH on 11026, STARTTLS on 11027, implicit TLS on 11028, a test CA in `MAIL_SMTP_TEST_CA`) and skip without it; the file header has the `docker run` lines. `live-display-name-send` and `live-non-ascii-send` use a plain Mailpit (`MAIL_SMTP_TEST_PLAIN_PORT`, default 11025). The IMAP live tests in `tests/imap-live-test.lisp` run against GreenMail (`MAIL_IMAP_TEST_PORT`, default 23143; `MAIL_IMAP_TEST_SMTP_PORT`, default 23025) and skip without it; the file header has the `docker run` line. Everything else needs no server: capture servers on an ephemeral port record the wire.

## License

MIT — see [LICENSE](LICENSE).
