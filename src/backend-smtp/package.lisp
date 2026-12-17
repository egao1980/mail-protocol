(defpackage #:mail-backend-smtp
  (:use #:cl #:mail-protocol)
  (:export #:smtp-backend
           #:make-smtp-backend
           #:use-smtp-backend
           #:smtp-dialogue
           #:dot-stuff
           #:*smtp-max-line-octets*
           #:*smtp-max-reply-lines*))

(in-package #:mail-backend-smtp)
