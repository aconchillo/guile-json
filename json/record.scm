;;; (json record) --- Guile JSON implementation.

;; Copyright (C) 2020-2026 Aleix Conchillo Flaque <aconchillo@gmail.com>
;; Copyright (C) 2018, 2019 Ludovic Courtès <ludo@gnu.org>
;;
;; This file is part of guile-json.
;;
;; guile-json is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3 of the License, or
;; (at your option) any later version.
;;
;; guile-json is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU
;; General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with guile-json. If not, see https://www.gnu.org/licenses/.

;;; Commentary:

;; JSON module for Guile

;; The initial code of this file was copied from GNU Guix:
;;  http://git.savannah.gnu.org/cgit/guix.git/tree/guix/json.scm

;;; Code:

(define-module (json record)
  #:use-module (json builder)
  #:use-module (json parser)
  #:use-module (srfi srfi-9)
  #:export (<=>
            define-json-mapping
            define-json-type
            define-json-type-public))

(define <=> '<=>)

;; Return KEY, the JSON key of FIELD, if it's a string or a symbol. Otherwise
;; throw an error, since no JSON object will ever have that key. This usually
;; happens when a scm->value procedure is given without a key in a field
;; specification, so it is taken as the key.
(define (field-key field key)
  (if (or (string? key) (symbol? key))
      key
      (scm-error 'wrong-type-arg "define-json-mapping"
                 "Key of field `~a' must be a string, got ~s (when giving a \
scm->value procedure the key is required, e.g. (~a getter \"~a\" scm->value))"
                 (list field key field field)
                 (list key))))

;; Return the value of the given FIELD with KEY from TABLE (an alist), or
;; *unspecified* if TABLE doesn't have KEY.
(define (field-value table field key)
  (let ((pair (assoc (field-key field key) table)))
    (if (pair? pair) (cdr pair) *unspecified*)))

;; Value conversions in define-json-type (nested records and #:decode or
;; #:encode procedures). A missing field (*unspecified*) or a JSON null ('null)
;; is kept as it is, so it is not converted. This allows optional fields and
;; writing them back as null.

(define (convertible-value? v)
  (not (or (unspecified? v) (eq? v 'null))))

;; Convert V using PROC, unless V is missing or null.
(define (convert-value proc v)
  (if (convertible-value? v) (proc v) v))

;; Convert V, a JSON array (vector) of alists, into a list of records using
;; PROC.
(define (convert-nested-vector proc v)
  (if (convertible-value? v)
      (map (lambda (e) (convert-value proc e)) (vector->list v))
      v))

;; Convert V, a list of records, into a JSON array (vector) of alists using
;; PROC.
(define (convert-nested-list proc v)
  (if (convertible-value? v)
      (list->vector (map (lambda (e) (convert-value proc e)) v))
      v))

(define-syntax-rule (define-json-reader json->record ctor spec ...)
  "Define JSON->RECORD as a procedure that converts a JSON representation,
read from a port, string, or alist, into a record created by CTOR and following
SPEC, a series of field specifications."
  (define (json->record input)
    (let ((table (cond ((port? input)
                        (json->scm input))
                       ((string? input)
                        (json-string->scm input))
                       ;; This allows to pass native values.
                       ((or (null? input) (pair? input))
                        input))))
      (let-syntax ((extract-field (syntax-rules ()
                                    ((_ table (field key scm->value value->scm))
                                     (scm->value (field-value table 'field key)))
                                    ((_ table (field key scm->value))
                                     (scm->value (field-value table 'field key)))
                                    ((_ table (field key))
                                     (field-value table 'field key))
                                    ((_ table (field))
                                     (field-value table 'field (symbol->string 'field))))))
        (ctor (extract-field table spec) ...)))))

(define-syntax-rule (define-json-writer record->json spec ...)
  "Define RECORD->JSON as a procedure that converts a RECORD into its JSON
representation following SPEC, a series of field specifications."
  (define (record->json record)
    (let-syntax ((extract-field (syntax-rules ()
                                  ((_ (field getter key scm->value value->scm))
                                   (cons (field-key 'field key) (if (unspecified? (getter record)) *unspecified* (value->scm (getter record)))))
                                  ((_ (field getter key scm->value))
                                   (cons (field-key 'field key) (getter record)))
                                  ((_ (field getter key))
                                   (cons (field-key 'field key) (getter record)))
                                  ((_ (field getter))
                                   (cons (symbol->string 'field) (getter record))))))
      (let* ((full-object `(,(extract-field spec) ...))
             (object (filter (lambda (p) (not (unspecified? (cdr p))))
                             full-object)))
        (scm->json-string object)))))

(define-syntax-rule (define-native-reader scm->record ctor spec ...)
  "Define SCM->RECORD as a procedure that converts an alist into a record
created by CTOR and following SPEC, a series of field specifications."
  (define (scm->record table)
    (let-syntax ((extract-field (syntax-rules ()
                                  ((_ table (field key scm->value value->scm))
                                   (scm->value (field-value table 'field key)))
                                  ((_ table (field key scm->value))
                                   (scm->value (field-value table 'field key)))
                                  ((_ table (field key))
                                   (field-value table 'field key))
                                  ((_ table (field))
                                   (field-value table 'field (symbol->string 'field))))))
      (ctor (extract-field table spec) ...))))

(define-syntax-rule (define-native-writer record->scm spec ...)
  "Define RECORD->SCM as a procedure that converts a RECORD into it an alist
representation following SPEC, a series of field specifications."
  (define (record->scm record)
    (let-syntax ((extract-field (syntax-rules ()
                                  ((_ (field getter key scm->value value->scm))
                                   (cons (field-key 'field key) (if (unspecified? (getter record)) *unspecified* (value->scm (getter record)))))
                                  ((_ (field getter key scm->value))
                                   (cons (field-key 'field key) (getter record)))
                                  ((_ (field getter key))
                                   (cons (field-key 'field key) (getter record)))
                                  ((_ (field getter))
                                   (cons (symbol->string 'field) (getter record))))))
      (let ((full-object `(,(extract-field spec) ...)))
        (filter (lambda (p) (not (unspecified? (cdr p)))) full-object)))))

(define-syntax define-json-mapping
  (syntax-rules (<=>)
    "Define RTD as a record type with the given FIELDs and GETTERs, à la SRFI-9,
and define JSON->RECORD as a conversion from JSON (from a port, string or alist)
to a record of this type. Optionally, define RECORD->JSON as a conversion from a
record of this type to a JSON string. Additionally, define SCM->RECORD as a
conversion from an alist to a record of this type (equivalent to JSON->RECORD
when passing an alist) and RECORD->SCM as a conversion from a record of this
type to an alist."
    ((_ rtd ctor pred json->record (field getter spec ...) ...)
     (begin
       (define-record-type rtd
         (ctor field ...)
         pred
         (field getter) ...)

       (define-json-reader json->record ctor
         (field spec ...) ...)))
    ((_ rtd ctor pred json->record <=> record->json (field getter spec ...) ...)
     (begin
       (define-record-type rtd
         (ctor field ...)
         pred
         (field getter) ...)

       (define-json-reader json->record ctor
         (field spec ...) ...)

       (define-json-writer record->json
         (field getter spec ...) ...)))
    ((_ rtd ctor pred json->record <=> record->json <=> scm->record <=> record->scm (field getter spec ...) ...)
     (begin
       (define-record-type rtd
         (ctor field ...)
         pred
         (field getter) ...)

       (define-json-reader json->record ctor
         (field spec ...) ...)

       (define-json-writer record->json
         (field getter spec ...) ...)

       (define-native-reader scm->record ctor
         (field spec ...) ...)

       (define-native-writer record->scm
         (field getter spec ...) ...)))))

;; Helpers to generate the names of the procedures defined by define-json-type
;; (e.g. make-account, account-id or json->account for <account>). They are
;; used at expansion time.
(eval-when (expand load eval)
  (define (gen-id template-id . args)
    (datum->syntax
     template-id
     (string->symbol
      (apply string-append
             (map (lambda (x)
                    (if (string? x) x (symbol->string (syntax->datum x))))
                  args)))))

  (define (cleanup-single-rtd template-id)
    (datum->syntax
     template-id
     (string->symbol
      (string-delete
       (lambda (c) (or (eq? c #\<) (eq? c #\>)))
       (symbol->string (syntax->datum template-id))))))

  (define (cleanup-vector-rtd template-id)
    (cleanup-single-rtd (datum->syntax template-id (vector-ref (syntax->datum template-id) 0))))

  (define (cleanup-rtd template-id)
    (if (vector? (syntax->datum template-id))
        (cleanup-vector-rtd template-id)
        (cleanup-single-rtd template-id)))

  ;; Return all the names defined by define-json-type for RTD and FIELDS: the
  ;; record type, constructor, predicate, getters and conversion procedures.
  (define (json-type-names rtd fields)
    (let ((name (cleanup-rtd rtd)))
      (append
       (list rtd
             (gen-id rtd "make-" name)
             (gen-id rtd name "?"))
       (map (lambda (f)
              (syntax-case f ()
                ((field spec ...) (gen-id rtd name "-" #'field))))
            fields)
       (list (gen-id rtd "json->" name)
             (gen-id rtd name "->json")
             (gen-id rtd "scm->" name)
             (gen-id rtd name "->scm")))))

  ;; Split SPECS (a list of syntax objects) at the first keyword. Return a
  ;; pair with the specs before the keyword and the rest.
  (define (split-at-keyword specs)
    (let loop ((specs specs) (positional '()))
      (if (or (null? specs) (keyword? (syntax->datum (car specs))))
          (cons (reverse positional) specs)
          (loop (cdr specs) (cons (car specs) positional)))))

  ;; Return an alist of keyword options (#:decode and #:encode) and their
  ;; expressions from OPTIONS, a list of syntax objects of field specification
  ;; F.
  (define (field-options f options)
    (let loop ((options options) (result '()))
      (if (null? options)
          result
          (let ((option (syntax->datum (car options))))
            (cond
             ((not (memq option '(#:decode #:encode)))
              (syntax-violation 'define-json-type
                                "unknown field option (expected #:decode or #:encode)"
                                f (car options)))
             ((null? (cdr options))
              (syntax-violation 'define-json-type "missing value for field option"
                                f (car options)))
             ((assq option result)
              (syntax-violation 'define-json-type "duplicate field option"
                                f (car options)))
             (else
              (loop (cddr options) (acons option (cadr options) result))))))))

  ;; Return the define-json-mapping field specification for F, a
  ;; define-json-type field specification of record type RTD:
  ;;
  ;;   (field [key [type]] [#:decode proc] [#:encode proc])
  (define (json-type-field rtd f)
    (syntax-case f ()
      ((field spec ...)
       (let* ((split (split-at-keyword #'(spec ...)))
              (positional (car split))
              (options (field-options f (cdr split)))
              (getter (gen-id rtd (cleanup-rtd rtd) "-" #'field)))
         (cond
          ((> (length positional) 2)
           (syntax-violation 'define-json-type
                             "invalid field specification (expected (field [key [type]] [#:decode proc] [#:encode proc]))"
                             f))
          ;; Nested record type.
          ((= (length positional) 2)
           (unless (null? options)
             (syntax-violation 'define-json-type
                               "#:decode and #:encode can't be used with a nested record type"
                               f))
           (let ((key (car positional))
                 (type (cadr positional)))
             ;; The nested record converters are referenced inside a lambda
             ;; because the nested record type might be defined later.
             #`(field
                #,getter
                #,key
                #,(if (vector? (syntax->datum type))
                      #`(lambda (v)
                          (convert-nested-vector #,(gen-id type "scm->" (cleanup-rtd type)) v))
                      #`(lambda (v)
                          (convert-value #,(gen-id type "scm->" (cleanup-rtd type)) v)))
                #,(if (vector? (syntax->datum type))
                      #`(lambda (v)
                          (convert-nested-list #,(gen-id type (cleanup-rtd type) "->scm") v))
                      #`(lambda (v)
                          (convert-value #,(gen-id type (cleanup-rtd type) "->scm") v))))))
          ;; Custom value conversions.
          ((pair? options)
           (let ((key (if (null? positional)
                          (symbol->string (syntax->datum #'field))
                          (car positional)))
                 (decode (assq-ref options #:decode))
                 (encode (assq-ref options #:encode)))
             #`(field
                #,getter
                #,key
                #,(if decode #`(lambda (v) (convert-value #,decode v)) #'(lambda (v) v))
                #,(if encode #`(lambda (v) (convert-value #,encode v)) #'(lambda (v) v)))))
          (else
           #`(field #,getter #,@positional))))))))

(define-syntax define-json-type
  (lambda (x)
    "Define RTD as a record type with the given FIELDs. This will automatically
define a record and its constructor, predicate and fields with their getters as
they would be defined by define-json-mapping."
    (syntax-case x (<=>)
      ((_ rtd field ...)
       (with-syntax ((mapping-rtd #'rtd)
                     (constructor (gen-id #'rtd "make-" (cleanup-rtd #'rtd)))
                     (predicate (gen-id #'rtd (cleanup-rtd #'rtd) "?"))
                     (json->record (gen-id #'rtd "json->" (cleanup-rtd #'rtd)))
                     (record->json (gen-id #'rtd (cleanup-rtd #'rtd) "->json"))
                     (scm->record (gen-id #'rtd "scm->" (cleanup-rtd #'rtd)))
                     (record->scm (gen-id #'rtd (cleanup-rtd #'rtd) "->scm"))
                     ((fields ...)
                      (map (lambda (f) (json-type-field #'rtd f)) #'(field ...))))
         #'(define-json-mapping mapping-rtd
             constructor
             predicate
             json->record <=> record->json <=> scm->record <=> record->scm
             fields ...))))))

(define-syntax define-json-type-public
  (lambda (x)
    "Define RTD as a record type with the given FIELDs, as define-json-type
does, and export the record type, its constructor, predicate, getters and
conversion procedures from the current module."
    (syntax-case x ()
      ((_ rtd field ...)
       (with-syntax (((name ...) (json-type-names #'rtd #'(field ...))))
         #'(begin
             (define-json-type rtd field ...)
             (export name ...)))))))

;;; (json record) ends here
