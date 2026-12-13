;;; (tests test-record) --- Guile JSON implementation.

;; Copyright (C) 2020-2026 Aleix Conchillo Flaque <aconchillo@gmail.com>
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

;; Unit tests the JSON record mapping

;;; Code:

(define-module (tests test-record)
  #:use-module (srfi srfi-64)
  #:use-module (srfi srfi-43)
  #:use-module (json)
  #:use-module (tests public-types)
  #:use-module (tests runner))

(test-runner-factory json:test-runner)

(test-begin "test-record")

;; Record (only JSON->RECORD).
(define-json-mapping <account>
  make-account
  account?
  json->account
  (id       account-id)
  (username account-username))

(define test-json-account
  "{\"id\":\"11111\",\"username\":\"jane\"}")

(define test-account (json->account test-json-account))
(test-equal "11111" (account-id test-account))
(test-equal "jane" (account-username test-account))

;; Record WITHOUT specific field names.
(define-json-mapping <account>
  make-account
  account?
  json->account <=> account->json
  (id       account-id)
  (username account-username))

(test-equal "{\"id\":\"11111\",\"username\":\"jane\"}"
  (account->json (make-account "11111" "jane")))

(define test-json-account
  "{\"id\":\"22222\",\"username\":\"john\"}")

(define test-account (json->account test-json-account))
(test-equal "22222" (account-id test-account))
(test-equal "john" (account-username test-account))

;; Record WITH specific field names.
(define-json-mapping <account>
  make-account
  account?
  json->account <=> account->json
  (id       account-id "account_id")
  (username account-username "account_username"))

(test-equal "{\"account_id\":\"11111\",\"account_username\":\"user\"}"
  (account->json (make-account "11111" "user")))

;; Record WITH conversion functions.
(define-json-mapping <account>
  make-account
  account?
  json->account <=> account->json
  (id       account-id)
  (username account-username "username"
            (lambda (u) (string-upcase u)) ;; json->value
            (lambda (u) (string-downcase u)))) ;; value->json

(test-equal "{\"id\":\"11111\",\"username\":\"jane\"}"
  (account->json (make-account "11111" "JANE")))

(define test-json-account
  "{\"id\":\"22222\",\"username\":\"john\"}")

(define test-account (json->account test-json-account))
(test-equal "22222" (account-id test-account))
(test-equal "JOHN" (account-username test-account))

;; Record WITH conversion functions and *unspecified* values.
(define-json-mapping <account>
  make-account
  account?
  json->account <=> account->json
  (id       account-id)
  (username account-username)
  (omitted  account-omitted)
  (boolean  account-boolean))

(define test-json-account
  "{\"id\":\"11111\",\"username\":\"jane\",\"boolean\":false}")

(define test-account (json->account test-json-account))
(test-equal "11111" (account-id test-account))
(test-equal "jane" (account-username test-account))
(test-equal *unspecified* (account-omitted test-account))
(test-equal #f (account-boolean test-account))

;; Check idempotence
(define test-account-idem (json->account (account->json test-account)))
(test-equal "11111" (account-id test-account-idem))
(test-equal "jane" (account-username test-account-idem))
(test-equal *unspecified* (account-omitted test-account-idem))
(test-equal #f (account-boolean test-account-idem))

;; Keys must be strings or symbols. A scm->value procedure given without a key
;; is taken as the key, so it should fail instead of silently returning
;; *unspecified* for the field.
(define-json-mapping <license>
  make-license
  license?
  json->license <=> license->json <=> scm->license <=> license->scm
  (name license-name (lambda (x) (string-upcase x))))

;; Return the field name of the invalid key error raised by THUNK, if any.
(define (invalid-key-field thunk)
  (catch 'wrong-type-arg
    (lambda () (thunk) #f)
    (lambda (key subr message args rest) (car args))))

(test-equal 'name (invalid-key-field (lambda () (json->license "{\"name\":\"mit\"}"))))
(test-equal 'name (invalid-key-field (lambda () (scm->license '(("name" . "mit"))))))
(test-equal 'name (invalid-key-field (lambda () (license->json (make-license "mit")))))
(test-equal 'name (invalid-key-field (lambda () (license->scm (make-license "mit")))))

;; Symbol keys are allowed.
(define-json-mapping <license>
  make-license
  license?
  json->license <=> license->json <=> scm->license <=> license->scm
  (name license-name 'name))

(test-equal "mit" (license-name (scm->license '((name . "mit")))))
(test-equal '((name . "mit")) (license->scm (make-license "mit")))
(test-equal "{\"name\":\"mit\"}" (license->json (make-license "mit")))

;; Nested records

(define-json-mapping <link>
  make-link
  link?
  json->link <=> link->json <=> scm->link <=> link->scm
  (type link-type)
  (url link-url))

(define-json-mapping <account>
  make-account
  account?
  json->account <=> account->json
  (id       account-id)
  (username account-username)
  (links    account-links "links"
            (lambda (v) (map scm->link (vector->list v)))
            (lambda (v) (list->vector (map link->scm v)))))

(define test-account
  (make-account "11111" "jane" (list (make-link "test" "http://guile.json"))))
(test-equal "11111" (account-id test-account))
(test-equal "jane" (account-username test-account))
(test-equal (make-link "test" "http://guile.json") (car (account-links test-account)))

(test-equal "{\"id\":\"11111\",\"username\":\"jane\",\"links\":[{\"type\":\"test\",\"url\":\"http://guile.json\"}]}"
  (account->json test-account))

;; Check idempotence
(test-equal (make-account "11111" "jane" (list (make-link "test" "http://guile.json")))
  (json->account (account->json test-account)))

;; Check JSON types

(define-json-type <account-type>
  (id "id")
  (username))

(define test-json-account-type
  "{\"id\":\"11111\",\"username\":\"jane\"}")

(define test-account-type (json->account-type test-json-account-type))
(test-equal "11111" (account-type-id test-account-type))
(test-equal "jane" (account-type-username test-account-type))

;; Check JSON types with nested objects.

(define-json-type <link-type>
  (type)
  (url))

(define-json-type <account-type>
  (id)
  (username)
  (link "link" <link-type>))

(define test-account-type
  (make-account-type "11111" "jane" (make-link-type "test" "http://guile.json")))
(test-equal "11111" (account-type-id test-account-type))
(test-equal "jane" (account-type-username test-account-type))
(test-equal (make-link-type "test" "http://guile.json")
  (account-type-link test-account-type))

(test-equal "{\"id\":\"11111\",\"username\":\"jane\",\"link\":{\"type\":\"test\",\"url\":\"http://guile.json\"}}"
  (account-type->json test-account-type))

;; Check idempotence
(test-equal (make-account-type "11111" "jane" (make-link-type "test" "http://guile.json"))
  (json->account-type (account-type->json test-account-type)))

;; Check JSON types with optional nested objects.

(define-json-type <omitted-type>
  (name))

(define-json-type <account-type>
  (id)
  (username)
  (omitted "omitted" <omitted-type>))

(define test-json-account
  "{\"id\":\"11111\",\"username\":\"jane\"}")

(define test-account-type (json->account-type test-json-account))

(test-equal "11111" (account-type-id test-account-type))
(test-equal "jane" (account-type-username test-account-type))
(test-equal *unspecified* (account-type-omitted test-account-type))

(test-equal (make-account-type "11111" "jane" *unspecified*)
  (json->account-type (account-type->json test-account-type)))

(test-equal (make-account-type "11111" "jane" *unspecified*)
  (scm->account-type (account-type->scm test-account-type)))

;; Check JSON types with vectors.

(define-json-type <account-type>
  (id)
  (username)
  (links "links" #(<link-type>)))

(define test-account-type
  (make-account-type "11111" "jane" (list (make-link-type "test" "http://guile.json"))))
(test-equal "11111" (account-type-id test-account-type))
(test-equal "jane" (account-type-username test-account-type))
(test-equal (make-link-type "test" "http://guile.json")
  (car (account-type-links test-account-type)))

(test-equal "{\"id\":\"11111\",\"username\":\"jane\",\"links\":[{\"type\":\"test\",\"url\":\"http://guile.json\"}]}"
  (account-type->json test-account-type))

;; Check idempotence with vectors
(test-equal (make-account-type "11111" "jane" (list (make-link-type "test" "http://guile.json")))
  (json->account-type (account-type->json test-account-type)))

;; Check JSON types with null nested objects. The field keeps 'null, the same
;; as non-nested fields, so it can be written back as null.

(define-json-type <account-type>
  (id)
  (link "link" <link-type>)
  (links "links" #(<link-type>)))

(define test-json-account
  "{\"id\":\"11111\",\"link\":null,\"links\":null}")

(define test-account-type (json->account-type test-json-account))
(test-equal 'null (account-type-link test-account-type))
(test-equal 'null (account-type-links test-account-type))

(test-equal test-json-account (account-type->json test-account-type))

(test-equal (make-account-type "11111" 'null 'null)
  (scm->account-type (account-type->scm test-account-type)))

;; Null elements in a vector of nested objects are kept too.
(define test-json-account
  "{\"id\":\"11111\",\"links\":[{\"type\":\"test\",\"url\":\"http://guile.json\"},null]}")

(define test-account-type (json->account-type test-json-account))
(test-equal (list (make-link-type "test" "http://guile.json") 'null)
  (account-type-links test-account-type))

(test-equal test-json-account (account-type->json test-account-type))

;; Nested types can be defined after the type that uses them.

(define-json-type <later-account-type>
  (id)
  (link "link" <later-link-type>))

(define-json-type <later-link-type>
  (url))

(test-equal (make-later-account-type "11111" (make-later-link-type "http://guile.json"))
  (json->later-account-type "{\"id\":\"11111\",\"link\":{\"url\":\"http://guile.json\"}}"))
(test-equal 'null
  (later-account-type-link (json->later-account-type "{\"id\":\"11111\",\"link\":null}")))

;; Check JSON types defined with define-json-type-public in another module
;; (tests public-types) without listing anything in #:export.

(define test-public-account
  (json->public-account
   "{\"id\":\"11111\",\"user_name\":\"jane\",\"link\":{\"url\":\"http://guile.json\"},\"links\":[{\"url\":\"http://guile.json\"}]}"))

(test-assert (public-account? test-public-account))
(test-equal "11111" (public-account-id test-public-account))
(test-equal "jane" (public-account-username test-public-account))
(test-equal (make-public-link "http://guile.json") (public-account-link test-public-account))
(test-equal (list (make-public-link "http://guile.json")) (public-account-links test-public-account))
(test-assert (public-link? (public-account-link test-public-account)))
(test-equal "http://guile.json" (public-link-url (public-account-link test-public-account)))

(test-equal "{\"id\":\"11111\",\"user_name\":\"jane\",\"link\":{\"url\":\"http://guile.json\"},\"links\":[{\"url\":\"http://guile.json\"}]}"
  (public-account->json test-public-account))
(test-equal test-public-account
  (scm->public-account (public-account->scm test-public-account)))
(test-equal '(("url" . "http://guile.json"))
  (public-link->scm (scm->public-link '(("url" . "http://guile.json")))))
(test-equal "{\"url\":\"http://guile.json\"}"
  (public-link->json (json->public-link "{\"url\":\"http://guile.json\"}")))

;; Exactly all the names generated by define-json-type are exported, and types
;; defined with define-json-type are not.
(define (exported-names module)
  (sort (module-map (lambda (name var) (symbol->string name))
                    (resolve-interface module))
        string<?))

(test-equal
  (sort (map symbol->string
             '(<public-account> make-public-account public-account?
               public-account-id public-account-username
               public-account-link public-account-links
               json->public-account public-account->json
               scm->public-account public-account->scm
               <public-link> make-public-link public-link? public-link-url
               json->public-link public-link->json
               scm->public-link public-link->scm))
        string<?)
  (exported-names '(tests public-types)))

;; Check JSON types with #:decode and #:encode procedures.

(define-json-type <manifest-type>
  (product)
  (train-number "trainNumber" #:decode string->number #:encode number->string)
  (status #:decode string->symbol #:encode symbol->string)
  (count #:decode (lambda (n) (* n 10)))
  (label "label" #:encode string-upcase)
  (wagons "wagons" #(<link-type>)))

(define test-json-manifest
  "{\"product\":\"ICE\",\"trainNumber\":\"369\",\"status\":\"open\",\"count\":2,\"label\":\"fast\",\"wagons\":[{\"type\":\"a\",\"url\":\"b\"}]}")

(define test-manifest (json->manifest-type test-json-manifest))
(test-equal "ICE" (manifest-type-product test-manifest))
(test-equal 369 (manifest-type-train-number test-manifest))
(test-equal 'open (manifest-type-status test-manifest))
(test-equal 20 (manifest-type-count test-manifest))
(test-equal "fast" (manifest-type-label test-manifest))
(test-equal (list (make-link-type "a" "b")) (manifest-type-wagons test-manifest))

(test-equal "{\"product\":\"ICE\",\"trainNumber\":\"369\",\"status\":\"open\",\"count\":20,\"label\":\"FAST\",\"wagons\":[{\"type\":\"a\",\"url\":\"b\"}]}"
  (manifest-type->json test-manifest))
(test-equal '(("trainNumber" . "1") ("status" . "closed"))
  (manifest-type->scm (make-manifest-type *unspecified* 1 'closed *unspecified* *unspecified* *unspecified*)))
(test-equal (make-manifest-type *unspecified* 1 'closed *unspecified* *unspecified* *unspecified*)
  (scm->manifest-type '(("trainNumber" . "1") ("status" . "closed"))))

;; Missing fields and nulls are not converted.
(test-equal (make-manifest-type "ICE" *unspecified* *unspecified* *unspecified* *unspecified* *unspecified*)
  (json->manifest-type "{\"product\":\"ICE\"}"))
(test-equal (make-manifest-type *unspecified* 'null 'null *unspecified* *unspecified* *unspecified*)
  (json->manifest-type "{\"trainNumber\":null,\"status\":null}"))
(test-equal "{\"trainNumber\":null,\"status\":null}"
  (manifest-type->json (make-manifest-type *unspecified* 'null 'null *unspecified* *unspecified* *unspecified*)))

;; Invalid field specifications are rejected when expanding define-json-type.
(define (json-type-syntax-error field)
  (let ((module (make-fresh-user-module)))
    (eval '(use-modules (json)) module)
    (catch 'syntax-error
      (lambda ()
        (eval `(define-json-type <invalid-type> ,field) module)
        #f)
      (lambda (key who message . rest) message))))

(test-equal "#:decode and #:encode can't be used with a nested record type"
  (json-type-syntax-error '(link "link" <link-type> #:decode string->number)))
(test-equal "missing value for field option"
  (json-type-syntax-error '(id #:decode)))
(test-equal "duplicate field option"
  (json-type-syntax-error '(id #:decode string->number #:decode string->symbol)))
(test-equal "unknown field option (expected #:decode or #:encode)"
  (json-type-syntax-error '(id #:read string->number)))
(test-equal "invalid field specification (expected (field [key [type]] [#:decode proc] [#:encode proc]))"
  (json-type-syntax-error '(id "id" <link-type> extra)))
(test-equal #f
  (json-type-syntax-error '(id "id" #:decode string->number)))

(let ((fail-count (test-runner-fail-count (test-runner-current))))
  (test-end "test-record")
  (exit (zero? fail-count)))

;;; (tests test-record) ends here
