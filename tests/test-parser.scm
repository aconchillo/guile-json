;;; (tests test-parser) --- Guile JSON implementation.

;; Copyright (C) 2018-2026 Aleix Conchillo Flaque <aconchillo@gmail.com>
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

;; Unit tests the JSON parser

;;; Code:

(define-module (tests test-parser)
  #:use-module (ice-9 streams)
  #:use-module (json)
  #:use-module (srfi srfi-64)
  #:use-module (tests runner))

(test-runner-factory json:test-runner)

(test-begin "test-parser")

;; Numbers
(test-equal 1234 (json-string->scm "1234"))
(test-equal -1234 (json-string->scm "-1234"))
(test-equal -54.897 (json-string->scm "-54.897"))
(test-equal 0 (json-string->scm "0"))
(test-equal 0.12 (json-string->scm "0.12"))
(test-equal 0 (json-string->scm "0e0"))
(test-equal 1000 (json-string->scm "1e3"))
(test-equal 0.001 (json-string->scm "1E-3"))
(test-error #t (json-string->scm "+"))
(test-error #t (json-string->scm "-"))
(test-error #t (json-string->scm "00"))
(test-error #t (json-string->scm "12a34"))
(test-error #t (json-string->scm "1k-3"))
(test-error #t (json-string->scm "1E-3,"))
(test-error #t (json-string->scm "1E-3p"))

;; Strings
(test-equal "hello guile!" (json-string->scm "\"hello guile!\""))
(test-equal "你好 guile!" (json-string->scm "\"你好 guile!\""))
(test-equal "你好 guile!" (json-string->scm "\"\\u4f60\\u597d guile!\""))
(test-equal "你好 guile!" (json-string->scm "\"\\u4F60\\u597D guile!\""))
(test-equal "hello quoted \"guile\"!" (json-string->scm "\"hello quoted \\\"guile\\\"!\""))

(test-equal "" (json-string->scm "\"\\uE389\"")) ;; between E000-FFFF
(test-equal "" (json-string->scm "\"\\uF101\"")) ;; between E000-FFFF

(test-equal "👍" (json-string->scm "\"\\uD83D\\uDC4D\"")) ;; surrogate pair
(test-equal "guile smiles 😃" (json-string->scm "\"guile smiles \\uD83D\\uDE03\"")) ;; surrogate pair

(test-error #t (json-string->scm "\"\\uD800\"")) ;; missing low surrogate
(test-error #t (json-string->scm "\"\\uDC01\"")) ;; missing high surrogate (this is a low surrogate)
(test-error #t (json-string->scm "\"\\uDFFF\"")) ;; missing high surrogate (this is a low surrogate)
(test-error #t (json-string->scm "\"unfinished hello"))

;; Boolean
(test-equal #t (json-string->scm "true"))
(test-equal #f (json-string->scm "false"))

;; Null
(test-equal 'null (json-string->scm "null"))
(test-equal #nil (json-string->scm "null" #:null #nil))

;; Arrays
(test-equal #() (json-string->scm "[]"))
(test-equal #(1 2 3 4) (json-string->scm "[1,2,3,4]"))
(test-equal #(1 2 3 4) (json-string->scm "   [   1  , 2 , 3,4  ]    "))
(test-equal #(1 2 #(3 4) #(5 6 #(7 8))) (json-string->scm "[1,2,[3,4],[5,6,[7,8]]]" ))
(test-equal #(1 "two" 3 "four") (json-string->scm "[1,\"two\",3,\"four\"]"))
(test-error #t (json-string->scm "[,]"))
(test-error #t (json-string->scm "[,1]"))
(test-error #t (json-string->scm "[1,2,,,5]"))
(test-error #t (json-string->scm "[1,2"))
(test-error #t (json-string->scm "[1,2,]"))

;; Objects
(test-equal '() (json-string->scm "{}"))
(test-equal '(("foo" . "bar")) (json-string->scm "{\"foo\":\"bar\"}"))
(test-equal '(("foo" . "bar") ("fooz" . "barz")) (json-string->scm "{\"foo\":\"bar\", \"fooz\":\"barz\"}"))
(test-equal '(("foo" . #(1 2 3))) (json-string->scm "{\"foo\"   :   [1,2,3]}"))
(test-equal '(("foo" . (("bar" . #(1 2 3))))) (json-string->scm "{\"foo\"   :{\"bar\":  [1,2,3]}}"))
(test-equal '(("foo" . #(1 (("two" . "three"))))) (json-string->scm "{\"foo\":[1,{\"two\":\"three\"}]}"))
(test-error #t (json-string->scm "{\"foo\":\"bar\",}"))
(test-error #t (json-string->scm "{\"foo\":}"))
(test-error #t (json-string->scm "{,}"))
(test-error #t (json-string->scm "{"))

;; Objects (unordered)
(test-equal '() (json-string->scm "{}" #:ordered #f))
(test-equal '(("ham" . 3) ("eggs" . 2) ("green" . 1)) (json-string->scm "{\"green\":1, \"eggs\":2, \"ham\":3}" #:ordered #f))

;; Objects with duplicate keys
(test-equal '(("foo" . "last") ("bar" . 2) ("baz" . #(1 2 3))) (json-string->scm "{\"foo\": \"first\", \"bar\": 2, \"foo\": \"second\", \"baz\": [1, 2, 3], \"foo\": \"last\"}" ))

(test-equal '(("baz" . #(1 2 3)) ("bar" . 2) ("foo" . "last")) (json-string->scm "{\"foo\": \"first\", \"bar\": 2, \"foo\": \"second\", \"baz\": [1, 2, 3], \"foo\": \"last\"}" #:ordered #f))

(test-equal '(("a" . 3) ("b" . 4) ("c" . 5)) (json-string->scm "{\"a\": 1, \"b\": 2, \"a\": 3, \"c\": 5, \"b\": 4}"))
(test-equal '(("a" . (("x" . 2) ("y" . 3)))) (json-string->scm "{\"a\": {\"x\": 1, \"y\": 3, \"x\": 2}}"))

;; Objects with duplicate keys of different sizes. Large objects use a hash
;; table to find duplicate keys, so test on both sides of the threshold. The
;; JSON object has N unique keys plus the first and last keys repeated at the
;; end with new values.
(define (duplicate-keys-json n)
  (let ((pairs (map (lambda (i) (format #f "\"k~a\": ~a" i i)) (iota n))))
    (string-append "{" (string-join pairs ", ")
                   (format #f ", \"k0\": -1, \"k~a\": -2}" (1- n)))))

(define (duplicate-keys-expected n)
  (map (lambda (i)
         (cons (format #f "k~a" i)
               (cond ((= i 0) -1) ((= i (1- n)) -2) (else i))))
       (iota n)))

(for-each
 (lambda (n)
   (test-equal (duplicate-keys-expected n)
     (json-string->scm (duplicate-keys-json n)))
   (test-equal (reverse (duplicate-keys-expected n))
     (json-string->scm (duplicate-keys-json n) #:ordered #f)))
 '(2 17 18 19 20 21 100 50000))

;; Since the following JSON object contains more than one key-value pair, we
;; can't use "test-equal" directly since the output could be unordered.
(define book (json-string->scm "{\"title\":\"A book\",\"author\":\"An author\",\"price\":29.99}"))
(test-equal "A book" (assoc-ref book "title"))
(test-equal "An author" (assoc-ref book "author"))
(test-equal 29.99 (assoc-ref book "price"))

;; Objects with symbol keys
(test-equal '() (json-string->scm "{}" #:symbol-keys #t))
(test-equal '((foo . "bar") (baz . 1))
  (json-string->scm "{\"foo\":\"bar\",\"baz\":1}" #:symbol-keys #t))
(test-equal '((baz . 1) (foo . "bar"))
  (json-string->scm "{\"foo\":\"bar\",\"baz\":1}" #:symbol-keys #t #:ordered #f))
(test-equal '((a . #(((b . 1)) ((c . ((d . "e")))))))
  (json-string->scm "{\"a\":[{\"b\":1},{\"c\":{\"d\":\"e\"}}]}" #:symbol-keys #t))
(test-equal (list (cons (string->symbol "with space") 1) (cons (string->symbol "") 2))
  (json-string->scm "{\"with space\":1,\"\":2}" #:symbol-keys #t))
(test-equal '((foo . "bar"))
  (call-with-input-string "{\"foo\":\"bar\"}"
    (lambda (p) (json->scm p #:symbol-keys #t))))
(test-equal '((a . 1))
  (stream-car (json-seq-string->scm "\x1e{\"a\":1}\n" #:symbol-keys #t)))

;; Objects with symbol keys and duplicate keys (on both sides of the hash table
;; threshold).
(for-each
 (lambda (n)
   (test-equal (map (lambda (p) (cons (string->symbol (car p)) (cdr p)))
                    (duplicate-keys-expected n))
     (json-string->scm (duplicate-keys-json n) #:symbol-keys #t)))
 '(2 30))

;; Objects with symbol keys can be converted back to JSON.
(test-equal "{\"foo\":\"bar\",\"baz\":{\"qux\":[1,2]}}"
  (scm->json-string
   (json-string->scm "{\"foo\":\"bar\",\"baz\":{\"qux\":[1,2]}}" #:symbol-keys #t)))

;; Some extra errors
(test-error #t (json-string->scm "{"))
(test-error #t (json-string->scm "]"))
(test-error #t (json-string->scm "we are missing the double-quotes"))
(test-error #t (json-string->scm "[1,2,3] extra"))
(test-error #t (json-string->scm "{} extra"))

;; Concatenated documents
(call-with-input-string "{}12345 \"concatenated\"    {\"foo\":\"bar\"}"
  (lambda (p)
    (test-equal '() (json->scm p #:concatenated #t))
    (test-equal '12345 (json->scm p #:concatenated #t))
    (test-equal "concatenated" (json->scm p #:concatenated #t))
    (test-equal '(("foo" . "bar")) (json->scm p #:concatenated #t))
    (test-error #t (json->scm p #:concatenated #t))))

(call-with-input-string "{} \"foo\" bar"
  (lambda (p)
    (test-equal '() (json->scm p #:concatenated #t))
    (test-equal "foo" (json->scm p #:concatenated #t))
    (test-error #t (json->scm p #:concatenated #t))))

(call-with-input-string "{"
  (lambda (p)
    (test-error #t (json->scm p #:concatenated #t))))

;; Sequences
(define stream (json-seq-string->scm "\x1e1\n\x1e{}\n\x1e[null,true,false]\n\x1e{data loss"
                                     #:handle-truncate 'replace))
(test-equal 1 (stream-car stream))
(test-equal '() (stream-car (stream-cdr stream)))
(test-equal #(null #t #f) (stream-car (stream-cdr (stream-cdr stream))))
(test-equal 'truncated (stream-car (stream-cdr (stream-cdr (stream-cdr stream)))))
(test-assert (stream-null? (stream-cdr (stream-cdr (stream-cdr (stream-cdr stream))))))

(test-assert (stream-null? (json-seq-string->scm "\x1enull\x1enull\x1enull" #:handle-truncate 'skip)))

(test-equal "\x1e" (stream-car (json-seq-string->scm "\x1e\"\\u001e\"\n")))

(let ((fail-count (test-runner-fail-count (test-runner-current))))
  (test-end "test-parser")
  (exit (zero? fail-count)))

;;; (tests test-parser) ends here
