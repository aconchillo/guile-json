;;; (tests public-types) --- Guile JSON implementation.

;; Copyright (C) 2026 Aleix Conchillo Flaque <aconchillo@gmail.com>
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

;; JSON types defined with define-json-type-public, used by test-record.scm
;; to check that everything is exported. Nothing is listed in #:export.

;;; Code:

(define-module (tests public-types)
  #:use-module (json))

(define-json-type-public <public-account>
  (id)
  (username "user_name")
  (link "link" <public-link>)
  (links "links" #(<public-link>)))

(define-json-type-public <public-link>
  (url))

;; Not exported.
(define-json-type <private-account>
  (id))

;;; (tests public-types) ends here
