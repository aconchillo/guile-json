
# guile-json

[![GNU Guile 2.2](https://github.com/aconchillo/guile-json/actions/workflows/guile2.2.yml/badge.svg)](https://github.com/aconchillo/guile-json/actions/workflows/guile2.2.yml)
[![GNU Guile 3.0](https://github.com/aconchillo/guile-json/actions/workflows/guile3.0.yml/badge.svg)](https://github.com/aconchillo/guile-json/actions/workflows/guile3.0.yml)
[![docs](https://img.shields.io/badge/docs-manual-blue)](https://aconchillo.github.io/guile-json/)

guile-json is a JSON module for [GNU Guile](https://www.gnu.org/software/guile/).

- Complies with the https://json.org specification.

- Converts JSON documents to native Scheme values and back.

- Maps JSON objects to records and GOOPS objects.

- Supports JSON Text Sequences (RFC 7464) and concatenated JSON documents.

- Allows JSON pretty printing.


# Documentation

Read the **[Guile-JSON manual](https://aconchillo.github.io/guile-json/)**
online. Once installed, it is also available with `info guile-json`.


# Installation

guile-json is available in many distributions. For example, with GNU Guix:

    $ guix install guile-json

Otherwise, download the latest [release
tarball](https://download.savannah.gnu.org/releases/guile-json/), untar it and
run:

    $ ./configure --prefix=<guile-prefix>
    $ make
    $ sudo make install

Where `<guile-prefix>` should preferably be the same as your system Guile
installation directory (e.g. /usr). If you are building from a Git checkout,
run `autoreconf -vif` first.

See the [manual](https://aconchillo.github.io/guile-json/Installation.html)
for more details.


# Quick example

```scheme
> (use-modules (json))

> (json-string->scm "{\"title\": \"The Little Schemer\", \"year\": 1974}")
(("title" . "The Little Schemer") ("year" . 1974))

> (scm->json '(("title" . "The Seasoned Schemer") ("available" . #t)))
{"title":"The Seasoned Schemer","available":true}

> (define-json-type <book> (title) (year))
> (book-year (json->book "{\"title\": \"The Little Schemer\", \"year\": 1974}"))
1974
```


# License

Copyright (C) 2013-2026 Aleix Conchillo Flaque <aconchillo@gmail.com>

guile-json is free software: you can redistribute it and/or modify it
under the terms of the GNU General Public License as published by the
Free Software Foundation; either version 3 of the License, or (at your
option) any later version.

guile-json is distributed in the hope that it will be useful, but
WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU
General Public License for more details.

You should have received a copy of the GNU General Public License
along with guile-json. If not, see https://www.gnu.org/licenses/.
