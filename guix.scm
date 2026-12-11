;;; SPDX-License-Identifier: MIT
;;; Copyright (C) 2026 Erik P Almaraz

;;; Development build from this checkout.  The package itself is defined in
;;; guix/yogi/packages.scm; this file swaps in the local source.
;;;
;;;   guix build -L guix -f guix.scm
;;;   guix shell -L guix -D -f guix.scm

(use-modules (yogi packages)
             (guix git)
             (guix packages)
             (guix utils))

(package
  (inherit yogi)
  (version (string-append (package-version yogi) "-dev"))
  (source (local-file "." "yogi-checkout"
                      #:recursive? #t
                      #:select? (git-predicate
                                 (current-source-directory)))))
