#lang racket/base
(require racket/list
         racket/set
         pkg/private/collects
         pkg/private/get-info
         pkg/private/lock
         pkg/private/pkg-db)

(with-pkg-lock/read-only (define db (read-pkg-db))
                         (define dependencies (package-dependencies (make-metadata-namespace) db #f))
                         (define visited (mutable-set))
                         (define packages (mutable-set))
                         ;; make install mutates the user scope; system packages are already set up.
                         (define (visit package)
                           (unless (set-member? visited package)
                             (set-add! visited package)
                             (when (eq? 'user (find-pkg-installation-scope package))
                               (set-add! packages package))
                             (when (pkg-directory* package #:db db)
                               (for ([dependency (in-list (dependencies package))])
                                 (visit dependency)))))
                         (visit "herbie")
                         (for ([package (in-list (sort (set->list packages) string<?))])
                           (display package)
                           (display " ")))
(newline)
