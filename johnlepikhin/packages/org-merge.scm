;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2026 Evgenii Lepikhin <johnlepikhin@gmail.com>
;;;
;;; This file is not part of GNU Guix.
;;;
;;; GNU Guix is free software; you can redistribute it and/or modify it
;;; under the terms of the GNU General Public License as published by
;;; the Free Software Foundation; either version 3 of the License, or (at
;;; your option) any later version.
;;;
;;; GNU Guix is distributed in the hope that it will be useful, but
;;; WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with GNU Guix.  If not, see <http://www.gnu.org/licenses/>.

(define-module (johnlepikhin packages org-merge)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (gnu packages version-control)
  #:use-module (guix build-system cargo)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix packages))

(define-public org-merge
  ;; No release has been tagged yet.
  (let ((commit "34f2e10ae40f896b80fd9b843b4797c5eb2734ec")
        (revision "0"))
    (package
      (name "org-merge")
      (version (git-version "0.1.0" revision commit))
      (source (origin
                (method git-fetch)
                (uri (git-reference
                      (url "https://github.com/johnlepikhin/org-merge")
                      (commit commit)))
                (file-name (git-file-name name version))
                (sha256
                 (base32
                  "1n76w27jhx46npz0kp2rqz49vazda33qpw27dn59vaax3hrvl75v"))))
      (build-system cargo-build-system)
      (arguments
       (list #:install-source? #f))
      ;; The test suite runs real merges and rebases through git.
      (native-inputs (list git-minimal))
      (home-page "https://github.com/johnlepikhin/org-merge")
      (synopsis "Git merge driver that merges Org mode files entry by entry")
      (description "org-merge is a git merge driver for Org mode files.  It
merges entry by entry instead of line by line: changes to different entries,
or to different fields of one entry (TODO state, priority, tags, properties,
planning timestamps, @code{LOGBOOK} lines, body text), are combined.  It never
leaves conflict markers; where both sides changed the same text it keeps both
versions of the entry and tags the second one @code{SYNC_CONFLICT}, so the
result is always a valid Org file and an automatic sync can carry on.  To use
it, set @code{merge.org.driver} to @code{org-merge %O %A %B %P} in the git
configuration and assign @code{merge=org} to @file{*.org} in
@file{.gitattributes}.")
      (license license:gpl3+))))
