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

(define-module (johnlepikhin packages pantum)
  #:use-module (guix packages)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix utils)
  #:use-module (guix build-system copy)
  #:use-module (gnu packages bootstrap)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages cups)
  #:use-module (gnu packages elf)
  #:use-module (gnu packages gcc)
  #:use-module (gnu packages image)
  #:use-module (gnu packages libusb)
  #:use-module ((gnu packages base) #:select (glibc))
  #:use-module ((nonguix licenses) #:prefix license:))

;; The Pantum SANE backends are linked against the libjpeg v8 ABI
;; (libjpeg.so.8), while libjpeg-turbo in Guix provides the v6.2 one.
(define libjpeg-turbo-jpeg8
  (package
    (inherit libjpeg-turbo)
    (name "libjpeg-turbo-jpeg8")
    (arguments
     (substitute-keyword-arguments (package-arguments libjpeg-turbo)
       ((#:configure-flags flags #~'())
        #~(cons "-DWITH_JPEG8=1" #$flags))))))

;; Name of the colour management library as the GDI filters load it once
;; their hardcoded /opt path is replaced; see 'relocate-cms-library'.
(define %cms-library "libGDIPrintCMSLib-amd64.so")

(define-public pantum-driver
  (package
    (name "pantum-driver")
    (version "1.1.186")
    (source
     (origin
       (method url-fetch)
       ;; The vendor publishes the archive under a path with non-ASCII
       ;; directory names; keep it percent-encoded.
       (uri (string-append
             "https://drivers.pantum.in/userfiles/files/download/"
             "%E9%A9%B1%E5%8A%A8%E6%96%87%E4%BB%B6/4020/"
             "%E6%AC%A7%E6%B4%B2%E5%AD%90%E7%AB%99%E9%80%82%E9%85%8D"
             "%E8%8D%B7%E5%85%B0%E8%AF%AD20260520/"
             "Pantum%20Linux%20Driver%20V"
             (string-replace-substring version "." "_") ".zip"))
       (file-name (string-append "pantum-linux-driver-" version ".zip"))
       (sha256
        (base32 "0icah931f2j7jh2iy5djhh24zbb3gf1ddwwsshn68siw5vsc2a6f"))))
    (build-system copy-build-system)
    (arguments
     (list
      ;; The EULA forbids redistribution: build from the vendor archive only.
      #:substitutable? #f
      #:strip-binaries? #f
      #:modules '((guix build copy-build-system)
                  (guix build utils)
                  (ice-9 binary-ports)
                  (rnrs bytevectors))
      #:install-plan
      #~'(("usr/lib/cups/filter" "lib/cups/filter")
          ("usr/share/cups/model" "share/cups/model")
          ("usr/lib/x86_64-linux-gnu/sane" "lib/sane")
          ("etc/sane.d" "etc/sane.d")
          ("etc/udev/rules.d" "lib/udev/rules.d")
          ("opt/pantum/lib/CMSlib" "lib/pantum")
          ("license.txt" "share/doc/pantum-driver/"))
      #:phases
      #~(modify-phases %standard-phases
          (replace 'unpack
            (lambda* (#:key source #:allow-other-keys)
              (invoke "unzip" "-q" source)
              (invoke "ar" "x" (car (find-files "." "\\.deb$"))
                      "data.tar.xz")
              (invoke "tar" "xf" "data.tar.xz")
              (copy-file (car (find-files "." "^license\\.txt$"
                                          #:directories? #f))
                         "license.txt")))
          ;; The GDI filters dlopen the colour management library by an
          ;; absolute /opt/pantum path.  Replace it in place with the bare
          ;; file name, NUL-padded to the original length, so the library is
          ;; found through the RUNPATH set in 'patch-elf'.
          (add-before 'install 'relocate-cms-library
            (lambda _
              (let* ((old (string->utf8
                           (string-append "/opt/pantum/lib/CMSlib/"
                                          #$%cms-library)))
                     (new (make-bytevector (bytevector-length old) 0))
                     (len (bytevector-length old)))
                (bytevector-copy! (string->utf8 #$%cms-library) 0 new 0
                                  (string-length #$%cms-library))
                (define (matches? data offset)
                  (let loop ((i 0))
                    (or (= i len)
                        (and (= (bytevector-u8-ref data (+ offset i))
                                (bytevector-u8-ref old i))
                             (loop (+ i 1))))))
                (for-each
                 (lambda (file)
                   (let* ((data (call-with-input-file file get-bytevector-all
                                                      #:binary #t))
                          (end (- (bytevector-length data) len)))
                     (let loop ((offset 0) (patched? #f))
                       (cond
                        ((> offset end)
                         (when patched?
                           (make-file-writable file)
                           (call-with-output-file file
                             (lambda (port) (put-bytevector port data))
                             #:binary #t)))
                        ((matches? data offset)
                         (bytevector-copy! new 0 data offset len)
                         (loop (+ offset len) #t))
                        (else
                         (loop (+ offset 1) patched?))))))
                 (find-files "usr/lib/cups/filter")))))
          (add-after 'install 'install-filter-aliases
            ;; Some PPDs refer to these names, which the vendor installer
            ;; creates as links.
            (lambda _
              (with-directory-excursion
                  (string-append #$output "/lib/cups/filter")
                (for-each (lambda (alias)
                            (symlink "rastertoPantum" alias))
                          '("BM2400" "BP2400")))))
          (add-after 'install-filter-aliases 'patch-elf
            (lambda _
              (let* ((interpreter
                      (string-append #$(this-package-input "glibc")
                                     #$(glibc-dynamic-linker)))
                     (rpath
                      (string-join
                       (list (string-append #$output "/lib/pantum")
                             #$(file-append (this-package-input "cups")
                                            "/lib")
                             #$(file-append
                                (this-package-input "libjpeg-turbo-jpeg8")
                                "/lib")
                             #$(file-append (this-package-input "libusb")
                                            "/lib")
                             (string-append #$gcc:lib "/lib")
                             #$(file-append (this-package-input "glibc")
                                            "/lib"))
                       ":")))
                (for-each
                 (lambda (file)
                   (unless (symbolic-link? file)
                     (chmod file #o755)
                     (invoke "patchelf" "--set-interpreter" interpreter
                             "--set-rpath" rpath file)))
                 (find-files (string-append #$output "/lib/cups/filter")))
                (for-each
                 (lambda (file)
                   (unless (symbolic-link? file)
                     (make-file-writable file)
                     (invoke "patchelf" "--set-rpath" rpath file)))
                 (append
                  (find-files (string-append #$output "/lib/sane"))
                  (find-files (string-append #$output "/lib/pantum"))))))))))
    (native-inputs (list patchelf unzip))
    (inputs
     (list cups
           `(,gcc "lib")
           glibc
           libjpeg-turbo-jpeg8
           libusb))
    (supported-systems '("x86_64-linux"))
    (home-page "https://www.pantum.com")
    (synopsis "Proprietary CUPS filters and SANE backends for Pantum devices")
    (description
     "This package provides the vendor printer and scanner driver for Pantum
laser printers and multifunction devices: CUPS filters with their PPD files,
SANE backends for the scanner units, and the matching udev rules.

Add it to the @code{extensions} of @code{cups-configuration} for printing and
to the @code{backends} of @code{sane-configuration} for scanning.  The filters
of the host-based (GDI) models are fully relocated; those of the PostScript
and PCL models call other programs by absolute @file{/usr} and @file{/opt}
paths and are not expected to work.  The vendor fork of @command{ipp-usb} and
the @command{ptqpdf} helper are not installed.")
    (license (license:nonfree
              "file://share/doc/pantum-driver/license.txt"))))
