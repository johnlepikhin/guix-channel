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

(define-module (johnlepikhin packages airsane)
  #:use-module (guix packages)
  #:use-module (guix git-download)
  #:use-module (guix gexp)
  #:use-module (guix build-system cmake)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (gnu packages dns)
  #:use-module (gnu packages image)
  #:use-module (gnu packages libusb)
  #:use-module (gnu packages scanner))

(define-public airsane
  (package
    (name "airsane")
    (version "0.4.16")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/SimulPiscator/AirSane")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1axmcwvnx1rh4gzq6igjb6acqjcpi99c855xvgcaj6p88mbqzmqw"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:tests? #f                       ;no test suite
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'drop-build-timestamp
            (lambda _
              (substitute* "version.cmake"
                (("string\\(TIMESTAMP BUILD_TIME_STAMP UTC\\)")
                 "set(BUILD_TIME_STAMP \"N/A\")"))))
          ;; The upstream install rules write a systemd unit and
          ;; configuration files to absolute paths outside the prefix.
          (replace 'install
            (lambda _
              (install-file "airsaned" (string-append #$output "/bin"))
              (for-each
               (lambda (file)
                 (install-file (string-append "../source/etc/" file)
                               (string-append #$output "/share/airsane")))
               '("Gnome-scanner.png" "access.conf" "ignore.conf"
                 "options.conf")))))))
    (inputs (list avahi libjpeg-turbo libpng libusb sane))
    (home-page "https://github.com/SimulPiscator/AirSane")
    (synopsis "Publish SANE scanners to the network as eSCL (AirScan) devices")
    (description
     "AirSane is a SANE front end and eSCL server.  It announces the scanners
known to SANE over mDNS and serves them with the eSCL protocol, so that they
can be used without drivers from macOS, iOS, Windows, Android (Mopria Scan) and
from the @code{airscan} SANE backend.  It also provides a simple web interface
for scanning from a browser.")
    (license license:gpl3+)))
