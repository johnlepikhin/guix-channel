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

(define-module (johnlepikhin packages scrcpy)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (gnu packages android)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages libusb)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages sdl)
  #:use-module (gnu packages video)
  #:use-module (gnu packages xdisorg)
  #:use-module (guix build-system meson)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix packages))

;; The part that runs on the device.  Building it takes Gradle and the
;; proprietary Android SDK, so use upstream's release artifact.  The client
;; refuses to talk to a server of another version: update both together.
(define (scrcpy-server version)
  (origin
    (method url-fetch)
    (uri (string-append "https://github.com/Genymobile/scrcpy/releases/"
                        "download/v" version "/scrcpy-server-v" version))
    (sha256
     (base32 "0mkymqdcg1fyjvhp58gvk6lh2ljqc6jld7cyfpxaswjvcz5pgh14"))))

(define-public scrcpy
  (package
    (name "scrcpy")
    (version "5.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Genymobile/scrcpy")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0in49w1qvqzwlp5vc33zar0q2z3bm8fkl65g33l9c688q5kgfw55"))))
    (build-system meson-build-system)
    (arguments
     (list
      #:build-type "release"
      #:tests? #f                       ;only defined for debug builds
      #:configure-flags
      #~(list (string-append "-Dprebuilt_server="
                             #$(scrcpy-server version)))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'wrap-program
            (lambda _
              ;; Only a fallback: an adb already on PATH has to win, because
              ;; adb clients of different versions kill each other's server.
              (wrap-program (string-append #$output "/bin/scrcpy")
                `("PATH" ":" suffix
                  (,(string-append #$(this-package-input "adb")
                                   "/bin")))))))))
    (native-inputs (list pkg-config))
    (inputs
     (list adb
           bash-minimal                 ;for wrap-program
           ffmpeg
           libdrm
           libusb
           sdl3))
    (home-page "https://github.com/Genymobile/scrcpy")
    (synopsis "Display and control Android devices")
    (description
     "@command{scrcpy} mirrors the screen and audio of an Android device
connected over USB or TCP/IP, and lets the device be controlled with the
keyboard, mouse and gamepads of the computer.  It can also record the device,
expose its camera or screen as a V4L2 webcam, and synchronize the clipboard.
It requires neither root access nor an application installed on the device.")
    (license license:asl2.0)))
