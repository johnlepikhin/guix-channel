;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2025, 2026 Evgenii Lepikhin <johnlepikhin@gmail.com>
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

(define-module (johnlepikhin system services thinkfan)
  #:use-module (guix records)
  #:use-module (guix gexp)
  #:use-module (gnu services)
  #:use-module (gnu services shepherd)
  #:use-module (gnu packages linux)
  #:export (thinkfan-service-type
            thinkfan-configuration
            thinkfan-sleep-hook))

(define-record-type* <thinkfan-configuration>
  thinkfan-configuration
  make-thinkfan-configuration
  thinkfan-configuration?
  (package              thinkfan-configuration-package
                        (default thinkfan))
  (config-file          thinkfan-configuration-config-file
                        (default #f))
  (update-interval      thinkfan-configuration-update-interval
                        (default 1)))

(define-public (thinkfan-shepherd-service config)
  "Create shepherd service for thinkfan.
Thinkfan is a fan control daemon for ThinkPad laptops that adjusts
fan speed based on temperature sensors."
  (let ((package (thinkfan-configuration-package config))
        (config-file (thinkfan-configuration-config-file config))
        (update-interval (thinkfan-configuration-update-interval config)))
    (list (shepherd-service
           (provision '(thinkfan))
           (requirement '(udev))
           (documentation "Fan control daemon for ThinkPad laptops")
           (start #~(make-forkexec-constructor
                     (list #$(file-append package "/sbin/thinkfan")
                           "-n"
                           "-c" #$config-file
                           "-s" #$(number->string update-interval))))
           (stop #~(make-kill-destructor))))))

(define %thinkfan-tpacpi-fan "/proc/acpi/ibm/fan")

;; elogind system-sleep hook; the host enabling thinkfan-service-type must
;; pass it to elogind, whose service type cannot be extended.
(define thinkfan-sleep-hook
  (program-file "thinkfan-sleep-hook"
    ;; The system profile holds the herd matching the running shepherd; the
    ;; `shepherd' package variable may be an older major version.
    #~(let ((herd "/run/current-system/profile/bin/herd")
            (set-fan-level
             (lambda (level)
               (call-with-output-file #$%thinkfan-tpacpi-fan
                 (lambda (port)
                   (display (string-append "level " level) port))))))
        (cond
         ((string=? (cadr (command-line)) "pre")
          (system* herd "stop" "thinkfan")
          ;; Turn the fan off explicitly.  In "auto" the EC starts the fan
          ;; at a lower temperature than thinkfan does and, with the lid
          ;; closed, keeps it spinning in s2idle even after the CPU has
          ;; cooled down (seen on an X1 Carbon Gen 12).  Level 0 survives
          ;; the sleep.  Do it after the stop, since thinkfan restores the
          ;; level it read at startup on exit, and even if the stop failed.
          (set-fan-level "0"))
         ((string=? (cadr (command-line)) "post")
          ;; Never leave a running machine at level 0, should thinkfan fail
          ;; to start.
          (set-fan-level "auto")
          (system* herd "start" "thinkfan"))))))

(define-public thinkfan-service-type
  (service-type
   (name 'thinkfan)
   (description "Thinkfan service")
   ;; No activation extension on purpose: the daemon is started with
   ;; "-c <store path>", so a copy under /etc would never be read.  Keeping
   ;; the configuration in the store also makes it immutable and tied to the
   ;; system generation.
   (extensions
    (list
     (service-extension profile-service-type
                        (compose list thinkfan-configuration-package))
     (service-extension shepherd-root-service-type
                        thinkfan-shepherd-service)))))
