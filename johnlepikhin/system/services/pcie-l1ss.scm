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

(define-module (johnlepikhin system services pcie-l1ss)
  #:use-module (guix gexp)
  #:use-module (gnu packages linux)
  #:export (pcie-l1ss-sleep-hook))

;; elogind system-sleep hook that lets PCIe links enter the L1.2 substate
;; during s2idle.  Without it the link of an NVMe drive can keep the SoC out
;; of S0ix (seen on an X1 Carbon Gen 12 with an ADATA LEGEND 850): only the
;; "powersupersave" ASPM policy allows L1 substates, "powersave" silently
;; masks them.  For hosts running TLP, which owns the policy while awake.
(define pcie-l1ss-sleep-hook
  (program-file "pcie-l1ss-sleep-hook"
    #~(begin
        (use-modules (ice-9 ftw))

        (define devices "/sys/bus/pci/devices")

        (define (write-value file value)
          ;; Failing to save power must not get in the way of the sleep.
          (catch 'system-error
            (lambda ()
              (call-with-output-file file
                (lambda (port) (display value port))))
            (lambda args
              (format (current-error-port) "pcie-l1ss: ~a: ~a~%"
                      file (strerror (system-error-errno args))))))

        (define (forbid-aspm-substates)
          ;; Keep the substates to PCI-PM, that is to devices suspended to
          ;; D3hot, so that links in use around the sleep never enter them.
          ;; The ban is not lifted on resume: the policies TLP sets there do
          ;; not allow substates anyway.
          (for-each
           (lambda (device)
             (for-each
              (lambda (state)
                (let ((file (string-append devices "/" device
                                           "/link/" state)))
                  (when (file-exists? file)
                    (write-value file "0"))))
              '("l1_1_aspm" "l1_2_aspm")))
           (scandir devices
                    (lambda (name) (not (string-prefix? "." name))))))

        (cond
         ((string=? (cadr (command-line)) "pre")
          (forbid-aspm-substates)
          (write-value "/sys/module/pcie_aspm/parameters/policy"
                       "powersupersave"))
         ((string=? (cadr (command-line)) "post")
          ;; Let TLP choose the policy instead of restoring the old one: the
          ;; charger may have been plugged or unplugged during the sleep.
          ;; "tlp auto" would do nothing if the power source is the same.
          (system* #$(file-append tlp "/sbin/tlp") "start"))))))
