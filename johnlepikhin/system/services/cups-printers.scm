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

;;; Declarative CUPS print queues.
;;;
;;; `cups-service-type' configures the server only; the queues live in
;;; /etc/cups/printers.conf, which cupsd itself rewrites.  This service
;;; creates or updates the declared queues with lpadmin each time it starts.
;;; Queues that are no longer declared are left alone, as are those added by
;;; hand.

(define-module (johnlepikhin system services cups-printers)
  #:use-module (gnu packages cups)
  #:use-module (gnu services)
  #:use-module (gnu services shepherd)
  #:use-module (guix gexp)
  #:use-module (guix records)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:export (cups-printer
            cups-printer?
            cups-printers-configuration
            cups-printers-configuration?
            cups-printers-service-type))

(define-record-type* <cups-printer>
  cups-printer
  make-cups-printer
  cups-printer?
  ;; Queue name: no spaces, "/" or "#".
  (name         cups-printer-name)
  ;; Device URI, as printed by `lpinfo -v'.
  (device-uri   cups-printer-device-uri)
  ;; Driver, as printed by `lpinfo -m': a PPD of one of the cups
  ;; `extensions', or "everywhere" for a driverless IPP printer.
  (model        cups-printer-model)
  (description  cups-printer-description
                (default #f))
  (location     cups-printer-location
                (default #f))
  (shared?      cups-printer-shared?
                (default #t))
  ;; Make this the default destination of the server.
  (default?     cups-printer-default?
                (default #f))
  ;; Queue options: an alist of name and value strings, such as
  ;; ("PageSize" . "A4").
  (options      cups-printer-options
                (default '())))

(define-record-type* <cups-printers-configuration>
  cups-printers-configuration
  make-cups-printers-configuration
  cups-printers-configuration?
  (cups      cups-printers-configuration-cups
             (default cups))
  (printers  cups-printers-configuration-printers
             (default '())))

(define (cups-printer-arguments printer)
  "Return the lpadmin arguments that define PRINTER."
  (match-record printer <cups-printer>
    (name device-uri model description location shared? options)
    `("-p" ,name "-E" "-v" ,device-uri "-m" ,model
      ,@(if description (list "-D" description) '())
      ,@(if location (list "-L" location) '())
      "-o" ,(string-append "printer-is-shared="
                           (if shared? "true" "false"))
      ,@(append-map (match-lambda
                      ((name . value)
                       (list "-o" (string-append name "=" value))))
                    options))))

(define (cups-printers-program config)
  (match-record config <cups-printers-configuration> (cups printers)
    (program-file
     "cups-setup-printers"
     #~(begin
         (use-modules (ice-9 popen)
                      (ice-9 rdelim))

         (define lpadmin #$(file-append cups "/sbin/lpadmin"))
         (define lpstat #$(file-append cups "/bin/lpstat"))

         ;; `lpstat -r' exits with 0 whatever the answer is.
         (define (scheduler-running?)
           (let* ((pipe (open-pipe* OPEN_READ lpstat "-r"))
                  (line (read-line pipe)))
             (close-pipe pipe)
             (and (string? line)
                  (string=? line "scheduler is running"))))

         ;; cupsd is started in the foreground and reports no readiness:
         ;; wait until its scheduler answers.
         (setenv "LC_ALL" "C")
         (let loop ((attempts 30))
           (unless (scheduler-running?)
             (when (zero? attempts)
               (format (current-error-port) "cupsd does not answer~%")
               (exit 1))
             (sleep 1)
             (loop (- attempts 1))))
         (for-each (lambda (arguments)
                     (unless (zero? (apply system* lpadmin arguments))
                       (exit 1)))
                   '#$(append
                       (map cups-printer-arguments printers)
                       (filter-map (lambda (printer)
                                     (and (cups-printer-default? printer)
                                          (list "-d"
                                                (cups-printer-name printer))))
                                   printers)))))))

(define (cups-printers-shepherd-service config)
  (list (shepherd-service
         (provision '(cups-printers))
         (requirement '(cups))
         (one-shot? #t)
         (documentation "Create the declared CUPS print queues.")
         (start #~(lambda _
                    (zero? (system* #$(cups-printers-program config))))))))

(define cups-printers-service-type
  (service-type
   (name 'cups-printers)
   (extensions
    (list (service-extension shepherd-root-service-type
                             cups-printers-shepherd-service)))
   (compose concatenate)
   (extend (lambda (config printers)
             (cups-printers-configuration
              (inherit config)
              (printers (append (cups-printers-configuration-printers config)
                                printers)))))
   (default-value (cups-printers-configuration))
   (description
    "Create or update print queues of the CUPS server from a declaration.
Requires @code{cups-service-type}.")))
