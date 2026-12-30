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

;;; Scanner sharing over eSCL (AirScan).
;;;
;;; airsaned re-exports the scanners SANE finds on this host: it announces
;;; them over mDNS and serves the eSCL protocol, which Windows, macOS, iOS,
;;; Android (Mopria Scan) and the `airscan' SANE backend speak without a
;;; vendor driver.  It also has a web page to scan from a browser.
;;;
;;; The host must also run `sane-service-type' with the same backends: it
;;; provides their udev rules and the "scanner" group.  It does not reach a
;;; daemon, though, since it sets the SANE search paths for login sessions
;;; only; hence the `backends' field here.

(define-module (johnlepikhin system services airsane)
  #:use-module (gnu packages admin)                ; shadow
  #:use-module (gnu packages scanner)
  #:use-module (gnu services)
  #:use-module (gnu services shepherd)
  #:use-module (gnu system shadow)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (guix records)
  #:use-module (guix search-paths)
  #:use-module (ice-9 match)
  #:use-module (johnlepikhin packages airsane)
  #:use-module (srfi srfi-1)
  #:export (airsane-configuration
            airsane-configuration?
            airsane-service-type))

(define-record-type* <airsane-configuration>
  airsane-configuration
  make-airsane-configuration
  airsane-configuration?
  (package              airsane-configuration-package
                        (default airsane))
  ;; Package of the SANE library airsaned is linked against; it tells where
  ;; the library looks for backends.
  (sane                 airsane-configuration-sane
                        (default sane))
  ;; Packages with the SANE backends to load, as in `sane-configuration'.
  (backends             airsane-configuration-backends
                        (default (list sane-backends)))
  (user                 airsane-configuration-user
                        (default "airsane"))
  (group                airsane-configuration-group
                        (default "airsane"))
  ;; Groups owning the scanner device nodes; "lp" for multifunction
  ;; devices, which udev hands over to the printing group.
  (supplementary-groups airsane-configuration-supplementary-groups
                        (default '("scanner" "lp")))
  (listen-port          airsane-configuration-listen-port
                        (default 8090))
  ;; Name of the only network interface to listen on, or #f for all.
  (interface            airsane-configuration-interface
                        (default #f))
  (web-interface?       airsane-configuration-web-interface?
                        (default #t))
  (mdns-announce?       airsane-configuration-mdns-announce?
                        (default #t))
  ;; Search for scanners again when a USB device comes or goes.
  (hotplug?             airsane-configuration-hotplug?
                        (default #t))
  ;; Do not re-export scanners SANE itself reaches over the network.
  (local-scanners-only? airsane-configuration-local-scanners-only?
                        (default #t))
  ;; Options for all scanners: an alist of option name and value, both
  ;; strings.  See the "Options file" section of the AirSane README.
  (options              airsane-configuration-options
                        (default '(("gray-gamma" . "0.555555")
                                   ("color-gamma" . "0.555555"))))
  ;; Options for particular scanners: a list of (REGEXP . ALIST), where
  ;; REGEXP matches the SANE device name.
  (device-options       airsane-configuration-device-options
                        (default '()))
  ;; Regexps of SANE device names to hide.  The defaults keep airsaned from
  ;; re-exporting eSCL scanners, its own ones included.
  (ignore-list          airsane-configuration-ignore-list
                        (default '("escl:.*" "airscan:.*")))
  ;; Lines of the access file, matched top to bottom; an empty list lets
  ;; everyone in.
  (access-rules         airsane-configuration-access-rules
                        (default '("allow local on *")))
  ;; Log scanner discovery and jobs, not only HTTP requests.
  (debug?               airsane-configuration-debug?
                        (default #f))
  (log-file             airsane-configuration-log-file
                        (default "/var/log/airsane.log")))

(define (lines->file name lines)
  (plain-file name (string-join lines "\n" 'suffix)))

(define (airsane-options-file config)
  (define (serialize-options options)
    (map (match-lambda
           ((name . value) (string-append name " " value)))
         options))

  (match-record config <airsane-configuration>
    (package options device-options)
    (mixed-text-file
     "airsane-options.conf"
     "icon " package "/share/airsane/Gnome-scanner.png\n"
     (string-join
      (append (serialize-options options)
              (append-map (match-lambda
                            ((regexp . options)
                             (cons (string-append "device " regexp)
                                   (serialize-options options))))
                          device-options))
      "\n" 'suffix))))

(define (airsane-search-paths config)
  "Return the environment variables pointing the SANE library at the
backends of CONFIG, as a list of \"NAME=VALUE\" gexps."
  (match-record config <airsane-configuration> (sane backends)
    (let ((union (directory-union "airsane-sane-backends" backends)))
      (map (match-lambda
             (($ <search-path-specification> variable (directory))
              #~(string-append #$variable "=" #$union "/" #$directory)))
           (package-native-search-paths sane)))))

(define (airsane-accounts config)
  (match-record config <airsane-configuration>
    (user group supplementary-groups)
    (list (user-group (name group) (system? #t))
          (user-account
           (name user)
           (group group)
           (supplementary-groups supplementary-groups)
           (system? #t)
           (comment "AirSane scanner server")
           (home-directory "/var/empty")
           (shell (file-append shadow "/sbin/nologin"))))))

(define (airsane-shepherd-service config)
  (define (boolean-option name value)
    (string-append "--" name "=" (if value "true" "false")))

  (match-record config <airsane-configuration>
    (package user group supplementary-groups listen-port interface
             web-interface? mdns-announce? hotplug? local-scanners-only?
             ignore-list access-rules debug? log-file)
    (list (shepherd-service
           (provision '(airsane))
           (requirement '(user-processes networking udev dbus-system
                          avahi-daemon))
           (documentation "Share SANE scanners over eSCL (AirScan).")
           (start #~(make-forkexec-constructor
                     (list #$(file-append package "/bin/airsaned")
                           #$(string-append "--listen-port="
                                            (number->string listen-port))
                           #$@(if interface
                                  (list (string-append "--interface="
                                                       interface))
                                  '())
                           #$(boolean-option "web-interface" web-interface?)
                           #$(boolean-option "mdns-announce" mdns-announce?)
                           #$(boolean-option "hotplug" hotplug?)
                           #$(boolean-option "local-scanners-only"
                                             local-scanners-only?)
                           "--access-log=-"
                           #$(boolean-option "debug" debug?)
                           (string-append "--options-file="
                                          #$(airsane-options-file config))
                           (string-append "--ignore-list="
                                          #$(lines->file "airsane-ignore.conf"
                                                         ignore-list))
                           (string-append "--access-file="
                                          #$(lines->file "airsane-access.conf"
                                                         access-rules)))
                     #:user #$user
                     #:group #$group
                     #:supplementary-groups '#$supplementary-groups
                     #:environment-variables
                     (append (list #$@(airsane-search-paths config))
                             (default-environment-variables))
                     #:log-file #$log-file))
           (stop #~(make-kill-destructor))))))

(define airsane-service-type
  (service-type
   (name 'airsane)
   (extensions
    (list (service-extension account-service-type airsane-accounts)
          (service-extension shepherd-root-service-type
                             airsane-shepherd-service)))
   (default-value (airsane-configuration))
   (description
    "Run @command{airsaned}, which shares the SANE scanners of this host
over the eSCL (AirScan) protocol and through a web page.  Requires
@code{sane-service-type} with the same backends.")))
