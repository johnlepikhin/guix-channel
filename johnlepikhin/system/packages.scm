;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2023, 2026 Evgenii Lepikhin <johnlepikhin@gmail.com>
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

(define-module (johnlepikhin system packages)
  #:use-module (gnu system)
  #:use-module (gnu packages admin)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages certs)
  #:use-module (gnu packages disk)
  #:use-module (gnu packages file)
  #:use-module (gnu packages freedesktop)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages lsof)
  #:use-module (gnu packages networking)
  #:use-module (gnu packages rsync)
  #:use-module (gnu packages rust-apps)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages vim)
  #:use-module ((gnu packages virtualization) #:select (qemu-minimal))
  #:export (common-system-packages
            system-packages))

;; 'runc' moved from (gnu packages virtualization) to (gnu packages
;; containers), which leaves the channel unloadable on whichever side of
;; the move the running guix happens to be: importing the new location
;; breaks an older guix, importing the old one hits a deprecated alias.
;; Resolve it at run time so both work.  Drop once every guix in use has
;; the package in (gnu packages containers).
(define runc
  (or (false-if-exception
       (module-ref (resolve-interface '(gnu packages containers)) 'runc))
      (module-ref (resolve-interface '(gnu packages virtualization)) 'runc)))

(define common-system-packages
  (cons*
   net-tools
   tcpdump
   rsync
   bash-completion
   openssl
   efibootmgr
   vim
   file
   ripgrep
   lsof
   strace
   lm-sensors
   parted
   smartmontools
   nvme-cli
   iftop
   %base-packages))

(define system-packages
  (cons*
   network-manager-openvpn
   ;; mmcli; the daemon itself comes with network-manager-service-type.
   modem-manager
   bluez
   macchanger
   wireshark
   hostapd
   powertop
   tlp
   qemu-minimal
   runc
   ;; Scanning front end; the backends come with sane-service-type.
   simple-scan
   common-system-packages))
