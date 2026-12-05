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

;; Originally based on
;; https://git.sr.ht/~krevedkokun/dotfiles/tree/master/item/channel/home/services/pipewire.scm

(define-module (johnlepikhin home pipewire)
  #:use-module (guix gexp)
  #:use-module (guix records)
  #:use-module (ice-9 match)

  #:use-module (gnu packages pulseaudio)
  #:use-module (johnlepikhin packages pipewire)

  #:use-module (gnu home services)
  #:use-module (gnu home services shepherd)

  #:export (wireplumber-node-rule
            wireplumber-node-rule?
            wireplumber-node-rule-matches
            wireplumber-node-rule-properties

            home-pipewire-configuration
            home-pipewire-configuration?
            home-pipewire-configuration-alsa-node-rules))

;; One entry of WirePlumber's "monitor.alsa.rules".  MATCHES is a list of
;; alists; the rule fires when every property of at least one alist matches
;; (a value starting with "~" is a regular expression).  PROPERTIES is an alist of
;; node properties to set.  All firing rules are applied in order, so a later
;; rule overrides an earlier one.
(define-record-type* <wireplumber-node-rule>
  wireplumber-node-rule make-wireplumber-node-rule
  wireplumber-node-rule?
  (matches wireplumber-node-rule-matches)
  (properties wireplumber-node-rule-properties))

(define-record-type* <home-pipewire-configuration>
  home-pipewire-configuration make-home-pipewire-configuration
  home-pipewire-configuration?
  ;; Rules for ALSA nodes, e.g. to pin "priority.session" of a microphone
  ;; and thereby the order in which default devices are chosen.
  (alsa-node-rules home-pipewire-configuration-alsa-node-rules
                   (default '())))

(define (serialize-spa-json-value value)
  (match value
    ((? string?) (format #f "~s" value))
    ((? integer?) (number->string value))
    (#t "true")
    (#f "false")))

(define (serialize-spa-json-object alist)
  (string-append
   "{ "
   (string-join
    (map (match-lambda
           ((key . value)
            (format #f "~s: ~a" key (serialize-spa-json-value value))))
         alist)
    ", ")
   " }"))

(define (serialize-wireplumber-node-rule rule)
  (format #f "  {
    \"matches\": [ ~a ],
    \"actions\": { \"update-props\": ~a }
  }"
          (string-join (map serialize-spa-json-object
                            (wireplumber-node-rule-matches rule))
                       ", ")
          (serialize-spa-json-object
           (wireplumber-node-rule-properties rule))))

(define (serialize-wireplumber-node-rules section rules)
  (format #f "~s: [\n~a\n]\n"
          section
          (string-join (map serialize-wireplumber-node-rule rules) ",\n")))

(define (home-pipewire-files-service config)
  `(,@(match (home-pipewire-configuration-alsa-node-rules config)
        (() '())
        (rules
         `(("wireplumber/wireplumber.conf.d/50-alsa-node-rules.conf"
            ,(plain-file
              "wireplumber-alsa-node-rules.conf"
              (serialize-wireplumber-node-rules "monitor.alsa.rules"
                                                rules))))))
    ("alsa/asoundrc"
     ,(mixed-text-file
       "asoundrc"
       #~(string-append
          "<"
          #$(file-append
             pipewire/sco-fix
             "/share/alsa/alsa.conf.d/50-pipewire.conf")
          ">\n<"
          #$(file-append
             pipewire/sco-fix
             "/share/alsa/alsa.conf.d/99-pipewire-default.conf")
          ">\n"
          "
pcm_type.pipewire {
  lib " #$(file-append
           pipewire/sco-fix
           "/lib/alsa-lib/libasound_module_pcm_pipewire.so") "
}

ctl_type.pipewire {
  lib " #$(file-append
           pipewire/sco-fix
           "/lib/alsa-lib/libasound_module_ctl_pipewire.so") "
}
")))))

(define (home-pipewire-shepherd-service _)
  (list
   (shepherd-service
    (requirement '(dbus))
    (provision '(pipewire))
    (stop  #~(make-kill-destructor))
    (start #~(make-forkexec-constructor
              (list #$(file-append pipewire/sco-fix "/bin/pipewire")))))
   (shepherd-service
    (requirement '(pipewire))
    (provision '(wireplumber))
    (stop  #~(make-kill-destructor))
    (start #~(make-forkexec-constructor
              (list #$(file-append wireplumber/sco-fix "/bin/wireplumber")))))
   #;
   (shepherd-service
    (requirement '(pipewire))
    (provision '(pipewire-media-session))
    (stop  #~(make-kill-destructor))
    (start #~(make-forkexec-constructor
              (list
               #$(file-append
                  pipewire-media-session
                  "/bin/pipewire-media-session")
               "-c"
               #$(file-append
                  pipewire-media-session
                  "/share/pipewire/media-session.d/media-session.conf")))))
   (shepherd-service
    (requirement '(pipewire))
    (provision '(pipewire-pulse))
    (stop  #~(make-kill-destructor))
    (start #~(make-forkexec-constructor
              (list #$(file-append pipewire/sco-fix "/bin/pipewire-pulse")))))))

(define-public home-pipewire-service-type
  (service-type
   (name 'home-pipewire)
   (extensions
    (list (service-extension
           home-xdg-configuration-files-service-type
           home-pipewire-files-service)
          (service-extension
           home-shepherd-service-type
           home-pipewire-shepherd-service)
          (service-extension
           home-profile-service-type
           (const (list pipewire/sco-fix pulseaudio)))))
   (default-value (home-pipewire-configuration))
   (description "Run PipeWire, WirePlumber and the PulseAudio compatibility
server, with optional WirePlumber rules for ALSA nodes.")))
