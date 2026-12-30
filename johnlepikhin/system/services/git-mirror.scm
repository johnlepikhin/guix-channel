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

;;; Local mirrors of Git repositories.
;;;
;;; Keeps bare copies of remote repositories up to date, for the times
;;; their hosting is down: a Guix channel can then be pointed at this host
;;; instead.  Each mirror lists several upstreams and takes the first that
;;; answers.  Branches only ever move forward, so an upstream that has
;;; fallen behind cannot rewind a mirror, and neither can a rewritten one.
;;;
;;; The service only fetches.  To publish the mirrors, run
;;; `git-daemon-service-type' with the same directory as its `base-path';
;;; the mirrors belong to its "git-daemon" user, since Git refuses to serve
;;; a repository owned by somebody else.

(define-module (johnlepikhin system services git-mirror)
  #:use-module (gnu packages version-control)
  #:use-module (gnu services)
  #:use-module (gnu services mcron)
  #:use-module (guix gexp)
  #:use-module (guix records)
  #:use-module (johnlepikhin system services utils)
  #:export (git-mirror
            git-mirror?
            git-mirror-configuration
            git-mirror-configuration?
            git-mirror-service-type))

(define-record-type* <git-mirror>
  git-mirror
  make-git-mirror
  git-mirror?
  ;; The mirror is kept in NAME.git under the directory of the service.
  (name       git-mirror-name)
  ;; URLs of the same repository, in order of preference.
  (upstreams  git-mirror-upstreams)
  ;; Branches to mirror.  A Guix channel needs "master" and, to
  ;; authenticate its commits, "keyring".
  (branches   git-mirror-branches
              (default '("master" "keyring"))))

(define-record-type* <git-mirror-configuration>
  git-mirror-configuration
  make-git-mirror-configuration
  git-mirror-configuration?
  (git        git-mirror-configuration-git
              (default git-minimal))
  (directory  git-mirror-configuration-directory
              (default "/srv/git"))
  ;; Created by git-daemon-service-type.
  (user       git-mirror-configuration-user
              (default "git-daemon"))
  (group      git-mirror-configuration-group
              (default "git-daemon"))
  ;; mcron schedule of the fetch.
  (schedule   git-mirror-configuration-schedule
              (default "17 * * * *"))
  (mirrors    git-mirror-configuration-mirrors
              (default '())))

(define (git-mirror-program config)
  (match-record config <git-mirror-configuration> (git directory mirrors)
    (program-file
     "git-mirror-sync"
     #~(begin
         (use-modules (ice-9 match)
                      (srfi srfi-1))

         (define git #$(file-append git "/bin/git"))

         (define (log message . arguments)
           (apply format #t (string-append message "~%") arguments)
           (force-output))

         (define (fetch repository upstream branches)
           ;; No "+" in the refspecs: fast-forward only.  Give up on a
           ;; stalled transfer instead of holding the lock forever.
           (zero? (apply system* git "-C" repository
                         "-c" "http.lowSpeedLimit=1000"
                         "-c" "http.lowSpeedTime=120"
                         "fetch" "--quiet" "--no-tags" upstream
                         (map (lambda (branch)
                                (string-append "refs/heads/" branch
                                               ":refs/heads/" branch))
                              branches))))

         (define (sync name upstreams branches)
           (let ((repository (string-append #$directory "/" name ".git")))
             (unless (file-exists? repository)
               (system* git "init" "--quiet" "--bare"
                        "--initial-branch=master" repository))
             (or (any (lambda (upstream)
                        (log "~a: fetching from ~a" name upstream)
                        (or (fetch repository upstream branches)
                            (begin
                              (log "~a: ~a failed" name upstream)
                              #f)))
                      upstreams)
                 (begin
                   (log "~a: no upstream could be fetched" name)
                   #f))))

         (let ((certificates "/etc/ssl/certs/ca-certificates.crt"))
           (when (file-exists? certificates)
             (setenv "GIT_SSL_CAINFO" certificates)))

         ;; The first fetch of a large repository outlasts the schedule.
         (let ((lock (open-file (string-append #$directory "/.sync.lock")
                                "w")))
           (unless (false-if-exception
                    (begin (flock lock (logior LOCK_EX LOCK_NB)) #t))
             (log "another run is in progress")
             (exit 0)))

         ;; Try every mirror even if one fails.
         (exit (every identity
                      (map (match-lambda
                             ((name upstreams branches)
                              (sync name upstreams branches)))
                           '#$(map (lambda (mirror)
                                     (list (git-mirror-name mirror)
                                           (git-mirror-upstreams mirror)
                                           (git-mirror-branches mirror)))
                                   mirrors))))))))

(define (git-mirror-mcron-jobs config)
  (match-record config <git-mirror-configuration> (user schedule)
    (list #~(job #$schedule #$(git-mirror-program config)
                 #:user #$user))))

(define (git-mirror-activation config)
  (match-record config <git-mirror-configuration> (directory user group)
    #~(begin
        #$(data-directory-activation directory user group)
        ;; git-daemon drops privileges before it enters the directory.
        (chmod #$directory #o755))))

(define git-mirror-service-type
  (service-type
   (name 'git-mirror)
   (extensions
    (list (service-extension mcron-service-type git-mirror-mcron-jobs)
          (service-extension activation-service-type
                             git-mirror-activation)))
   (default-value (git-mirror-configuration))
   (description
    "Keep bare mirrors of remote Git repositories, fetching each from the
first of its upstreams that answers.  Publish them with
@code{git-daemon-service-type}, which also provides the user.")))
