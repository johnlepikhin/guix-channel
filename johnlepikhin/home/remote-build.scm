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

;;; Module: (johnlepikhin home remote-build)
;;;
;;; `rb': build on a remote host what is edited locally.
;;;
;;;   rb cargo clippy -- -D warnings
;;;
;;; run from inside a configured project syncs the working tree to the host
;;; and runs the command there, in a long-lived Docker container of the
;;; project, with the output and exit code of the command.  Build caches
;;; (target/, node_modules/, ~/.gradle) stay warm on the host.
;;;
;;; Sync.  The files git would see -- tracked and untracked, without the
;;; ignored ones -- are copied with rsync; files that left that list since
;;; the previous sync are deleted on the host; ignored files there are
;;; never touched.  .git follows when its refs or index change.  The tree
;;; is mounted in the container at its local absolute path, so paths in
;;; compiler messages are the local ones.
;;;
;;; Container.  Built from an image or from a Dockerfile of the project, it
;;; runs as the host user with the host network, the project's $HOME and a
;;; /tmp shared by all projects (`make openapi-dump' in one project feeds
;;; `api:update' in another).  It is recreated when its configuration or
;;; image changes -- but never under a running command.  Setup commands
;;; run once per container; a failed setup is retried by the next command.
;;;
;;; Images.  Missing images are built or pulled by a job on the host that
;;; outlives rb.  rb waits for it at most $RB_IMAGE_WAIT seconds (default
;;; 120), then fails with 75, so that a git hook falls back to a local build
;;; instead of waiting on a slow registry; a later rb finds the image ready.
;;;
;;; Worktrees.  With `worktrees?', the project's git worktrees are copies of
;;; their own, found by their .git wherever they are: each has a tree, build
;;; caches, a .git, a lock and a container on the host, so that syncing one
;;; never changes what another builds.  Every copy, the main tree included,
;;; has a /tmp of its own: PIDs repeat between containers, and with them the
;;; names of temporary files.  $HOME (with the cargo registry), the image and
;;; the services are shared.  A new copy starts with the dependencies another
;;; one has compiled in its `seed-caches'.
;;;
;;; With `tmp-size', /tmp is in memory: private to the container, emptied when
;;; that is recreated or stops, and cleaned of old files as it fills up.
;;;
;;; Parallel commands.  With `jobserver?', cargo takes its jobs from one pool
;;; of `jobs' tokens for all containers of the host.  With `exclusive-sync?',
;;; a sync that would change files waits for the commands running in that
;;; copy; .git alone does not count, since `git status' touches it.
;;;
;;; Namespaces.  `namespaces?' lets the container's processes create user
;;; namespaces and mount inside them: Docker's own seccomp profile plus these
;;; system calls, and an unmasked /proc, without which the kernel refuses to
;;; mount a new one.  The commands stay unprivileged in the container.
;;;
;;; Commands without a terminal (pipes, editors, agents) get a heartbeat:
;;; when rb or the connection goes away, the remote command is killed
;;; instead of holding locks such as target/.cargo-lock.
;;;
;;; The host's login scripts must not leave a daemon holding the output of a
;;; non-interactive ssh session, as upstream's on-first-login does with the
;;; user's Shepherd (see (johnlepikhin home shepherd)): the first command of
;;; each new connection would never return.  rb gives that first command a
;;; deadline and fails instead of hanging.
;;;
;;; `rb -d' leaves the command running without rb, with its log on the host.
;;;
;;; Runbook:
;;;   rb status            container, setup, services, running commands
;;;   rb status --json     all copies: commands, disk usage; load of the host
;;;   rb attach / log ID   follow or print a command started with `rb -d'
;;;   rb gc [--days N]     show and delete copies of removed worktrees and
;;;                        build data unused for N days
;;;   rb ps / rb kill [ID] commands running in the container
;;;   rb sync --full       resync after an interrupted or confused sync
;;;   rb restart           recreate the container (kills running commands)
;;;   rb pull              fetch newer images of tags such as :latest
;;;   rb down [--purge]    remove containers and images [and host data]
;;;   ~/<remote-root>/<project>/rb-setup.log on the host: image builds and
;;;   setup output.
;;;
;;; Errors of rb itself exit with 75 and an "rb:" prefix, followed by
;;; "host unreachable:" or "setup error:" when one of these is the reason.
;;;
;;; rb labels its containers and built images "prune.keep": the nightly
;;; `docker system prune --all' of make-server-services spares them, so a
;;; container stopped by a reboot keeps its image.  rb removes images it
;;; built once a container no longer uses them.

(define-module (johnlepikhin home remote-build)
  #:use-module (gcrypt hash)
  #:use-module (gnu home services)
  #:use-module (gnu packages base)
  #:use-module ((gnu packages containers) #:select (docker))
  #:use-module (gnu packages guile)
  #:use-module (gnu packages rsync)
  #:use-module (gnu packages ssh)
  #:use-module (gnu packages version-control)
  #:use-module (gnu services)
  #:use-module (guix base16)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (guix records)
  #:use-module (ice-9 match)
  #:use-module (rnrs bytevectors)
  #:use-module (srfi srfi-1)
  #:export (remote-build-dockerfile
            remote-build-dockerfile?

            remote-build-service
            remote-build-service?

            remote-build-project
            remote-build-project?

            home-remote-build-configuration
            home-remote-build-configuration?
            home-remote-build-service-type))

;; Part of every configuration hash: bump it when the container layout set
;; up by rbh.sh changes, so that existing containers are recreated.
(define %rb-schema-version "2")


;;;
;;; Configuration.
;;;

(define (valid-name name)
  (unless (and (string? name)
               (not (string-null? name))
               (string-every (lambda (c)
                               (or (char-set-contains? char-set:digit c)
                                   (char-set-contains?
                                    (string->char-set "abcdefghijklmnopqrstuvwxyz-_.")
                                    c)))
                             name))
    (error "remote-build: invalid name, use [a-z0-9._-]:" name))
  name)

(define (absolute-path path)
  (unless (and (string? path) (string-prefix? "/" path))
    (error "remote-build: an absolute path is required:" path))
  path)

(define-record-type* <remote-build-dockerfile>
  remote-build-dockerfile make-remote-build-dockerfile
  remote-build-dockerfile?
  ;; Path of the Dockerfile inside the project.
  (file       remote-build-dockerfile-file)
  ;; Build context inside the project, or #f for an empty one: right for a
  ;; Dockerfile without COPY, and it spares sending a huge tree.
  (context    remote-build-dockerfile-context (default #f))
  ;; Alist of --build-arg values, e.g. '(("RUST_VER" . "1.92")).
  (build-args remote-build-dockerfile-build-args (default '())))

(define-record-type* <remote-build-service>
  remote-build-service make-remote-build-service
  remote-build-service?
  (name        remote-build-service-name (sanitize valid-name))
  (image       remote-build-service-image)                  ;string
  ;; List of (HOST-PORT CONTAINER-PORT) or (ADDRESS HOST-PORT
  ;; CONTAINER-PORT); the address defaults to 127.0.0.1.
  (ports       remote-build-service-ports (default '()))
  (environment remote-build-service-environment (default '())) ;alist
  ;; Arguments of the image's command, e.g. '("-c" "max_connections=200").
  (arguments   remote-build-service-arguments (default '()))
  ;; Further `docker run' options, e.g. '("--shm-size=2g").
  (options     remote-build-service-options (default '())))

(define-record-type* <remote-build-project>
  remote-build-project make-remote-build-project
  remote-build-project?
  (name        remote-build-project-name (sanitize valid-name))
  ;; Local working tree; the container sees it at the same path.
  (directory   remote-build-project-directory (sanitize absolute-path))
  ;; An image reference, preferably with a digest, or a
  ;; <remote-build-dockerfile>.
  (image       remote-build-project-image)
  ;; Shell commands run once per container: as root, then as the user.
  (root-setup  remote-build-project-root-setup (default #f))
  (setup       remote-build-project-setup (default #f))
  ;; Alist; "$HOME" in a value stands for the container's home.
  (environment remote-build-project-environment (default '()))
  ;; Alist of local files ("~/" allowed) to paths relative to the
  ;; container's home, copied on every sync.
  (files       remote-build-project-files (default '()))
  ;; Directories on the host mounted read-only at the same path, for
  ;; secrets placed there by hand.
  (secret-directories remote-build-project-secret-directories
                      (default '()))
  ;; Docker limits, e.g. "32g" and "24"; #f for none.
  (memory      remote-build-project-memory (default #f))
  (cpus        remote-build-project-cpus (default #f))
  (options     remote-build-project-options (default '()))
  (services    remote-build-project-services (default '()))
  ;; Default patterns for `rb fetch': relative to the project, or under
  ;; /tmp.  "*" also matches "/".
  (artifacts   remote-build-project-artifacts (default '()))
  ;; Whether git worktrees of the project are copies of their own.
  (worktrees?  remote-build-project-worktrees? (default #f))
  ;; Cargo target directories, such as "target", whose compiled dependencies
  ;; a new worktree gets from another copy.  Target directories that scripts
  ;; keep deeper inside, as in target/checks/NAME, are left out.
  (seed-caches remote-build-project-seed-caches (default '()))
  ;; Size of a /tmp in memory, e.g. "4g"; it counts towards `memory'.  #f for
  ;; a /tmp on disk.
  (tmp-size    remote-build-project-tmp-size (default #f))
  ;; Whether commands may create namespaces, as `unshare -rn' does.
  (namespaces? remote-build-project-namespaces? (default #f))
  ;; Whether cargo takes its jobs from the pool shared by all projects.
  (jobserver?  remote-build-project-jobserver? (default #f))
  ;; Whether a sync that changes files waits for running commands.
  (exclusive-sync? remote-build-project-exclusive-sync? (default #f))
  ;; Whether to report the times of the sync and of the command.
  (report-times? remote-build-project-report-times? (default #f))
  ;; Warn when all copies together take more GiB on the host; #f for never.
  (disk-limit  remote-build-project-disk-limit (default #f)))

(define-record-type* <home-remote-build-configuration>
  home-remote-build-configuration make-home-remote-build-configuration
  home-remote-build-configuration?
  ;; Host as ssh knows it: an alias of ~/.ssh/config or user@host.
  (host        home-remote-build-configuration-host)
  ;; Directory of the projects on the host, relative to its $HOME.
  (remote-root home-remote-build-configuration-remote-root
               (default "remote-build"))
  ;; Passed to every ssh, also for rsync; ControlPath comes from
  ;; ~/.ssh/config.
  (ssh-options home-remote-build-configuration-ssh-options
               (default '("-o" "ControlMaster=auto"
                          "-o" "ControlPersist=10m"
                          "-o" "ServerAliveInterval=15"
                          "-o" "ConnectTimeout=10")))
  ;; Cargo jobs at a time in all projects with `jobserver?' together.  Each
  ;; cargo may run one more.
  (jobs        home-remote-build-configuration-jobs (default 24))
  (projects    home-remote-build-configuration-projects (default '())))


;;;
;;; Project specification, read by rbh.sh on the host.
;;;

(define (shell-quote str)
  (string-append "'" (string-join (string-split str #\') "'\\''") "'"))

(define (bash-variable name value)
  (string-append name "=" (shell-quote value) "\n"))

(define (bash-array name items)
  (string-append name "=(" (string-join (map shell-quote items) " ") ")\n"))

(define (sha256-hex str)
  (bytevector->base16-string (sha256 (string->utf8 str))))

(define (alist->assignments alist)
  (map (match-lambda ((key . value) (string-append key "=" value))) alist))

(define (service-arguments service)
  "The `docker run' arguments of SERVICE before its image."
  (append
   (append-map (match-lambda
                 ((host-port container-port)
                  (list "-p" (format #f "127.0.0.1:~a:~a"
                                     host-port container-port)))
                 ((address host-port container-port)
                  (list "-p" (format #f "~a:~a:~a"
                                     address host-port container-port))))
               (remote-build-service-ports service))
   (append-map (lambda (assignment) (list "-e" assignment))
               (alist->assignments
                (remote-build-service-environment service)))
   (remote-build-service-options service)))

(define (service-specification index service)
  (let* ((prefix (format #f "SVC_~a_" index))
         (body (string-append
                (bash-variable (string-append prefix "IMAGE")
                               (remote-build-service-image service))
                (bash-array (string-append prefix "ARGS")
                            (service-arguments service))
                (bash-array (string-append prefix "CMD")
                            (remote-build-service-arguments service)))))
    (string-append body
                   (bash-variable (string-append prefix "HASH")
                                  (sha256-hex (string-append
                                               %rb-schema-version body))))))

(define (project-specification project jobs)
  "The project as bash assignments.  CONFIG_HASH covers what the container
is made of; services carry hashes of their own.  JOBS is the size of the
shared jobserver."
  (let* ((image (remote-build-project-image project))
         (dockerfile? (remote-build-dockerfile? image))
         (container
          (string-append
           (bash-variable "SCHEMA" %rb-schema-version)
           (bash-variable "SRC_PATH" (remote-build-project-directory project))
           (bash-variable "IMAGE" (if dockerfile? "" image))
           (bash-variable "DOCKERFILE"
                          (if dockerfile?
                              (remote-build-dockerfile-file image)
                              ""))
           (bash-variable "CONTEXT"
                          (or (and dockerfile?
                                   (remote-build-dockerfile-context image))
                              ""))
           (bash-array "BUILD_ARGS"
                       (if dockerfile?
                           (alist->assignments
                            (remote-build-dockerfile-build-args image))
                           '()))
           (bash-array "ENVIRONMENT"
                       (alist->assignments
                        (remote-build-project-environment project)))
           (bash-array "DOCKER_OPTIONS"
                       (append
                        (match (remote-build-project-memory project)
                          (#f '())
                          (memory (list (string-append "--memory=" memory)
                                        (string-append "--memory-swap="
                                                       memory))))
                        (match (remote-build-project-cpus project)
                          (#f '())
                          (cpus (list (string-append "--cpus=" cpus))))
                        (if (remote-build-project-namespaces? project)
                            '("--security-opt=systempaths=unconfined")
                            '())
                        (remote-build-project-options project)))
           (bash-variable "ROOT_SETUP"
                          (or (remote-build-project-root-setup project) ""))
           (bash-variable "SETUP"
                          (or (remote-build-project-setup project) ""))
           (bash-array "SECRET_DIRECTORIES"
                       (map absolute-path
                            (remote-build-project-secret-directories
                             project)))))
         (services (remote-build-project-services project)))
    (string-append
     container
     (bash-variable "CONFIG_HASH" (sha256-hex container))
     (bash-variable "WORKTREES"
                    (if (remote-build-project-worktrees? project) "1" ""))
     (bash-array "SEED_CACHES" (remote-build-project-seed-caches project))
     (bash-variable "TMP_SIZE" (or (remote-build-project-tmp-size project) ""))
     (bash-variable "JOBS"
                    (if (remote-build-project-jobserver? project)
                        (number->string jobs)
                        ""))
     (bash-variable "DISK_LIMIT"          ;KiB
                    (match (remote-build-project-disk-limit project)
                      (#f "")
                      (limit (number->string (* limit 1024 1024)))))
     (bash-array "SERVICES" (map remote-build-service-name services))
     (string-concatenate
      (map service-specification (iota (length services)) services)))))


;; Docker's seccomp profile, extended by what creating namespaces and
;; mounting in them takes.  The kernel still demands the capabilities, which
;; a process of the container has only inside a user namespace of its own.
;; clone3 stays at ENOSYS, on which the C library falls back to clone.
(define seccomp-profile-with-namespaces
  (computed-file
   "rb-seccomp.json"
   (with-extensions (list guile-json-4)
     #~(begin
         (use-modules (json) (srfi srfi-1))
         (define profile
           (call-with-input-file
               #$(file-append (package-source docker)
                              "/profiles/seccomp/default.json")
             json->scm))
         (define rule
           '(("names" . #("clone" "unshare" "setns"
                          "mount" "umount2" "fsopen" "fsconfig" "fsmount"
                          "fspick" "move_mount" "open_tree" "mount_setattr"))
             ("action" . "SCMP_ACT_ALLOW")))
         (call-with-output-file #$output
           (lambda (port)
             (scm->json
              (map (lambda (entry)
                     (if (string=? (car entry) "syscalls")
                         (cons "syscalls"
                               (list->vector
                                (append (vector->list (cdr entry))
                                        (list rule))))
                         entry))
                   profile)
              port)))))))


;;;
;;; The rb command.
;;;

(define (project-gexp project jobs)
  #~(list #$(remote-build-project-name project)
          #$(remote-build-project-directory project)
          #$(plain-file (string-append "rb-spec-"
                                       (remote-build-project-name project))
                        (project-specification project jobs))
          '#$(remote-build-project-artifacts project)
          '#$(remote-build-project-files project)
          #$(and (remote-build-project-namespaces? project)
                 seccomp-profile-with-namespaces)
          '#$(filter-map (match-lambda
                           ((flag . get) (and (get project) flag)))
                         `((worktrees . ,remote-build-project-worktrees?)
                           (exclusive-sync
                            . ,remote-build-project-exclusive-sync?)
                           (report-times
                            . ,remote-build-project-report-times?)))))

(define (rb-program config)
  (program-file
   "rb"
   #~(begin
       (use-modules (ice-9 binary-ports)
                    (ice-9 ftw)
                    (ice-9 match)
                    (ice-9 rdelim)
                    (ice-9 textual-ports)
                    (rnrs bytevectors)
                    (srfi srfi-1)
                    (srfi srfi-11)
                    (srfi srfi-26)
                    (system foreign)
                    (system foreign-library))

       (define %ssh #$(file-append openssh-sans-x "/bin/ssh"))
       (define %timeout #$(file-append coreutils "/bin/timeout"))
       (define %rsync #$(file-append rsync "/bin/rsync"))
       (define %git #$(file-append git-minimal "/bin/git"))
       (define %tar #$(file-append tar "/bin/tar"))
       (define %host #$(home-remote-build-configuration-host config))
       (define %root #$(home-remote-build-configuration-remote-root config))
       (define %ssh-options
         '#$(home-remote-build-configuration-ssh-options config))
       (define %helper #$(local-file "remote-build/rbh.sh"))
       (define %wrap #$(local-file "remote-build/rb-wrap.sh"))
       ;; (NAME DIRECTORY SPEC ARTIFACTS FILES SECCOMP FLAGS)
       (define %projects
         (list #$@(map (lambda (project)
                         (project-gexp
                          project
                          (home-remote-build-configuration-jobs config)))
                       (home-remote-build-configuration-projects config))))

       (define (seccomp-profile project) (list-ref project 5))
       (define (flag? project flag) (memq flag (list-ref project 6)))

       ;; Name and path of the git worktree rb works on, or #f for the main
       ;; tree of the project.
       (define %copy #f)
       (define %copy-path #f)

       (define %ex-tempfail 75)
       (define %verbose? #f)

       (define (fail fmt . args)
         (format (current-error-port) "rb: ~?~%" fmt args)
         (exit %ex-tempfail))

       (define (fail-unreachable)
         (fail "host unreachable: ssh to ~a failed" %host))

       (define (note fmt . args)
         (format (current-error-port) "rb: ~?~%" fmt args))

       (define (now)
         (match (gettimeofday)
           ((seconds . microseconds) (+ seconds (/ microseconds 1e6)))))

       (define (timed label thunk)
         (let ((start (now)))
           (call-with-values thunk
             (lambda results
               (when %verbose?
                 (note "~a: ~,2fs" label (- (now) start)))
               (apply values results)))))

       (define (shell-quote str)
         (string-append "'" (string-join (string-split str #\') "'\\''")
                        "'"))

       ;;
       ;; Processes.  Pipes are close-on-exec, so a child never holds the
       ;; write end of its own stdin open.
       ;;
       ;; Children die with rb: a signal killing rb alone, as `kill PID'
       ;; does, would leave an ssh holding its session open, the project
       ;; lock included.  A Guile signal handler cannot do it, since it runs
       ;; only once a blocking waitpid or read returns, so the kernel does:
       ;; PR_SET_PDEATHSIG.  An ssh's ControlMaster is a fork of that ssh and
       ;; does not inherit it.
       ;;

       (define %pr-set-pdeathsig 1)
       (define prctl
         (foreign-library-function #f "prctl"
                                   #:return-type int
                                   #:arg-types (list int unsigned-long
                                                     unsigned-long
                                                     unsigned-long
                                                     unsigned-long)))

       (define (make-pipe)
         (let ((ends (pipe)))
           (fcntl (car ends) F_SETFD FD_CLOEXEC)
           (fcntl (cdr ends) F_SETFD FD_CLOEXEC)
           ends))

       (define* (spawn args #:key stdin stdout)
         (let* ((parent (getpid))
                (pid (primitive-fork)))
           (if (zero? pid)
               (begin
                 (catch #t
                   (lambda ()
                     (prctl %pr-set-pdeathsig SIGTERM 0 0 0)
                     ;; rb died before the prctl.
                     (unless (= (getppid) parent)
                       (primitive-_exit 127))
                     (when stdin (dup2 (port->fdes stdin) 0))
                     (when stdout (dup2 (port->fdes stdout) 1))
                     (apply execl (car args) args))
                   (const #f))
                 (primitive-_exit 127))
               pid)))

       (define (status->code status)
         (or (status:exit-val status)
             (+ 128 (or (status:term-sig status) 0))))

       (define* (run args #:key input capture?)
         "Run ARGS, writing the string INPUT to its stdin.  Return its exit
code and, with CAPTURE?, its stdout."
         (let* ((in (and input (make-pipe)))
                (out (and capture? (make-pipe)))
                (pid (spawn args
                            #:stdin (and in (car in))
                            #:stdout (and out (cdr out)))))
           (when in (close-port (car in)))
           (when out (close-port (cdr out)))
           (when in
             (catch 'system-error
               (lambda () (put-bytevector (cdr in) (string->utf8 input)))
               (const #f))
             (close-port (cdr in)))
           (let ((output (and out
                              (let ((bytes (get-bytevector-all (car out))))
                                (close-port (car out))
                                (if (eof-object? bytes)
                                    ""
                                    (utf8->string bytes))))))
             (values (status->code (cdr (waitpid pid))) output))))

       (define (run-code . args)
         (call-with-values (lambda () (apply run args))
           (lambda (code . ignored) code)))

       (define (run/check what args . rest)
         (call-with-values (lambda () (apply run args rest))
           (lambda (code . output)
             (unless (zero? code)
               (fail "~a failed (exit ~a)" what code))
             (if (null? output) #t (car output)))))

       (define (string-set items)
         (let ((table (make-hash-table (length items))))
           (for-each (cut hash-set! table <> #t) items)
           table))

       (define (without items excluded)
         "ITEMS that are not in EXCLUDED, in order."
         (let ((table (string-set excluded)))
           (remove (cut hash-ref table <>) items)))

       (define (split-nul str)
         (remove string-null? (string-split str #\nul)))

       (define (join-nul items)
         (string-concatenate (map (cut string-append <> "\0") items)))

       ;;
       ;; Remote side.
       ;;

       (define (ssh-arguments . options)
         (append (list %ssh) %ssh-options options (list %host)))

       (define (ssh-command-string)
         (string-join (cons %ssh %ssh-options) " "))

       (define (remote-path . parts)
         (string-join (cons %root parts) "/"))

       (define (copy-path project . parts)
         "Path on the host of PARTS in the state of the current copy."
         (apply remote-path (first project)
                (append (if %copy (list "worktrees" %copy) '()) parts)))

       (define (helper-remote) (remote-path ".rb" (basename %helper)))
       (define (wrap-remote) (remote-path ".rb" (basename %wrap)))
       (define (spec-remote project)
         (match project
           ((name _ spec . _)
            (remote-path name (string-append ".rb-spec-" (basename spec))))))
       (define (seccomp-remote project)
         (and=> (seccomp-profile project)
                (lambda (profile) (remote-path ".rb" (basename profile)))))

       (define (helper-command project command . args)
         (string-join
          (append (list (string-append "RB_HOME="
                                       (shell-quote (getenv "HOME")))
                        (string-append "RB_COPY=" (shell-quote (or %copy "")))
                        (string-append "RB_COPY_PATH="
                                       (shell-quote (or %copy-path "")))
                        (string-append "RB_SECCOMP="
                                       (shell-quote
                                        (or (seccomp-remote project) "")))
                        "bash" (shell-quote (helper-remote))
                        (shell-quote %root) (shell-quote (first project))
                        (shell-quote (spec-remote project))
                        (shell-quote (wrap-remote))
                        (shell-quote command))
                  (map shell-quote args))
          " "))

       (define* (helper project command #:key input capture? (args '()))
         (call-with-values
             (lambda ()
               (run (append (ssh-arguments)
                            (list (apply helper-command project command
                                         args)))
                    #:input input #:capture? capture?))
           (lambda (code . output)
             (when (= code 255)
               (fail-unreachable))
             (apply values code output))))

       (define (helper/check project command . rest)
         (call-with-values (lambda () (apply helper project command rest))
           (lambda (code . ignored)
             (unless (zero? code)
               (fail "~a on ~a failed (exit ~a)" command %host code)))))

       (define (helper-code project command . args)
         (call-with-values (lambda () (helper project command #:args args))
           (lambda (code . ignored) code)))

       (define (upload local remote)
         (let ((target (shell-quote remote)))
           (run/check (string-append "upload of " remote)
                      (append (ssh-arguments)
                              (list (format #f "mkdir -p ~a && cat > ~a.tmp && mv ~a.tmp ~a"
                                            (shell-quote (dirname remote))
                                            target target target)))
                      #:input (call-with-input-file local get-string-all))))

       ;; Seconds the first ssh of a run may take.  It opens the connection
       ;; when no ControlMaster is up, and a daemon started by the host's
       ;; login scripts with the session's output would keep it from ever
       ;; returning; the deadline turns that into an error.
       (define %probe-timeout 60)

       (define (ensure-uploaded project)
         "Copy the helper, rb-wrap and the specification to the host unless
it has them already: their names carry the store hash."
         (let ((files `((,%helper . ,(helper-remote))
                        (,%wrap . ,(wrap-remote))
                        (,(third project) . ,(spec-remote project))
                        ,@(match (seccomp-profile project)
                            (#f '())
                            (profile
                             `((,profile . ,(seccomp-remote project))))))))
           ;; --foreground keeps ssh in rb's process group: in a background
           ;; one it would stop on the terminal.
           (match (run-code (append (list %timeout "--foreground"
                                          "--kill-after=5"
                                          (number->string %probe-timeout))
                                    (ssh-arguments "-n")
                                    (list (string-join
                                           (map (lambda (file)
                                                  (string-append
                                                   "test -f "
                                                   (shell-quote (cdr file))))
                                                files)
                                           " && "))))
             (0 #t)
             (1 (for-each (match-lambda
                            ((local . remote) (upload local remote)))
                          files))
             (255 (fail-unreachable))
             ;; 124: timed out; 137: killed after it.
             ((or 124 137)
              (fail "host unreachable: ~a did not answer within ~as; a process started by its \
login scripts may hold the ssh session open"
                    %host %probe-timeout))
             (code (fail "probe of ~a failed (exit ~a)" %host code)))))

       (define (call-with-project-lock project thunk)
         "Hold the project's lock on the host, a flock kept by an ssh session
whose stdin stays open, while THUNK runs."
         (let* ((in (make-pipe))
                (out (make-pipe))
                (pid (spawn (append (ssh-arguments)
                                    (list (helper-command project "lock")))
                            #:stdin (car in) #:stdout (cdr out))))
           (close-port (car in))
           (close-port (cdr out))
           (unless (equal? (read-line (car out)) "locked")
             (close-port (cdr in))
             (waitpid pid)
             (fail "could not take the project lock on ~a" %host))
           (dynamic-wind
             (const #t)
             thunk
             (lambda ()
               (close-port (cdr in))
               (close-port (car out))
               (waitpid pid)))))

       ;;
       ;; Sync.
       ;;

       (define (git-files top . arguments)
         (split-nul (run/check "git ls-files"
                               (append (list %git "-C" top "ls-files" "-z")
                                       arguments)
                               #:capture? #t)))

       (define (local-file-list top)
         "What git sees in TOP, minus files deleted from the working tree but
not from the index."
         (let ((deleted (git-files top "--deleted")))
           (filter (lambda (file)
                     (false-if-exception
                      (lstat (string-append top "/" file))))
                   (without (git-files top "--cached" "--others"
                                       "--exclude-standard")
                            deleted))))

       (define (tree-file-list project top)
         "What to sync of TOP."
         (let ((files (local-file-list top)))
           (if (flag? project 'worktrees)
               (append (if %copy '(".git") '())
                       ;; git lists a worktree below TOP that is not ignored
                       ;; as a directory.
                       (remove (cut string-suffix? "/" <>) files))
               files)))

       (define (git-fingerprint git-dir)
         "A digest of what changes in .git when refs, objects or the index
change -- not of its contents, which would cost a full read."
         (if (not (file-is-directory? git-dir))
             ""
             (let ((stats '()))
               (define (add! path)
                 (let ((st (false-if-exception (lstat path))))
                   (set! stats
                         (cons (if st
                                   (format #f "~a ~a ~a" path
                                           (stat:mtime st) (stat:size st))
                                   path)
                               stats))))
               (for-each (lambda (name)
                           (add! (string-append git-dir "/" name)))
                         `("HEAD" "index" "packed-refs"
                           ,@(if %copy
                                 (list (worktree-git-file "HEAD")
                                       (worktree-git-file "index"))
                                 '())))
               (for-each (lambda (directory)
                           (let ((path (string-append git-dir "/"
                                                      directory)))
                             (when (file-exists? path)
                               (ftw path (lambda (file stat flag)
                                           (add! file)
                                           #t)))))
                         '("refs" "objects/pack"))
               ;; A new loose object changes the mtime of its directory.
               (for-each (lambda (name)
                           (add! (string-append git-dir "/objects/" name)))
                         (or (scandir (string-append git-dir "/objects")
                                      (lambda (name)
                                        (= 2 (string-length name))))
                             '()))
               (number->string
                (string-hash (string-join (sort stats string<?) "\n"))))))

       (define (remote-state project)
         "Return the host's clock offset, the git fingerprint and the
manifest of the last sync."
         (let* ((before (now))
                (output (call-with-values
                            (lambda () (helper project "state" #:capture? #t))
                          (lambda (code output)
                            (unless (zero? code)
                              (fail "reading the host state failed"))
                            output)))
                (after (now)))
           (match (string-split output #\newline)
             ((clock fingerprint . rest)
              (values (- (or (string->number clock) after)
                         (/ (+ before after) 2))
                      fingerprint
                      (split-nul (string-join rest "\n"))))
             (_ (fail "unexpected host state")))))

       (define (worktree-git-file name)
         "Path of NAME of the current worktree, relative to the main .git."
         (string-append "worktrees/" %copy "/" name))

       (define (await-idle project current gone destination)
         "Wait for the commands running in the copy if syncing the files
CURRENT and deleting GONE would change their input."
         (define (changes?)
           (or (pair? gone)
               (not (string-null?
                     (run/check "comparison with the host"
                                (list %rsync "-a" "-n" "-i" "-O" "--from0"
                                      "--files-from=-"
                                      "-e" (ssh-command-string)
                                      "./" destination)
                                #:input (join-nul current)
                                #:capture? #t)))))
         (let-values (((code live)
                       (helper project "live" #:capture? #t)))
           (when (and (zero? code)
                      (not (string-null? live))
                      (changes?))
             (helper/check project "wait-idle"))))

       (define (sync! project top full?)
         (match project
           ((name directory spec artifacts files . _)
            (let-values (((offset fingerprint manifest)
                          (timed "state" (cut remote-state project))))
              (when (> (abs offset) 1)
                (note "clock of ~a is off by ~,1fs: builds may miss changes"
                      %host offset))
              (let* ((current (timed "list" (cut tree-file-list project top)))
                     (previous (if full?
                                   (append
                                    manifest
                                    (call-with-values
                                        (lambda ()
                                          (helper project "list"
                                                  #:capture? #t))
                                      (lambda (code output)
                                        (split-nul output))))
                                   manifest))
                     (gone (delete-duplicates (without previous current)))
                     (git-dir (string-append directory "/.git"))
                     (destination (string-append %host ":"
                                                 (copy-path project "src")
                                                 "/")))
                (when (flag? project 'exclusive-sync)
                  (timed "await" (cut await-idle project current gone
                                      destination)))
                (timed "rsync"
                       (lambda ()
                         (let-values (((code ignored)
                                       (run (list %rsync "-a" "--from0"
                                                  "--files-from=-"
                                                  "-e" (ssh-command-string)
                                                  "./" destination)
                                            #:input (join-nul current))))
                           ;; 24: a file vanished while being copied.
                           (unless (memv code '(0 24))
                             (fail "rsync failed (exit ~a)" code)))))
                (unless (null? gone)
                  (when %verbose?
                    (note "deleting ~a files on the host" (length gone)))
                  (helper/check project "delete" #:input (join-nul gone)))
                (let ((local-fingerprint (git-fingerprint git-dir)))
                  (cond
                   ((file-exists?
                     (string-append git-dir "/"
                                    (if %copy
                                        (worktree-git-file "index.lock")
                                        "index.lock")))
                    (note "git is busy here (.git/index.lock): .git not synced"))
                   ((and (not full?)
                         (string=? local-fingerprint fingerprint)))
                   ((file-is-directory? git-dir)
                    (timed "rsync .git"
                           (lambda ()
                             (run/check "rsync of .git"
                                        `(,%rsync
                                          "-a" "--delete" "--exclude=*.lock"
                                          ;; Of all worktrees only this one.
                                          ,@(if %copy
                                                (list (string-append
                                                       "--include=/worktrees/"
                                                       %copy "/")
                                                      "--exclude=/worktrees/*")
                                                '())
                                          "-e" ,(ssh-command-string)
                                          ,(string-append git-dir "/")
                                          ,(string-append
                                            %host ":"
                                            (if %copy
                                                (copy-path project "git")
                                                (copy-path project
                                                           "src" ".git"))
                                            "/")))))))
                  (helper/check project "commit"
                                #:args (list local-fingerprint)
                                #:input (join-nul current)))
                (for-each
                 (match-lambda
                   ((local . target)
                    (let ((local (if (string-prefix? "~/" local)
                                     (string-append (getenv "HOME")
                                                    (string-drop local 1))
                                     local)))
                      (when (file-exists? local)
                        (run/check (string-append "copy of " local)
                                   (list %rsync "-a" "--mkpath"
                                         "-e" (ssh-command-string)
                                         local
                                         (string-append
                                          %host ":"
                                          (remote-path name "home" target))))))))
                 files))))))

       ;;
       ;; Commands.
       ;;

       ;; Seconds to wait for missing images before failing with 75.
       (define (image-wait)
         (match (getenv "RB_IMAGE_WAIT")
           ((or #f "") 120)
           (value
            (let ((seconds (string->number value)))
              (unless (and (exact-integer? seconds) (>= seconds 0))
                (fail "RB_IMAGE_WAIT must be a number of seconds, not ~s"
                      value))
              seconds))))

       (define (ensure project force?)
         (let ((code (apply helper-code project "ensure"
                            (number->string (image-wait))
                            (if force? '("force") '()))))
           (unless (zero? code)
             (exit code))))

       (define* (prepare project top sync? full? force? #:key id)
         "Sync and make sure of the container.  ID is that of the command to
follow, if any.  Return the seconds the sync and all of it took."
         (let ((start (now))
               (synced #f))
           (ensure-uploaded project)
           (call-with-project-lock
            project
            (lambda ()
              (when sync? (sync! project top full?))
              (set! synced (now))
              (timed "ensure" (cut ensure project force?))
              (when (and id (reserve? project))
                (helper/check project "reserve" #:args (list id)))))
           (cons (- synced start) (- (now) start))))

       ;; Whether starting commands are announced under the project lock.
       (define (reserve? project)
         (or %detach? (flag? project 'exclusive-sync)))

       ;; Set by -d: leave the command running and print its ID.
       (define %detach? #f)

       (define (heartbeat-run args)
         "Run ARGS with a newline on its stdin every few seconds, which keeps
the remote command alive; return its exit code."
         (sigaction SIGPIPE SIG_IGN)
         (let* ((in (make-pipe))
                (pid (spawn args #:stdin (car in))))
           (close-port (car in))
           (let loop ((tick 0))
             (match (waitpid pid WNOHANG)
               ((0 . _)
                (when (zero? (modulo tick 25))
                  (catch 'system-error
                    (lambda ()
                      (put-char (cdr in) #\newline)
                      (force-output (cdr in)))
                    (const #f)))
                (usleep 200000)
                (loop (+ tick 1)))
               ((_ . status)
                (false-if-exception (close-port (cdr in)))
                (status->code status))))))

       (define (execute project top sync? workdir command)
         "Sync and run COMMAND."
         (let* ((tty? (and (not %detach?)
                           (isatty? (current-input-port))
                           (isatty? (current-output-port))))
                (id (format #f "~a-~a" (getpid) (car (gettimeofday))))
                (times (prepare project top sync? #f #f #:id id))
                (remote (apply helper-command project "exec"
                               (cond (%detach? "detach")
                                     (tty? "tty")
                                     (else "watch"))
                               workdir id command))
                (start (now)))
           (define (finish code)
             (when (= code 255)
               (fail-unreachable))
             (when (flag? project 'report-times)
               (note "sync ~,1fs, container ~,1fs, command ~,1fs, exit ~a"
                     (car times) (- (cdr times) (car times))
                     (- (now) start) code))
             (exit code))
           (cond
            (%detach?
             (match (run-code (append (ssh-arguments "-n") (list remote)))
               (0 (display id) (newline) (exit 0))
               (255 (fail-unreachable))
               (code (fail "starting the command failed (exit ~a)" code))))
            ((and tty? (flag? project 'report-times))
             (finish (run-code (append (ssh-arguments "-t") (list remote)))))
            (tty?
             (apply execl %ssh (append (ssh-arguments "-t")
                                       (list remote))))
            (else
             (finish (timed "exec"
                            (cut heartbeat-run
                                 (append (ssh-arguments)
                                         (list remote)))))))))

       ;;
       ;; Status of all copies as JSON.
       ;;

       (define (write-json value)
         "Write VALUE: a string, number, boolean, 'null, a vector or, for an
object, an alist."
         (define (write-sequence open close items write-item)
           (display open)
           (let loop ((items items) (first? #t))
             (unless (null? items)
               (unless first? (display ","))
               (write-item (car items))
               (loop (cdr items) #f)))
           (display close))
         (match value
           ((? string?)
            (display "\"")
            (string-for-each
             (lambda (c)
               (cond ((memv c '(#\" #\\)) (display "\\") (display c))
                     ((char<? c #\space)
                      (format #t "\\u~4,'0x" (char->integer c)))
                     (else (display c))))
             value)
            (display "\""))
           ((? number?) (display value))
           (#t (display "true"))
           (#f (display "false"))
           ('null (display "null"))
           ((? vector?)
            (write-sequence "[" "]" (vector->list value) write-json))
           (_ (write-sequence "{" "}" value
                              (match-lambda
                                ((key . value)
                                 (write-json key)
                                 (display ":")
                                 (write-json value)))))))

       (define (status-json project)
         (define (number str) (or (string->number str) 'null))
         (define (kib str)
           (match (string->number str) (#f 'null) (n (* n 1024))))
         (define records
           (call-with-values
               (lambda () (helper project "report" #:capture? #t))
             (lambda (code output)
               (unless (zero? code)
                 (exit code))
               (map (cut string-split <> #\tab)
                    (remove string-null? (string-split output #\newline))))))
         (define (copies records)
           ;; The commands of a copy follow it.
           (match records
             (() '())
             ((("copy" name path container disk at used) . rest)
              (let-values (((own others)
                            (break (lambda (r) (string=? (car r) "copy"))
                                   rest)))
                (cons
                 `(("worktree" . ,(if (string-null? name) 'null name))
                   ("path" . ,path)
                   ("container" . ,container)
                   ("disk_bytes" . ,(kib disk))
                   ("disk_measured_at" . ,(number at))
                   ("last_sync_at" . ,(number used))
                   ("commands"
                    . ,(list->vector
                        (filter-map
                         (match-lambda
                           (("command" id started command)
                            `(("id" . ,id)
                              ("started_at" . ,(number started))
                              ("command" . ,command)))
                           (_ #f))
                         own)))
                   ("background"
                    . ,(list->vector
                        (filter-map
                         (match-lambda
                           (("background" id state)
                            `(("id" . ,id)
                              ("state" . ,(if (string->number state)
                                              "exited"
                                              state))
                              ("exit_code" . ,(number state))))
                           (_ #f))
                         own))))
                 (copies others))))))
         (match records
           ((("host" load cpus memory disk) ("limit" limit) . rest)
            (write-json
             `(("project" . ,(first project))
               ("host"
                . (("name" . ,%host)
                   ("load" . ,(list->vector
                               (map number (string-split load #\space))))
                   ("cpus" . ,(number cpus))
                   ("memory_available_bytes" . ,(kib memory))
                   ("disk_available_bytes" . ,(kib disk))))
               ("disk_limit_bytes" . ,(kib limit))
               ("copies" . ,(list->vector (copies rest)))))
            (newline))
           (_ (fail "unexpected status of the host"))))

       ;;
       ;; Garbage collection.
       ;;

       (define (live-worktrees directory)
         "Names of the worktrees git knows and that exist, or are locked,
which git does for those on a medium that may be absent."
         (let ((root (string-append directory "/.git/worktrees")))
           (filter
            (lambda (name)
              (let ((admin (string-append root "/" name)))
                (or (file-exists? (string-append admin "/locked"))
                    (let ((gitdir (false-if-exception
                                   (call-with-input-file
                                       (string-append admin "/gitdir")
                                     read-line))))
                      ;; Unreadable: rather keep it.
                      (or (not (string? gitdir))
                          (not (absolute-file-name? gitdir))
                          (file-exists? gitdir))))))
            (or (scandir root (lambda (name)
                                (not (member name '("." "..")))))
                '()))))

       (define (collect-garbage project days yes?)
         (let* ((cutoff (number->string (- (car (gettimeofday))
                                           (* days 86400))))
                (arguments (cons cutoff (live-worktrees (second project)))))
           (define records
             (call-with-values
                 (lambda ()
                   (helper project "gc" #:capture? #t
                           #:args (cons "scan" arguments)))
               (lambda (code output)
                 (unless (zero? code)
                   (fail "scan failed (exit ~a)" code))
                 (map (cut string-split <> #\tab)
                      (remove string-null?
                              (string-split output #\newline))))))
           (for-each
            (match-lambda
              ((kind copy size count)
               (format #t "~8,1f GiB  ~a: ~a~%"
                       (/ (string->number size) 1048576.)
                       (if (string-null? copy) "main tree" copy)
                       (match kind
                         ("worktree" "the worktree is gone")
                         ("target"
                          (format #f "target/, unused for ~a days" days))
                         ("incremental"
                          (format #f "~a directories of incremental builds, \
unused for ~a days"
                                  count days))))))
            records)
           (cond
            ((null? records)
             (format #t "Nothing to delete.~%"))
            ((or yes?
                 (and (isatty? (current-input-port))
                      (begin
                        (display "Delete all of this on the host? [y/N] ")
                        (force-output)
                        (member (read-line) '("y" "Y" "yes")))))
             (force-output)
             (helper/check project "gc" #:args (cons "delete" arguments)))
            (else
             (format #t "Nothing deleted; `rb gc --yes' deletes.~%")))))

       (define (fetch project top patterns)
         (match project
           ((name . _)
            (let* ((patterns (if (null? patterns)
                                 (fourth project)
                                 patterns))
                   (classified
                    (map (lambda (pattern)
                           (cond
                            ((string-prefix? "/tmp/" pattern)
                             (cons 'tmp (string-drop pattern 5)))
                            ((string-prefix? (string-append top "/")
                                             pattern)
                             (cons 'src (string-drop
                                         pattern
                                         (+ 1 (string-length top)))))
                            ((string-prefix? "/" pattern)
                             (fail "~a is neither in the project nor in /tmp"
                                   pattern))
                            (else (cons 'src pattern))))
                         patterns)))
              (when (null? patterns)
                (fail "nothing to fetch: give paths or configure artifacts"))
              (for-each
               (match-lambda
                 ((kind . destination)
                  (let ((selected (filter-map (match-lambda
                                                ((k . pattern)
                                                 (and (eq? k kind) pattern)))
                                              classified)))
                    (unless (null? selected)
                      (let* ((pipe-ends (make-pipe))
                             (ssh (spawn (append
                                          (ssh-arguments)
                                          (list (apply helper-command project
                                                       "fetch"
                                                       (symbol->string kind)
                                                       selected)))
                                         #:stdout (cdr pipe-ends)))
                             (untar (begin
                                      (close-port (cdr pipe-ends))
                                      (spawn (list %tar "-C" destination
                                                   "-xvf" "-")
                                             #:stdin (car pipe-ends)))))
                        (close-port (car pipe-ends))
                        (let ((ssh-code (status->code (cdr (waitpid ssh))))
                              (tar-code (status->code (cdr (waitpid untar)))))
                          (unless (and (zero? ssh-code) (zero? tar-code))
                            (fail "fetch failed (ssh ~a, tar ~a)"
                                  ssh-code tar-code))))))))
               `((src . ,top) (tmp . "/tmp")))))))

       ;;
       ;; Command line.
       ;;

       (define %subcommands
         '("sync" "shell" "fetch" "status" "ps" "kill" "restart" "pull"
           "down" "attach" "log" "gc"))

       (define (usage)
         (display "\
Usage: rb [-p PROJECT] [--no-sync] [-v] [-d] [--] COMMAND [ARG]...
       rb [-p PROJECT] [-v] [-d] -c 'SHELL COMMANDS'
       rb [-p PROJECT] SUBCOMMAND

Run COMMAND in the project's container on the build host, after syncing
the working tree.  Options end at the first other word; a \"--\" there is
dropped, later ones belong to COMMAND.  Without a terminal, COMMAND reads
/dev/null and is killed when rb goes away.  With -d it runs in the
background without rb, which prints its ID.  A sync while another command
builds changes that build's input, unless the project has exclusive-sync?:
then it waits.  Where the project allows it, a git worktree is a copy of its
own, chosen by the current directory.

Subcommands:
  sync [--full]    sync only; --full also deletes stray host files
  shell            interactive shell in the container
  fetch [PATH]...  copy files back (default: the project's artifacts)
  status [--json]  container, setup, services, running commands;
                   as JSON, of all worktrees
  attach ID        print and follow the output of a command started with -d,
                   exit with its code
  log ID           print its output so far
  gc [--days N] [--yes]
                   show, and delete once confirmed, copies of removed
                   worktrees and build data unused for N days (default 14)
  ps, kill [ID]    list or stop running commands
  restart          recreate the container, killing running commands
  pull             fetch newer images for the next command
  down [--purge]   remove containers and images [and all host data]
To run a program named like a subcommand: rb -- NAME.
Missing images are fetched on the host in the background; rb waits for
them at most $RB_IMAGE_WAIT seconds (default 120).
Errors of rb itself exit with 75.
")
         (exit 0))

       (define (git-toplevel)
         (call-with-values
             (lambda ()
               (run (list %git "rev-parse" "--show-toplevel") #:capture? #t))
           (lambda (code output)
             (and (zero? code) (string-trim-right output)))))

       (define (canonical path)
         (or (false-if-exception (canonicalize-path path)) path))

       (define (git-directory option)
         (call-with-values
             (lambda ()
               (run (list %git "rev-parse" "--path-format=absolute" option)
                    #:capture? #t))
           (lambda (code output)
             (and (zero? code) (string-trim-right output)))))

       (define (select-worktree! top)
         "If TOP is a worktree of a project, make it the current copy and
return the project."
         (let* ((common (git-directory "--git-common-dir"))
                (project (and common
                              (find (lambda (p)
                                      (string=? (canonical
                                                 (string-append (second p)
                                                                "/.git"))
                                                (canonical common)))
                                    %projects))))
           (and project
                (let ((name (basename (git-directory "--git-dir"))))
                  (unless (flag? project 'worktrees)
                    (fail "setup error: ~a is a worktree of ~a, which is not \
configured for them (worktrees?)"
                          top (first project)))
                  ;; It becomes a part of a container's name.
                  (unless (string-every
                           (char-set-union
                            (char-set-intersection char-set:letter+digit
                                                   char-set:ascii)
                            (string->char-set "-_."))
                           name)
                    (fail "setup error: unsupported worktree name ~s" name))
                  (set! %copy name)
                  (set! %copy-path top)
                  project))))

       (define (find-project name)
         (or (let* ((top (git-toplevel))
                    (named (and name
                                (find (lambda (p) (string=? (first p) name))
                                      %projects)))
                    (main (and top
                               (find (lambda (p)
                                       (string=? (canonical (second p))
                                                 (canonical top)))
                                     %projects))))
               (if name
                   (begin
                     ;; From inside one of its worktrees, -p means that one.
                     (when (and named top (not main) (flag? named 'worktrees)
                                (not (eq? named (select-worktree! top))))
                       (set! %copy #f)
                       (set! %copy-path #f))
                     named)
                   (or main (and top (select-worktree! top)))))
             (fail "~a; configured: ~a"
                   (if name
                       (string-append "no project " name)
                       "not inside a configured project")
                   (string-join (map first %projects) ", "))))

       (define (container-workdir directory)
         "The container's working directory for the current one: the same
path, since the tree is mounted at its local path."
         (let ((cwd (canonical (getcwd)))
               (top (canonical directory)))
           (if (or (string=? cwd top)
                   (string-prefix? (string-append top "/") cwd))
               (string-append directory (string-drop cwd (string-length top)))
               directory)))

       (define (main args)
         (let loop ((args args) (name #f) (sync? #t))
           (match args
             (("-p" project . rest) (loop rest project sync?))
             (("--no-sync" . rest) (loop rest name #f))
             (("-d" . rest) (set! %detach? #t) (loop rest name sync?))
             (("-v" . rest) (set! %verbose? #t) (loop rest name sync?))
             (((or "-h" "--help") . _) (usage))
             (()
              (usage))
             (_
              (let* ((project (find-project name))
                     (directory (or %copy-path (second project)))
                     (workdir (container-workdir directory)))
                (chdir directory)
                (match args
                  (("-c" script)
                   (execute project directory sync? workdir
                            (list "sh" "-c" script)))
                  (("--" . command)
                   (execute project directory sync? workdir command))
                  (((? (cut member <> %subcommands) subcommand) . rest)
                   (match (cons subcommand rest)
                     (("sync" . options)
                      (prepare project directory #t
                               (member "--full" options) #f))
                     (("shell")
                      (set! %detach? #f)
                      (execute project directory sync? workdir
                               '("sh" "-c" "if command -v bash > /dev/null; then exec bash; else exec sh; fi")))
                     (("fetch" . patterns)
                      (ensure-uploaded project)
                      (fetch project directory patterns))
                     (("restart")
                      (prepare project directory #f #f #t))
                     (("status" "--json")
                      (ensure-uploaded project)
                      (status-json project))
                     (("gc" . options)
                      (let loop ((options options) (days 14) (yes? #f))
                        (match options
                          (()
                           (ensure-uploaded project)
                           (collect-garbage project days yes?))
                          (("--yes" . rest) (loop rest days #t))
                          (("--days" (= string->number
                                        (? exact-integer? days))
                            . rest)
                           (loop rest (max 0 days) yes?))
                          (_ (usage)))))
                     (((and command (or "attach" "log")) id)
                      (ensure-uploaded project)
                      (exit (helper-code project command id)))
                     (((and command (or "status" "ps" "kill" "pull"))
                       . rest)
                      (ensure-uploaded project)
                      (exit (apply helper-code project command rest)))
                     (("down" . options)
                      (ensure-uploaded project)
                      (exit (apply helper-code project "down"
                                   (if (member "--purge" options)
                                       '("purge")
                                       '()))))
                     (_ (usage))))
                  (command
                   (execute project directory sync? workdir command))))))))

       (false-if-exception (setlocale LC_ALL ""))
       ;; Notes must interleave with the output of ssh and rsync.
       (setvbuf (current-error-port) 'line)
       (main (cdr (command-line))))))


;;;
;;; Service.
;;;

(define (add-rb-script config)
  `((".local/bin/rb" ,(rb-program config))))

(define home-remote-build-service-type
  (service-type
   (name 'home-remote-build)
   (extensions
    (list (service-extension home-files-service-type add-rb-script)))
   (description "Install @command{rb}, which runs commands of configured
projects in Docker containers on a remote build host after syncing the
working tree there.")))
