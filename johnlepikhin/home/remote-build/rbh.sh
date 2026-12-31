#!/usr/bin/env bash
# GNU Guix --- Functional package management for GNU
# Copyright © 2026 Evgenii Lepikhin <johnlepikhin@gmail.com>
#
# This file is not part of GNU Guix.
#
# GNU Guix is free software; you can redistribute it and/or modify it
# under the terms of the GNU General Public License as published by
# the Free Software Foundation; either version 3 of the License, or (at
# your option) any later version.
#
# GNU Guix is distributed in the hope that it will be useful, but
# WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with GNU Guix.  If not, see <http://www.gnu.org/licenses/>.

# Server side of rb, run over ssh:
#
#   RB_HOME=DIR bash rbh ROOT PROJECT SPEC WRAP COMMAND [ARG]...
#
# ROOT is the directory of all projects, relative to $HOME or absolute;
# SPEC the project's specification (bash assignments written by the Guix
# service); WRAP the rb-wrap script; RB_HOME the $HOME of the container,
# which is the laptop user's home so that paths match.
#
# More of the environment: RB_COPY, the name of the git worktree to work on
# (empty for the project's main tree), RB_COPY_PATH, its path on the laptop,
# and RB_SECCOMP, a seccomp profile for the container, relative to $HOME.
#
# Layout of ROOT/PROJECT:
#
#   src/                  the main tree
#   home/                 $HOME of all containers of the project
#   .rb-*                 state of the main tree
#   worktrees/COPY/src/   the tree of a worktree
#   worktrees/COPY/git/   its own copy of the repository's .git
#   worktrees/COPY/.rb-*  its state
#
# ROOT/tmp is the /tmp of all containers, except that every copy of a project
# with worktrees has its own, tmp/ next to src/: PIDs repeat between
# containers, and with them the names of temporary files.  With TMP_SIZE, /tmp
# is a tmpfs of the container instead.
#
# Errors of rb itself exit with 75 (EX_TEMPFAIL) and an "rb:" prefix, so
# that they are not mistaken for a failure of the user's command.

set -euo pipefail

readonly EX_TEMPFAIL=75
# The host's nightly `docker system prune' spares what carries this label
# (see make-server-services): a container stopped by a reboot would
# otherwise go, and its image with it.
readonly KEEP_LABEL=prune.keep
die() { printf 'rb: %s\n' "$*" >&2; exit "$EX_TEMPFAIL"; }
# For what waiting or retrying does not cure.
die_setup() { die "setup error: $*"; }
note() { printf 'rb: %s\n' "$*" >&2; }

cd "$HOME"
self=$(readlink -f "$0")
[ $# -ge 5 ] || die "usage: rbh ROOT PROJECT SPEC WRAP COMMAND [ARG]..."
root=$1 project=$2 spec=$3 wrap=$4 command=$5
shift 5
: "${RB_HOME:?RB_HOME is not set}"

mkdir -p "$root"
root=$(cd "$root" && pwd)
dir="$root/$project"
home="$dir/home"
log="$dir/rb-setup.log"
images_lock="$dir/.rb-images-lock"
shared_lock="$dir/.rb-shared-lock"

# shellcheck source=/dev/null
. "$spec"

# select_copy NAME: work on the worktree NAME, or on the main tree if empty.
# run_rel is relative to the container's home.
select_copy() {
    copy=$1
    case "$copy" in */*|.|..) die_setup "invalid worktree name '$copy'" ;; esac
    if [ -n "$copy" ]; then
        state="$dir/worktrees/$copy"
        container="rb-$project.wt.$copy"
        run_rel=".rb/worktrees/$copy"
        markers=$state
    else
        state=$dir
        container="rb-$project"
        run_rel=.rb
        markers=$home
    fi
    src="$state/src"
    if [ -n "$WORKTREES" ]; then tmp="$state/tmp"; else tmp="$root/tmp"; fi
    run="$home/$run_rel/run"
    logs="$home/$run_rel/log"
}
# Names of all copies on the host, the main tree as an empty line.
all_copies() {
    local path
    echo
    for path in "$dir"/worktrees/*/; do
        [ -d "$path" ] || continue
        path=${path%/}
        printf '%s\n' "${path##*/}"
    done
}

select_copy "${RB_COPY:-}"
tree_path=${RB_COPY_PATH:-$SRC_PATH}
mkdir -p "$src" "$run" "$tmp"
chmod 1777 "$tmp"

label() {
    docker inspect -f '{{index .Config.Labels "rb.hash"}}' "$1" 2> /dev/null || true
}
running() {
    [ "$(docker inspect -f '{{.State.Running}}' "$1" 2> /dev/null)" = true ]
}
exists() {
    docker inspect "$1" > /dev/null 2>&1
}
# The setup marker is keyed by the container's ID, not by its configuration
# hash: setup state lives in the container, so a container recreated with
# the same configuration (rb restart, a prune) must be set up again.
setup_marker() {
    printf '%s/.rb-setup-%s\n' "$markers" \
           "$(docker inspect -f '{{.Id}}' "$container" 2> /dev/null)"
}
digest() {
    sha256sum | cut -c1-32
}

# Print the IDs of commands still running in the container, forgetting the
# others.  A "pending" one was reserved by an rb about to start it.
live_commands() {
    local file pgid started
    for file in "$run"/*; do
        [ -e "$file" ] || continue
        read -r pgid started _ < "$file" || continue
        if [ "$pgid" = pending ]; then
            if [ $(($(date +%s) - started)) -lt 60 ]; then
                printf '%s\n' "${file##*/}"
            else
                rm -f "$file"
            fi
        elif running "$container" \
                && docker exec "$container" kill -0 -- "-$pgid" 2> /dev/null; then
            printf '%s\n' "${file##*/}"
        else
            rm -f "$file"
        fi
    done
}

# Set IMAGE_REF: the project's image, or one built from its Dockerfile and
# tagged by what goes into the build.
image_ref() {
    if [ -n "$DOCKERFILE" ]; then
        local file="$src/$DOCKERFILE"
        [ -f "$file" ] || die_setup "$DOCKERFILE is missing from the synced tree"
        IMAGE_REF="rb/$project:$({ sha256sum < "$file"
                                   printf '%s\n' "${BUILD_ARGS[@]}" "$SCHEMA"
                                 } | digest | cut -c1-16)"
    else
        IMAGE_REF=$IMAGE
    fi
}

# Print the images of the container and the services that the host lacks.
missing_images() {
    local i ref
    local -a refs=("$IMAGE_REF")
    for i in "${!SERVICES[@]}"; do
        declare -n svc_image="SVC_${i}_IMAGE"
        refs+=("$svc_image")
        unset -n svc_image
    done
    for ref in "${refs[@]}"; do
        docker image inspect "$ref" > /dev/null 2>&1 || printf '%s\n' "$ref"
    done
}

build_image() {
    local context arg
    local -a args=(--label "$KEEP_LABEL")
    if [ -n "$CONTEXT" ]; then
        context="$src/$CONTEXT"
    else
        # The Dockerfile copies nothing in: build without sending the
        # tree, whose target/ may hold hundreds of gigabytes.
        context="$dir/.rb-empty-context"
        mkdir -p "$context"
    fi
    for arg in "${BUILD_ARGS[@]}"; do args+=(--build-arg "$arg"); done
    docker build -t "$IMAGE_REF" -f "$src/$DOCKERFILE" "${args[@]}" "$context"
}

# The `images' job: build or pull the missing images, output to the log.
fetch_images() {
    local ref
    local -a refs
    image_ref
    mapfile -t refs < <(missing_images)
    printf '=== %s: fetching %s\n' "$(date '+%F %T')" "${refs[*]}"
    for ref in "${refs[@]}"; do
        if [ -n "$DOCKERFILE" ] && [ "$ref" = "$IMAGE_REF" ]; then
            build_image || die_setup "build of $ref failed"
        else
            docker pull "$ref" || die "pull of $ref failed"
        fi
    done
    printf '=== %s: done\n' "$(date '+%F %T')"
}

# ensure_images WAIT: set IMAGE_REF and make sure the images are there.
# Missing ones are fetched by a job of their own, which outlives rb and
# holds the images lock while it runs: a slow registry then costs at most
# WAIT seconds, rb fails with EX_TEMPFAIL (so that a git hook can fall back
# to a local build) and a later run finds the images ready.
ensure_images() {
    local wait=$1 deadline started='' fd
    image_ref
    [ -z "$(missing_images)" ] && return 0
    deadline=$((SECONDS + wait))
    while [ -n "$(missing_images)" ]; do
        # The job inherits the descriptor and with it the lock, so the lock
        # is never free between the start of the job and its end.
        exec {fd}> "$images_lock"
        if flock -n "$fd"; then
            if [ -n "$started" ]; then
                exec {fd}>&-
                [ -z "$(missing_images)" ] && break
                die_setup "fetching images failed, see $log"
            fi
            note "fetching images, log in $log"
            setsid bash "$self" "$root" "$project" "$spec" "$wrap" images \
                   < /dev/null >> "$log" 2>&1 &
            started=1
        fi
        exec {fd}>&-
        if [ "$SECONDS" -ge "$deadline" ]; then
            die "images are still being fetched in the background, see $log; retry later"
        fi
        sleep 2
    done
}

# Built images are exempt from the host's prune: drop the superseded ones.
# Worktrees may have Dockerfiles of their own, and an image just built for
# one has no container yet, so with worktrees this is left to `rb gc'.
remove_old_images() {
    [ -n "$DOCKERFILE" ] && [ -z "$WORKTREES" ] || return 0
    docker images --format '{{.Repository}}:{{.Tag}}' "rb/$project" \
        | { grep -vxF "$IMAGE_REF" || true; } \
        | xargs -r docker rmi > /dev/null 2>&1 || true
}

ensure_services() {
    local i name
    for i in "${!SERVICES[@]}"; do
        declare -n svc_image="SVC_${i}_IMAGE" svc_hash="SVC_${i}_HASH" \
                svc_args="SVC_${i}_ARGS" svc_cmd="SVC_${i}_CMD"
        name="$container-${SERVICES[$i]}"
        if [ "$(label "$name")" != "$svc_hash" ]; then
            docker rm -f "$name" > /dev/null 2>&1 || true
            note "starting service ${SERVICES[$i]}"
            docker run -d --name "$name" --label "rb.hash=$svc_hash" \
                   --label "$KEEP_LABEL" --restart unless-stopped "${svc_args[@]}" "$svc_image" "${svc_cmd[@]}" \
                   >> "$log" 2>&1 \
                || die_setup "service ${SERVICES[$i]} failed to start, see $log"
        elif ! running "$name"; then
            docker start "$name" > /dev/null \
                || die "service ${SERVICES[$i]} failed to start"
        fi
        unset -n svc_image svc_hash svc_args svc_cmd
    done
}

create_container() {
    local secret variable below
    local -a args=(-d --init --name "$container" --label "rb.hash=$1"
                   --label "$KEEP_LABEL"
                   --network host --user "$(id -u):$(id -g)"
                   --entrypoint sleep
                   -e "HOME=$RB_HOME" -w "$tree_path"
                   -v "$home:$RB_HOME" -v "$src:$tree_path")
    if [ -n "$TMP_SIZE" ]; then
        # exec: docker's default for a tmpfs is noexec.
        args+=(--tmpfs "/tmp:exec,mode=1777,size=$TMP_SIZE")
    else
        args+=(-v "$tmp:/tmp")
    fi
    if [ -n "$JOBS" ]; then
        mkdir -p "$root/.rb-jobserver"
        args+=(-v "$root/.rb-jobserver:/run/rb")
    fi
    if [ -n "$copy" ]; then
        # The worktree's .git file points into the .git of the main tree.
        args+=(-v "$state/git:$SRC_PATH/.git")
        mkdir -p "$state/git"
    fi
    # Docker would create mount points inside other mounts as root, and
    # `rb down --purge' could not delete them.
    for below in "$tree_path" ${copy:+"$SRC_PATH/.git"}; do
        case "$below" in
            "$RB_HOME"/*) mkdir -p "$home/${below#"$RB_HOME"/}" ;;
            /tmp/*) mkdir -p "$tmp/${below#/tmp/}" ;;
        esac
    done
    if [ -n "${RB_SECCOMP:-}" ]; then
        # $HOME is the current directory; docker reads the file here.
        args+=(--security-opt "seccomp=$RB_SECCOMP")
    fi
    for secret in "${SECRET_DIRECTORIES[@]}"; do
        [ -d "$secret" ] || die_setup "secret directory $secret is missing on the server"
        args+=(-v "$secret:$secret:ro")
    done
    for variable in "${ENVIRONMENT[@]}"; do
        args+=(-e "${variable//\$HOME/$RB_HOME}")
    done
    args+=("${DOCKER_OPTIONS[@]}")
    note "creating container $container"
    docker run "${args[@]}" "$IMAGE_REF" infinity >> "$log" 2>&1 \
        || die_setup "container failed to start, see $log"
}

# Make the uid of the server user a passwd entry whose home is RB_HOME: Java
# takes user.home from there, not from $HOME.  Images may already use the
# uid (ubuntu, node), so the entry's home is rewritten rather than added.
passwd_script='
u=$1 g=$2 h=$3
if grep -q "^[^:]*:[^:]*:$u:" /etc/passwd; then
    sed -i "s#^\([^:]*:[^:]*:$u:[^:]*:[^:]*:\)[^:]*#\1$h#" /etc/passwd
else
    echo "rb:x:$u:$g::$h:/bin/sh" >> /etc/passwd
fi'

setup_container() {
    local marker
    marker=$(setup_marker)
    [ -e "$marker" ] && return 0
    note "setting up $container, log in $log"
    if { docker exec -u 0 "$container" sh -c "$passwd_script" sh \
                "$(id -u)" "$(id -g)" "$RB_HOME" \
            && { [ -z "$ROOT_SETUP" ] \
                     || docker exec -u 0 "$container" sh -c "$ROOT_SETUP"; } \
            && { [ -z "$SETUP" ] \
                     || docker exec "$container" sh -c "$SETUP"; }
       } >> "$log" 2>&1; then
        rm -f "$markers"/.rb-setup-*
        touch "$marker"
    else
        # Next time starts from a fresh container, since the setup may have
        # left it half-done.
        docker rm -f "$container" > /dev/null 2>&1 || true
        die_setup "setup of $container failed, see $log"
    fi
}

# locked_dependencies STATE...: names of the packages that every Cargo.lock
# of the trees of these copies takes from a registry or from git.
locked_dependencies() {
    local tree file
    for tree in "$@"; do
        while IFS= read -r -d '' file; do
            case "/$file" in
                */Cargo.lock) cat -- "$tree/src/$file" 2> /dev/null || true ;;
            esac
        done < <(cat "$tree/.rb-manifest" 2> /dev/null || true)
        echo
    done | awk '
        function done() {
            if (name != "") { if (sourced) from[name]; else own[name] }
            name = ""; sourced = 0
        }
        /^\[\[package\]\]/ { done() }
        /^name = "/ { split($0, part, "\""); name = part[2] }
        /^source = "/ { sourced = 1 }
        END { done(); for (name in from) if (!(name in own)) print name }'
}

# prune_fingerprints DIRECTORY NAMES: keep in the copied .fingerprint
# DIRECTORY only the packages NAMES, one per line.  Cargo compares packages
# with their sources by mtime alone.  Those of registries lie in the shared
# cargo home, but a package of the project, compiled from the sources of
# another copy, would pass for a fresh one.
prune_fingerprints() {
    local path name
    local -A keep=()
    while IFS= read -r name; do
        [ -n "$name" ] && keep[$name]=1
    done <<< "$2"
    for path in "$1"/*/; do
        [ -d "$path" ] || continue
        path=${path%/} name=${path##*/}
        [ -n "${keep[${name%-*}]:-}" ] || rm -rf -- "$path"
    done
}

# copy_cargo_cache FROM TO NAMES: copy the compiled dependencies, but nothing of the
# project, from one cargo target directory to a new one; NAMES are those of
# the dependencies.  They are copied, not
# hard-linked: cargo and linkers write some files in place.  Fingerprints go
# first: cargo writes one after the artifacts it vouches for, so a copy taken
# during a build has no fingerprint without its artifacts.
copy_cargo_cache() {
    local from=$1 to=$2 names=$3 profile part code
    while IFS= read -r profile; do
        profile=${profile%/.fingerprint}
        mkdir -p "$to/$profile"
        for part in .fingerprint build deps; do
            [ -d "$from/$profile/$part" ] || continue
            code=0
            rsync -a "$from/$profile/$part" "$to/$profile/" || code=$?
            # 24: a file vanished while being copied.
            case "$code" in 0|24) ;; *) return 1 ;; esac
            if [ "$part" = .fingerprint ]; then
                prune_fingerprints "$to/$profile/$part" "$names"
            fi
        done
    # PROFILE/ and TRIPLE/PROFILE/ only: what lies deeper are target
    # directories of the project's own scripts, too many to copy them all.
    done < <(cd "$from" && find . -maxdepth 3 -type d -name .fingerprint -prune)
}

# Start the cargo target directories of a new worktree with those of another
# copy.
seed_caches() {
    local cache other origin from new
    [ -n "$copy" ] || return 0
    for cache in "${SEED_CACHES[@]}"; do
        [ -e "$src/$cache" ] && continue
        from=
        while IFS= read -r other; do
            [ "$other" = "$copy" ] && continue
            origin="$dir${other:+/worktrees/$other}"
            if [ -d "$origin/src/$cache" ]; then
                from="$origin/src/$cache"
                break
            fi
        done < <(all_copies)
        [ -n "$from" ] || continue
        note "copying dependencies in $cache of ${other:-the main tree}"
        new="$state/.rb-seed"
        rm -rf -- "$new"
        mkdir -p "$new" "$(dirname "$src/$cache")"
        if copy_cargo_cache "$from" "$new" \
                            "$(locked_dependencies "$origin" "$state")"; then
            mv -T -- "$new" "$src/$cache"
        else
            note "copying $cache failed, starting without it"
            rm -rf -- "$new"
        fi
    done
}

# measure MAX-AGE: set DISK_KB to the size of the copy and DISK_AT to the time
# it was measured, at most MAX-AGE seconds ago.
measure() {
    local file="$state/.rb-disk" kb at now
    now=$(date +%s)
    if [ -e "$file" ] && read -r kb at < "$file" \
            && [ $((now - at)) -le "$1" ]; then
        DISK_KB=$kb DISK_AT=$at
        return 0
    fi
    # Files vanish under a running build.
    DISK_KB=$({ nice ionice -c 3 du -skc -- "$src" "$state/git" "$state/tmp" \
                     2> /dev/null || true; } | tail -n 1 | cut -f 1)
    DISK_AT=$now
    printf '%s %s\n' "$DISK_KB" "$DISK_AT" > "$file.$$"
    mv "$file.$$" "$file"
}

# Warn when the last measurement exceeds DISK_LIMIT (in KiB); measure anew in
# the background when it is old, since du of a large tree takes minutes.
check_disk() {
    local name total=0 old='' kb at now
    [ -n "$DISK_LIMIT" ] || return 0
    now=$(date +%s)
    while IFS= read -r name; do
        name="$dir/${name:+worktrees/$name/}.rb-disk"
        if [ -e "$name" ] && read -r kb at < "$name"; then
            total=$((total + kb))
            [ $((now - at)) -gt 21600 ] && old=1
        else
            old=1
        fi
    done < <(all_copies)
    if [ "$total" -gt "$DISK_LIMIT" ]; then
        note "$project takes $((total / 1048576)) GiB on the host," \
             "over its limit of $((DISK_LIMIT / 1048576)) GiB: see 'rb gc'"
    fi
    if [ -n "$old" ]; then
        setsid bash "$self" "$root" "$project" "$spec" "$wrap" measure \
               < /dev/null > /dev/null 2>&1 &
    fi
}

measure_all() {
    local name
    exec 9> "$dir/.rb-measure-lock"
    flock -n 9 || return 0
    while IFS= read -r name; do
        select_copy "$name"
        measure 3600
    done < <(all_copies)
}

# Tests leave files behind, and in a tmpfs these take memory for as long as the
# container lives.  Once half of it is full, drop what is older than an hour,
# unless a command runs that may use it.
trim_tmp() {
    [ -n "$TMP_SIZE" ] && [ -z "$(live_commands)" ] || return 0
    # shellcheck disable=SC2016 # expanded in the container
    docker exec -u 0 "$container" sh -c '
        used=$(df -P /tmp | awk "NR == 2 { print \$5 + 0 }")
        [ "$used" -ge 50 ] || exit 0
        echo "rb: /tmp is $used% full, deleting files older than an hour" >&2
        find /tmp -xdev -mindepth 1 -maxdepth 1 -mmin +60 -exec rm -rf {} +
    ' || note "cleaning /tmp of $container failed"
}

# ensure WAIT [force]: start the services and an up-to-date container,
# waiting at most WAIT seconds for missing images.
ensure() {
    local wait=$1 force=${2:-} want busy image_id shared
    ensure_images "$wait"
    # Copies hold locks of their own, but share the services and the home.
    exec {shared}> "$shared_lock"
    flock "$shared"
    ensure_services
    mkdir -p "$home/.rb"
    if ! cmp -s "$wrap" "$home/.rb/rb-wrap"; then
        install -m 755 "$wrap" "$home/.rb/rb-wrap.tmp"
        mv "$home/.rb/rb-wrap.tmp" "$home/.rb/rb-wrap"
    fi
    exec {shared}>&-
    seed_caches
    image_id=$(docker image inspect -f '{{.Id}}' "$IMAGE_REF")
    want=$({ printf '%s\n' "$CONFIG_HASH" "$image_id" "$RB_HOME" \
                    "$(id -u):$(id -g)"
             if [ -n "$copy" ]; then printf '%s\n' "$tree_path"; fi
             if [ -n "$WORKTREES" ]; then printf 'own tmp\n'; fi
             if [ -n "$TMP_SIZE" ]; then printf 'tmpfs %s\n' "$TMP_SIZE"; fi
             if [ -n "$JOBS" ]; then printf 'jobserver\n'; fi
             if [ -n "${RB_SECCOMP:-}" ]; then printf '%s\n' "$RB_SECCOMP"; fi
           } | digest)
    if [ "$force" = force ] || [ "$(label "$container")" != "$want" ]; then
        if exists "$container"; then
            busy=$(live_commands | wc -l)
            if [ "$busy" -gt 0 ] && [ "$force" != force ]; then
                die "container busy ($busy commands running); run 'rb restart' when idle"
            fi
            docker rm -f "$container" > /dev/null
        fi
        create_container "$want"
        remove_old_images
    elif ! running "$container"; then
        docker start "$container" > /dev/null || die "container failed to start"
    fi
    setup_container
    trim_tmp
    check_disk
}

# Wait until no command runs in the copy.
wait_idle() {
    local ids told=''
    while ids=$(live_commands | tr '\n' ' ') && [ -n "$ids" ]; do
        if [ "$ids" != "$told" ]; then
            note "the tree has changed, waiting for running commands: $ids"
            told=$ids
        fi
        sleep 1
    done
}

# Delete the NUL-separated paths on stdin from the tree, refusing any that
# could reach outside it.
delete_paths() {
    local path parent current component
    local -a components
    while IFS= read -r -d '' path; do
        case "/$path/" in
            //|*/../*|*/./*) note "refusing to delete '$path'"; continue ;;
        esac
        case "$path" in
            /*) note "refusing to delete '$path'"; continue ;;
        esac
        parent=${path%/*}
        [ "$parent" = "$path" ] && parent=
        current=$src
        IFS=/ read -ra components <<< "$parent"
        for component in "${components[@]}"; do
            current="$current/$component"
            if [ -L "$current" ]; then
                note "refusing to delete '$path': $current is a symlink"
                continue 2
            fi
        done
        rm -f -- "$src/$path"
        while [ -n "$parent" ] && rmdir -- "$src/$parent" 2> /dev/null; do
            case "$parent" in
                */*) parent=${parent%/*} ;;
                *) parent= ;;
            esac
        done
    done
}

# within DIRECTORY COMMAND...: run COMMAND there, in the container if
# DIRECTORY is its tmpfs, which the host does not see.
within() {
    local directory=$1
    shift
    if [ -n "$TMP_SIZE" ] && [ "$directory" = /tmp ]; then
        docker exec -i -w "$directory" "$container" "$@"
    else
        (cd "$directory" && "$@")
    fi
}

# fetch KIND PATTERN...: tar of the files matching the patterns, KIND src
# (relative to the tree) or tmp (relative to the shared /tmp).
fetch() {
    local kind=$1 base pattern literal start
    shift
    case "$kind" in
        src) base=$src ;;
        tmp)
            base=$tmp
            if [ -n "$TMP_SIZE" ]; then
                base=/tmp
                running "$container" \
                    || die "$container is not running, and its /tmp is gone"
            fi ;;
        *) die "unknown fetch root $kind" ;;
    esac
    for pattern in "$@"; do
        case "/$pattern/" in */../*) die "refusing pattern '$pattern'" ;; esac
        # Search only below the literal part of the pattern: a pattern for
        # target/debian must not walk all of target.
        literal=${pattern%%[*?[]*}
        if [ "$literal" = "$pattern" ]; then
            start="./$pattern"
        else
            case "$literal" in
                */*) start="./${literal%/*}" ;;
                *) start=. ;;
            esac
        fi
        within "$base" test -e "$start" < /dev/null || continue
        within "$base" find "$start" -path "./$pattern" -type f -print0 \
               < /dev/null
    done | within "$base" tar -cf - --null -T -
}

status() {
    printf 'project:    %s\n' "$project"
    if exists "$container"; then
        printf 'container:  %s (%s, image %s, started %s)\n' "$container" \
               "$(docker inspect -f '{{.State.Status}}' "$container")" \
               "$(docker inspect -f '{{.Config.Image}}' "$container")" \
               "$(docker inspect -f '{{.State.StartedAt}}' "$container")"
        if [ -e "$(setup_marker)" ]; then
            printf 'setup:      done\n'
        else
            printf 'setup:      pending or failed, see %s\n' "$log"
        fi
    else
        printf 'container:  none (created on the next command)\n'
    fi
    for i in "${!SERVICES[@]}"; do
        local name="$container-${SERVICES[$i]}"
        printf 'service:    %s (%s)\n' "${SERVICES[$i]}" \
               "$(docker inspect -f '{{.State.Status}}' "$name" 2> /dev/null \
                     | grep . || echo none)"
    done
    if ! flock -n "$images_lock" true; then
        printf 'images:     being fetched, see %s\n' "$log"
    fi
    printf 'commands:   %s running\n' "$(live_commands | wc -l)"
    printf 'disk:       %s\n' "$(du -sh "$src" "$home" 2> /dev/null \
                                   | awk '{printf "%s %s  ", $1, $2}')"
}

ps_commands() {
    local id pgid started rest
    for id in $(live_commands); do
        read -r pgid started rest < "$run/$id" || continue
        printf '%s  pgid %s  since %s  %s\n' "$id" "$pgid" \
               "$(date -d "@$started" '+%F %T')" "$rest"
    done
}

kill_commands() {
    local id pgid
    for id in $(live_commands); do
        if [ $# -eq 0 ] || [ "$1" = "$id" ]; then
            read -r pgid _ < "$run/$id" || continue
            [ "$pgid" = pending ] && continue
            docker exec "$container" kill -TERM -- "-$pgid" 2> /dev/null || true
            note "sent TERM to $id"
        fi
    done
}

# require_log ID: fail unless ID names a background command.
require_log() {
    case "$1" in ''|*/*) die "invalid command ID '$1'" ;; esac
    [ -e "$logs/$1.log" ] || die "no background command $1 in this tree"
}

# attach ID: print the log of a background command from its start, follow it
# to the end of the command and exit with its code.
attach() {
    local id=$1 watcher
    require_log "$id"
    (
        while [ ! -e "$logs/$id.exit" ] \
                  && live_commands | grep -qxF -- "$id"; do
            sleep 0.5
        done
    ) > /dev/null 2>&1 &
    watcher=$!
    # tail prints what is left once the watcher is gone.
    tail -n +1 -s 0.2 --pid="$watcher" -f -- "$logs/$id.log"
    # The code follows the end of the command after a moment.
    for _ in 1 2 3 4 5 6 7 8 9 10; do
        [ -e "$logs/$id.exit" ] && break
        sleep 0.3
    done
    [ -e "$logs/$id.exit" ] || die "command $id was lost with its container"
    exit "$(cat "$logs/$id.exit")"
}

# Background commands of the copy: ID, then "running" or the exit code.
background_commands() {
    local file id
    for file in "$logs"/*.log; do
        [ -e "$file" ] || continue
        id=${file##*/} id=${id%.log}
        if [ -e "$logs/$id.exit" ]; then
            printf '%s\t%s\n' "$id" "$(cat "$logs/$id.exit")"
        elif [ -e "$run/$id" ]; then
            printf '%s\trunning\n' "$id"
        else
            printf '%s\tlost\n' "$id"
        fi
    done
}

# Tab-separated records of all copies, which rb turns into JSON.
report() {
    local name id pgid started rest used path
    local -a names
    printf 'host\t%s\t%s\t%s\t%s\n' "$(cut -d' ' -f1-3 /proc/loadavg)" \
           "$(nproc)" \
           "$(awk '/^MemAvailable:/ {print $2}' /proc/meminfo)" \
           "$(df -Pk "$root" | awk 'NR == 2 {print $4}')"
    printf 'limit\t%s\n' "$DISK_LIMIT"
    mapfile -t names < <(all_copies)
    for name in "${names[@]}"; do
        select_copy "$name"
        path=$SRC_PATH
        [ -z "$name" ] || path=$(cat "$state/.rb-path" 2> /dev/null || true)
        measure 3600
        used=$(stat -c %Y "$state/.rb-manifest" 2> /dev/null || true)
        printf 'copy\t%s\t%s\t%s\t%s\t%s\t%s\n' "$name" "$path" \
               "$(docker inspect -f '{{.State.Status}}' "$container" \
                         2> /dev/null | grep . || echo none)" \
               "$DISK_KB" "$DISK_AT" "$used"
        for id in $(live_commands); do
            read -r pgid started rest < "$run/$id" || continue
            printf 'command\t%s\t%s\t%s\n' "$id" "$started" \
                   "$(printf '%s' "$rest" | tr '\t\n' '  ')"
        done
        background_commands | sed 's/^/background\t/'
    done
}

# Time of the last sync or command of the selected copy.
last_used() {
    { stat -c %Y "$state/.rb-manifest" "$run" "$src" 2> /dev/null || true
    } | sort -n | tail -n 1
}

# Directories of incremental compilation below target/ of the selected copy
# that no build has used since CUTOFF, NUL-separated.
stale_incremental() {
    [ -d "$src/target" ] || return 0
    find "$src/target" -maxdepth 4 -type d -name incremental -prune -print0 \
        | while IFS= read -r -d '' path; do
              find "$path" -mindepth 1 -maxdepth 1 -type d \
                   ! -newermt "@$1" -print0
          done
}

# gc scan|delete CUTOFF [LIVE-COPY]...: find or delete worktrees that are not
# among the live ones, target/ of copies unused since CUTOFF (seconds since
# the epoch) and incremental compilation data unused since then.  Prints
# KIND, COPY, KiB and the number of directories.
gc() {
    local action=$1 cutoff=$2 name kind lock
    local -a names paths
    shift 2
    mapfile -t names < <(all_copies)
    for name in "${names[@]}"; do
        select_copy "$name"
        paths=()
        if [ -n "$name" ] && ! printf '%s\n' "$@" | grep -qxF -- "$name"; then
            kind=worktree
            paths=("$state")
        elif [ -d "$src/target" ] && [ "$(last_used)" -lt "$cutoff" ]; then
            kind=target
            paths=("$src/target")
        else
            kind=incremental
            mapfile -d '' -t paths < <(stale_incremental "$cutoff")
        fi
        [ ${#paths[@]} -gt 0 ] || continue
        if [ "$action" = scan ]; then
            printf '%s\t%s\t%s\t%s\n' "$kind" "$name" \
                   "$(printf '%s\0' "${paths[@]}" \
                          | { du -skc --files0-from=- 2> /dev/null || true; } \
                          | tail -n 1 | cut -f 1)" "${#paths[@]}"
            continue
        fi
        exec {lock}> "$state/.rb-lock"
        if ! flock -n "$lock" || [ -n "$(live_commands)" ]; then
            note "${name:-the main tree} is in use, skipped"
            exec {lock}>&-
            continue
        fi
        if [ "$kind" = worktree ]; then
            docker rm -f "$container" > /dev/null 2>&1 || true
            rm -rf -- "${home:?}/$run_rel"
        fi
        printf '%s\0' "${paths[@]}" | xargs -0 rm -rf --
        rm -f "$state/.rb-disk"
        exec {lock}>&-
        note "removed $kind of ${name:-the main tree}"
    done
    if [ "$action" = delete ] && [ -n "$WORKTREES" ]; then
        # Without --force, images of existing containers stay.
        select_copy "${RB_COPY:-}"
        image_ref
        remove_unused_images
    fi
}

remove_unused_images() {
    docker images --format '{{.Repository}}:{{.Tag}}' "rb/$project" \
        | { grep -vxF "$IMAGE_REF" || true; } \
        | xargs -r -n 1 docker rmi > /dev/null 2>&1 || true
}

down() {
    local i name
    if [ -n "$copy" ]; then
        # The services, the images and the home belong to all copies.
        docker rm -f "$container" > /dev/null 2>&1 || true
        rm -f "$markers"/.rb-setup-*
        if [ "${1:-}" = purge ]; then
            rm -rf -- "$state" "${home:?}/$run_rel"
            note "removed $state"
        fi
        return 0
    fi
    while IFS= read -r name; do
        [ -n "$name" ] || continue
        docker rm -f "rb-$project.wt.$name" > /dev/null 2>&1 || true
    done < <(all_copies)
    for i in "${!SERVICES[@]}"; do
        docker rm -f "$container-${SERVICES[$i]}" > /dev/null 2>&1 || true
    done
    docker rm -f "$container" > /dev/null 2>&1 || true
    # By tag: another project with the same Dockerfile has the same image ID.
    docker images --format '{{.Repository}}:{{.Tag}}' "rb/$project" \
        | xargs -r docker rmi -f > /dev/null
    rm -f "$home"/.rb-setup-*
    if [ "${1:-}" = purge ]; then
        rm -rf -- "$dir"
        note "removed $dir"
    fi
}

case "$command" in
    # Hold the project lock while stdin stays open.
    lock)
        exec 9> "$state/.rb-lock"
        if ! flock -n 9; then
            note "waiting for another rb of $project${copy:+ ($copy)}"
            flock 9
        fi
        echo locked
        exec cat > /dev/null ;;
    # Server clock, git fingerprint and manifest of the last sync.
    state)
        date +%s.%N
        cat "$state/.rb-git-fingerprint" 2> /dev/null || true
        echo
        cat "$state/.rb-manifest" 2> /dev/null || true ;;
    # The tree as git on the server sees it, for `rb sync --full'.
    list)
        if [ -n "$copy" ]; then
            # The path in the worktree's .git file exists only in containers.
            export GIT_DIR="$state/git/worktrees/$copy" GIT_WORK_TREE="$src"
        fi
        git -C "$src" ls-files -z --cached --others --exclude-standard \
            2> /dev/null || true ;;
    delete) delete_paths ;;
    commit)
        printf '%s' "$1" > "$state/.rb-git-fingerprint.tmp"
        mv "$state/.rb-git-fingerprint.tmp" "$state/.rb-git-fingerprint"
        if [ -n "$copy" ]; then printf '%s\n' "$tree_path" > "$state/.rb-path"; fi
        cat > "$state/.rb-manifest.tmp"
        mv "$state/.rb-manifest.tmp" "$state/.rb-manifest" ;;
    live) live_commands ;;
    wait-idle) wait_idle ;;
    # Announce a command before the lock is released, so that no sync slips
    # in between the sync for the command and its start.
    reserve) printf 'pending %s\n' "$(date +%s)" > "$run/$1" ;;
    ensure) ensure "$@" ;;
    # Started by ensure_images, detached; holds the images lock.
    images) fetch_images ;;
    exec)
        mode=$1 workdir=$2 id=$3
        shift 3
        case "$mode" in
            tty) flags=(-it) ;;
            detach)
                flags=(-d)
                mkdir -p "$logs"
                find "$logs" -type f -mtime +14 -delete
                # `rb attach' may come before the command has started.
                : > "$logs/$id.log" ;;
            *) flags=(-i) ;;
        esac
        flags+=(-e "RB_RUN=$RB_HOME/$run_rel")
        if [ -n "$JOBS" ]; then
            # Not MAKEFLAGS, which would make `make' itself run in parallel.
            flags+=(-e "RB_JOBS=$JOBS"
                    -e "CARGO_MAKEFLAGS=--jobserver-auth=fifo:/run/rb/jobs")
        fi
        exec docker exec "${flags[@]}" -w "$workdir" "$container" \
             "$RB_HOME/.rb/rb-wrap" "$id" "$mode" "$@" ;;
    fetch) fetch "$@" ;;
    attach) attach "$@" ;;
    log)
        require_log "${1:-}"
        cat -- "$logs/$1.log" ;;
    report) report ;;
    measure) measure_all ;;
    gc) gc "$@" ;;
    status) status ;;
    ps) ps_commands ;;
    kill) kill_commands "$@" ;;
    pull)
        [ -n "$IMAGE" ] && docker pull "$IMAGE"
        for i in "${!SERVICES[@]}"; do
            declare -n image="SVC_${i}_IMAGE"
            docker pull "$image"
            unset -n image
        done ;;
    down) down "$@" ;;
    *) die "unknown command $command" ;;
esac
