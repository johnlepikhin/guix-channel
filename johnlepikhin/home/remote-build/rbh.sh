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
# Errors of rb itself exit with 75 (EX_TEMPFAIL) and an "rb:" prefix, so
# that they are not mistaken for a failure of the user's command.

set -euo pipefail

readonly EX_TEMPFAIL=75
# The host's nightly `docker system prune' spares what carries this label
# (see make-server-services): a container stopped by a reboot would
# otherwise go, and its image with it.
readonly KEEP_LABEL=prune.keep
die() { printf 'rb: %s\n' "$*" >&2; exit "$EX_TEMPFAIL"; }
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
src="$dir/src"
home="$dir/home"
log="$dir/rb-setup.log"
images_lock="$dir/.rb-images-lock"
run="$home/.rb/run"
container="rb-$project"
mkdir -p "$src" "$run" "$root/tmp"
chmod 1777 "$root/tmp"

# shellcheck source=/dev/null
. "$spec"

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
    printf '%s/.rb-setup-%s\n' "$home" \
           "$(docker inspect -f '{{.Id}}' "$container" 2> /dev/null)"
}
digest() {
    sha256sum | cut -c1-32
}

# Print the IDs of commands still running in the container, forgetting the
# others.
live_commands() {
    local file pgid
    for file in "$run"/*; do
        [ -e "$file" ] || continue
        read -r pgid _ < "$file" || continue
        if running "$container" \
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
        [ -f "$file" ] || die "$DOCKERFILE is missing from the synced tree"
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
            build_image || die "build of $ref failed"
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
                die "fetching images failed, see $log"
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
remove_old_images() {
    [ -n "$DOCKERFILE" ] || return 0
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
                || die "service ${SERVICES[$i]} failed to start, see $log"
        elif ! running "$name"; then
            docker start "$name" > /dev/null \
                || die "service ${SERVICES[$i]} failed to start"
        fi
        unset -n svc_image svc_hash svc_args svc_cmd
    done
}

create_container() {
    local secret variable
    local -a args=(-d --init --name "$container" --label "rb.hash=$1"
                   --label "$KEEP_LABEL"
                   --network host --user "$(id -u):$(id -g)"
                   --entrypoint sleep
                   -e "HOME=$RB_HOME" -w "$SRC_PATH"
                   -v "$home:$RB_HOME" -v "$src:$SRC_PATH" -v "$root/tmp:/tmp")
    for secret in "${SECRET_DIRECTORIES[@]}"; do
        [ -d "$secret" ] || die "secret directory $secret is missing on the server"
        args+=(-v "$secret:$secret:ro")
    done
    for variable in "${ENVIRONMENT[@]}"; do
        args+=(-e "${variable//\$HOME/$RB_HOME}")
    done
    args+=("${DOCKER_OPTIONS[@]}")
    note "creating container $container"
    docker run "${args[@]}" "$IMAGE_REF" infinity >> "$log" 2>&1 \
        || die "container failed to start, see $log"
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
        rm -f "$home"/.rb-setup-*
        touch "$marker"
    else
        # Next time starts from a fresh container, since the setup may have
        # left it half-done.
        docker rm -f "$container" > /dev/null 2>&1 || true
        die "setup of $container failed, see $log"
    fi
}

# ensure WAIT [force]: start the services and an up-to-date container,
# waiting at most WAIT seconds for missing images.
ensure() {
    local wait=$1 force=${2:-} want busy image_id
    ensure_images "$wait"
    ensure_services
    image_id=$(docker image inspect -f '{{.Id}}' "$IMAGE_REF")
    want=$(printf '%s\n' "$CONFIG_HASH" "$image_id" "$RB_HOME" \
                  "$(id -u):$(id -g)" | digest)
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
    mkdir -p "$home/.rb"
    cmp -s "$wrap" "$home/.rb/rb-wrap" \
        || install -m 755 "$wrap" "$home/.rb/rb-wrap"
    setup_container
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

# fetch KIND PATTERN...: tar of the files matching the patterns, KIND src
# (relative to the tree) or tmp (relative to the shared /tmp).
fetch() {
    local kind=$1 base pattern literal start
    shift
    case "$kind" in
        src) base=$src ;;
        tmp) base="$root/tmp" ;;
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
        [ -e "$base/$start" ] || continue
        (cd "$base" && find "$start" -path "./$pattern" -type f -print0)
    done | (cd "$base" && tar -cf - --null -T -)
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
        read -r pgid started rest < "$run/$id"
        printf '%s  pgid %s  since %s  %s\n' "$id" "$pgid" \
               "$(date -d "@$started" '+%F %T')" "$rest"
    done
}

kill_commands() {
    local id pgid
    for id in $(live_commands); do
        if [ $# -eq 0 ] || [ "$1" = "$id" ]; then
            read -r pgid _ < "$run/$id"
            docker exec "$container" kill -TERM -- "-$pgid" 2> /dev/null || true
            note "sent TERM to $id"
        fi
    done
}

down() {
    local i
    for i in "${!SERVICES[@]}"; do
        docker rm -f "$container-${SERVICES[$i]}" > /dev/null 2>&1 || true
    done
    docker rm -f "$container" > /dev/null 2>&1 || true
    docker images -q "rb/$project" | sort -u | xargs -r docker rmi -f > /dev/null
    rm -f "$home"/.rb-setup-*
    if [ "${1:-}" = purge ]; then
        rm -rf -- "$dir"
        note "removed $dir"
    fi
}

case "$command" in
    # Hold the project lock while stdin stays open.
    lock)
        exec 9> "$dir/.rb-lock"
        if ! flock -n 9; then
            note "waiting for another rb of $project"
            flock 9
        fi
        echo locked
        exec cat > /dev/null ;;
    # Server clock, git fingerprint and manifest of the last sync.
    state)
        date +%s.%N
        cat "$dir/.rb-git-fingerprint" 2> /dev/null || true
        echo
        cat "$dir/.rb-manifest" 2> /dev/null || true ;;
    # The tree as git on the server sees it, for `rb sync --full'.
    list)
        git -C "$src" ls-files -z --cached --others --exclude-standard \
            2> /dev/null || true ;;
    delete) delete_paths ;;
    commit)
        printf '%s' "$1" > "$dir/.rb-git-fingerprint.tmp"
        mv "$dir/.rb-git-fingerprint.tmp" "$dir/.rb-git-fingerprint"
        cat > "$dir/.rb-manifest.tmp"
        mv "$dir/.rb-manifest.tmp" "$dir/.rb-manifest" ;;
    ensure) ensure "$@" ;;
    # Started by ensure_images, detached; holds the images lock.
    images) fetch_images ;;
    exec)
        mode=$1 workdir=$2 id=$3
        shift 3
        flags=(-i)
        [ "$mode" = tty ] && flags=(-it)
        exec docker exec "${flags[@]}" -w "$workdir" "$container" \
             "$RB_HOME/.rb/rb-wrap" "$id" "$mode" "$@" ;;
    fetch) fetch "$@" ;;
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
