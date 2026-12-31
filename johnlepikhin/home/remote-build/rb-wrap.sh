#!/bin/sh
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

# rb-wrap ID MODE COMMAND [ARG]... -- run COMMAND for rb inside the container.
#
# The command's process group is recorded in $RB_RUN/run/ID, which is
# what `rb ps' and `rb kill' read.
#
# With $RB_JOBS, the commands of all containers take their cargo jobs from one
# GNU make jobserver with that many tokens, a FIFO in /run/rb,
# which they share.
#
# MODE "tty": the command takes over the terminal; Ctrl-C reaches it
# through the pty.
#
# MODE "watch": no terminal.  docker exec does not kill a command whose
# client went away, so rb writes a newline to our stdin every few seconds
# instead, and the command, in a session of its own with stdin from
# /dev/null, is killed once that heartbeat stops: on EOF when rb or ssh
# exits, or after a silence when the connection drops without closing.
#
# MODE "detach": no client at all.  The output goes to $RB_RUN/log/ID.log and
# the exit code to $RB_RUN/log/ID.exit, for `rb attach'.

id=$1
mode=$2
shift 2

# An rb older than this script does not set it.
: "${RB_RUN:=$HOME/.rb}"
run="$RB_RUN/run"
mkdir -p "$run"

# Hold the jobserver open on descriptor 8 and a shared lock on 7 for as long
# as this script runs.  The kernel drops the tokens with the last holder, so
# the first command after an idle time puts them in; that also brings back
# tokens lost with killed builds.  Commands must not inherit the descriptors:
# a daemon left behind by a build would hold them forever.
join_jobserver() {
    fifo=/run/rb/jobs
    exec 9>> "$fifo.guard" 7>> "$fifo.users"
    flock 9
    if flock -n 7; then
        rm -f "$fifo"
        mkfifo "$fifo"
        exec 8<> "$fifo"
        head -c "$RB_JOBS" /dev/zero | tr '\0' '+' >&8
    else
        exec 8<> "$fifo"
    fi
    # Cannot block: whoever holds the lock now holds it shared.
    flock -s 7
    exec 9>&-
}
if [ -n "$RB_JOBS" ]; then
    join_jobserver
else
    exec 7> /dev/null 8> /dev/null
fi

if [ "$mode" = tty ]; then
    echo "$$ $(date +%s) $*" > "$run/$id"
    [ -n "$RB_JOBS" ] || exec "$@" 7>&- 8>&-
    # Ctrl-C is for the command; this shell stays to hold the jobserver.
    trap : INT QUIT
    "$@" 7>&- 8>&-
    status=$?
    rm -f "$run/$id"
    exit "$status"
fi

if [ "$mode" = detach ]; then
    log="$RB_RUN/log/$id"
    setsid "$@" < /dev/null > "$log.log" 2>&1 7>&- 8>&- &
    pgid=$!
    echo "$pgid $(date +%s) $*" > "$run/$id"
    wait "$pgid"
    echo $? > "$log.tmp"
    mv "$log.tmp" "$log.exit"
    rm -f "$run/$id"
    exit
fi

# Asynchronous lists of a non-interactive shell read /dev/null, so the
# heartbeat is kept on descriptor 3 for the watcher.
exec 3<&0

# A background job of a non-interactive shell is no group leader, so
# setsid(1) calls setsid() without forking: the PID is the process group.
setsid "$@" < /dev/null 3<&- 7>&- 8>&- &
pgid=$!
echo "$pgid $(date +%s) $*" > "$run/$id"

(
    while timeout 30 sh -c 'IFS= read -r _' <&3; do :; done
    # The group, or the process alone if it has not called setsid() yet.
    kill -TERM -- "-$pgid" 2> /dev/null || kill -TERM "$pgid" 2> /dev/null \
        || exit 0
    sleep 10
    kill -KILL -- "-$pgid" 2> /dev/null || kill -KILL "$pgid" 2> /dev/null
) > /dev/null 2>&1 7>&- 8>&- &
watcher=$!
exec 3<&-

wait "$pgid"
status=$?
kill "$watcher" 2> /dev/null
rm -f "$run/$id"
exit "$status"
