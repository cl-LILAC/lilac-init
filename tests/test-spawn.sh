#!/bin/sh
# Tests for c/lilac_spawn.c, the lilac-spawn exec trampoline.
#
# Builds the trampoline twice into a temp dir (once using close_range(2), once
# forced onto the /proc/self/fd fallback) and runs the same suite against both.
# Needs: cc, mkfifo, timeout. The privilege-drop tests also need root or a
# working `unshare --map-root-user --map-auto`; they are skipped otherwise.

set -u
export LC_ALL=C

ROOT=$(cd "$(dirname "$0")/.." && pwd -P)
SRC=$ROOT/c/lilac_spawn.c
CC=${CC:-cc}
CFLAGS=${CFLAGS:--std=c11 -O2 -Wall -Wextra -Werror -D_GNU_SOURCE}
DEFAULT_PATH=/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin

for tool in "$CC" mkfifo timeout; do
    command -v "$tool" >/dev/null 2>&1 || { echo "test-spawn: missing tool: $tool" >&2; exit 1; }
done

T=$(mktemp -d "${TMPDIR:-/tmp}/lilac-spawn-test.XXXXXX") || exit 1
T=$(cd "$T" && pwd -P)
trap 'rm -rf "$T"' EXIT
trap 'exit 130' INT TERM

# shellcheck disable=SC2086  # CFLAGS is a word list
$CC $CFLAGS "$SRC" -o "$T/lilac-spawn" || { echo "test-spawn: build failed" >&2; exit 1; }
# shellcheck disable=SC2086
$CC $CFLAGS -DLILAC_SPAWN_NO_CLOSE_RANGE "$SRC" -o "$T/lilac-spawn-procfd" ||
    { echo "test-spawn: fallback build failed" >&2; exit 1; }

n=0 failed=0 skipped=0 label=

check() { # check DESCRIPTION EXPECTED ACTUAL
    n=$((n + 1))
    if [ "$2" = "$3" ]; then
        echo "ok $n - [$label] $1"
    else
        failed=$((failed + 1))
        echo "not ok $n - [$label] $1"
        echo "#   expected: $2"
        echo "#   actual:   $3"
    fi
}

check_has() { # check_has DESCRIPTION NEEDLE HAYSTACK
    case $3 in
        *"$2"*) check "$1" yes yes ;;
        *) check "$1" "text containing: $2" "$3" ;;
    esac
}

skip() { # skip DESCRIPTION REASON
    n=$((n + 1)) skipped=$((skipped + 1))
    echo "ok $n - [$label] $1 # SKIP $2"
}

rc() { "$@" >/dev/null 2>&1; echo $?; }             # exit status only
sorted() { tr ' ' '\n' | sort -n | tr '\n' ' '; }   # normalise an id list

mkdir "$T/dir" "$T/cg"
echo content >"$T/file"
mkfifo "$T/notify.fifo" "$T/dead.fifo"

# Which of fds 3..9 are open in the final program.
OPEN_FDS='for f in 3 4 5 6 7 8 9; do [ -e /proc/self/fd/$f ] && printf "%s " "$f"; done'
SESSION='read -r pid comm st ppid pgrp sid rest </proc/self/stat
         [ "$pid" = "$sid" ] && echo leader || echo member'

suite() { # suite BINARY LABEL
    SPAWN=$1 label=$2

    # --- basic exec, argv passthrough, exit codes --------------------------
    check "argv passes through untouched" "[a][b c][][--][--env][X=1]" \
        "$("$SPAWN" -- sh -c 'for a; do printf "[%s]" "$a"; done' sh a "b c" "" -- --env X=1)"
    check "program is found on PATH" "hi" "$("$SPAWN" -- echo hi)"
    check "child exit status is preserved" 42 "$(rc "$SPAWN" -- sh -c 'exit 42')"
    check "exit 127 when the program does not exist (path)" 127 "$(rc "$SPAWN" -- /nonexistent/prog)"
    check "exit 127 when the program does not exist (PATH search)" 127 \
        "$(rc "$SPAWN" -- lilac-no-such-program-xyz)"
    check "exit 126 when the program is not executable" 126 "$(rc "$SPAWN" -- "$T/file")"
    check_has "exec failure names the program on stderr" "lilac-spawn: cannot exec /nonexistent/prog" \
        "$("$SPAWN" -- /nonexistent/prog 2>&1)"
    check "exit 125 with no arguments" 125 "$(rc "$SPAWN")"
    check "exit 125 when '--' is missing" 125 "$(rc "$SPAWN" --setsid)"
    check "exit 125 when no program follows '--'" 125 "$(rc "$SPAWN" --setsid --)"
    check "exit 125 on an unknown option" 125 "$(rc "$SPAWN" --bogus -- true)"
    check "exit 125 on a positional before '--'" 125 "$(rc "$SPAWN" true)"
    check "exit 125 when an option lacks its argument" 125 "$(rc "$SPAWN" --chdir)"
    check_has "bad arguments are explained on stderr" "lilac-spawn: unknown option '--bogus'" \
        "$("$SPAWN" --bogus -- true 2>&1)"

    # --- --chdir -----------------------------------------------------------
    check "--chdir changes the working directory" "$T/dir" "$("$SPAWN" --chdir "$T/dir" -- pwd -P)"
    check "exit 125 when --chdir fails" 125 "$(rc "$SPAWN" --chdir "$T/missing" -- true)"

    # --- --env / --clear-env -----------------------------------------------
    check "--env sets and overrides variables" "inner a=b keep" \
        "$(FOO=outer KEPT=keep "$SPAWN" --env FOO=inner --env BAR=a=b -- sh -c 'echo "$FOO $BAR $KEPT"')"
    check "--env accepts an empty value" "set:" \
        "$("$SPAWN" --env EMPTY= -- sh -c 'echo "${EMPTY+set}:$EMPTY"')"
    check "--clear-env leaves only the default PATH" "PATH=$DEFAULT_PATH" \
        "$(FOO=outer "$SPAWN" --clear-env -- env)"
    check "--clear-env keeps an explicit --env PATH" "PATH=/usr/bin:/bin X=1 " \
        "$("$SPAWN" --clear-env --env X=1 --env PATH=/usr/bin:/bin -- env | sort | tr '\n' ' ')"
    check "--env given before --clear-env still applies" "PATH=$DEFAULT_PATH X=1 " \
        "$("$SPAWN" --env X=1 --clear-env -- env | sort | tr '\n' ' ')"
    check "exit 125 when --env has no '='" 125 "$(rc "$SPAWN" --env NOEQUALS -- true)"
    check "exit 125 when --env has an empty key" 125 "$(rc "$SPAWN" --env =value -- true)"
    many="" k=0
    while [ "$k" -lt 128 ]; do many="$many --env K$k=v$k" k=$((k + 1)); done
    # shellcheck disable=SC2086  # deliberate word splitting
    check "128 --env entries are all applied" "v0 v127" "$("$SPAWN" $many -- sh -c 'echo "$K0 $K127"')"
    # shellcheck disable=SC2086
    check "exit 125 on a 129th --env entry" 125 "$(rc "$SPAWN" $many --env X=1 -- true)"

    # --- --setsid ----------------------------------------------------------
    check "control: a plain child is not a session leader" member "$("$SPAWN" -- sh -c "$SESSION")"
    check "--setsid makes the child a session leader" leader "$("$SPAWN" --setsid -- sh -c "$SESSION")"

    # --- stdio: --null-stdin / --tty ---------------------------------------
    check "control: stdin is inherited by default" data "$(printf data | "$SPAWN" -- cat)"
    check "--null-stdin gives the child an empty stdin" "" "$(printf data | "$SPAWN" --null-stdin -- cat)"
    check "--null-stdin puts /dev/null on fd 0" /dev/null \
        "$("$SPAWN" --null-stdin -- readlink /proc/self/fd/0)"
    # The child's stdout is /dev/null here, so it reports through a file; it
    # inspects the shell's own fds ($$), which the redirection leaves alone.
    "$SPAWN" --tty /dev/null --null-stdin -- sh -c \
        'readlink /proc/$$/fd/0 /proc/$$/fd/1 /proc/$$/fd/2 >"$0"' "$T/tty.out"
    check "--tty puts the device on fds 0, 1 and 2 (and beats --null-stdin)" \
        "/dev/null /dev/null /dev/null " "$(tr '\n' ' ' <"$T/tty.out")"
    check "exit 125 when --tty cannot be opened" 125 "$(rc "$SPAWN" --tty "$T/missing" -- true)"

    # --- inherited fds -----------------------------------------------------
    leaked="$(sh -c "$OPEN_FDS" 3<"$T/file" 5<"$T/file" 9<"$T/file")"
    check "control: extra fds leak without the trampoline" yes \
        "$(for f in 3 5 9; do case " $leaked " in *" $f "*) ;; *) echo "missing:$f($leaked)"; exit 0 ;; esac; done; echo yes)"
    check "inherited fds above 2 are closed" "" \
        "$("$SPAWN" -- sh -c "$OPEN_FDS" 3<"$T/file" 5<"$T/file" 9<"$T/file")"

    # --- --notify-fifo -----------------------------------------------------
    exec 8<>"$T/notify.fifo" # stands in for PID 1 holding the read end
    check "--notify-fifo exports LILAC_NOTIFY_FD=3" 3 \
        "$("$SPAWN" --notify-fifo "$T/notify.fifo" -- sh -c \
            'echo "$LILAC_NOTIFY_FD"; printf "ready\n" >&"$LILAC_NOTIFY_FD"')"
    check "the reader receives 'ready' from the child" ready "$(timeout 5 head -n 1 <&8)"
    check "only fd 3 survives next to the notify fifo" "3 " \
        "$("$SPAWN" --notify-fifo "$T/notify.fifo" -- sh -c "$OPEN_FDS" 4<"$T/file" 9<"$T/file")"
    check "the fifo replaces an inherited fd 3" "$T/notify.fifo" \
        "$("$SPAWN" --notify-fifo "$T/notify.fifo" -- sh -c \
            'readlink /proc/self/fd/3; echo moved >&3' 3<"$T/file" 4<"$T/file")"
    check "the reader receives data written through the moved fd" moved "$(timeout 5 head -n 1 <&8)"
    check "--env cannot be clobbered by the notify default" 7 \
        "$("$SPAWN" --notify-fifo "$T/notify.fifo" --env LILAC_NOTIFY_FD=7 -- sh -c 'echo "$LILAC_NOTIFY_FD"')"
    check "a stale LILAC_NOTIFY_FD is dropped without --notify-fifo" unset \
        "$(LILAC_NOTIFY_FD=3 "$SPAWN" -- sh -c 'echo "${LILAC_NOTIFY_FD-unset}"')"
    check "exit 125 (no hang) when the fifo has no reader" 125 \
        "$(rc timeout 5 "$SPAWN" --notify-fifo "$T/dead.fifo" -- true)"
    check "exit 125 when the fifo does not exist" 125 "$(rc "$SPAWN" --notify-fifo "$T/missing" -- true)"

    # --- --cgroup ----------------------------------------------------------
    : >"$T/cg/cgroup.procs"
    pid=$("$SPAWN" --cgroup "$T/cg" -- sh -c 'echo $$')
    check "--cgroup writes the child's own pid (exec in place)" "$pid" "$(cat "$T/cg/cgroup.procs")"
    check "exit 125 when the cgroup cannot be joined" 125 "$(rc "$SPAWN" --cgroup "$T/missing" -- true)"
    check_has "cgroup failure is explained on stderr" "lilac-spawn: cannot join cgroup $T/missing" \
        "$("$SPAWN" --cgroup "$T/missing" -- true 2>&1)"
    check "--cgroup-optional continues past a missing cgroup" ran \
        "$("$SPAWN" --cgroup "$T/missing" --cgroup-optional -- echo ran 2>/dev/null)"
    check_has "--cgroup-optional still warns" "ignored" \
        "$("$SPAWN" --cgroup-optional --cgroup "$T/missing" -- true 2>&1)"

    # --- --user / --group --------------------------------------------------
    check "exit 125 on an unknown user" 125 "$(rc "$SPAWN" --user lilac-no-such-user -- true)"
    check "exit 125 on an unknown group" 125 "$(rc "$SPAWN" --group lilac-no-such-group -- true)"
    check "exit 125 on an out-of-range uid" 125 "$(rc "$SPAWN" --user 4294967295 --group 0 -- true)"
    if [ "$(id -u)" -ne 0 ]; then
        check "exit 125 when an unprivileged caller asks for --user" 125 "$(rc "$SPAWN" --user root -- true)"
    fi
    privilege_drop
    exec 8<&-
}

# Privilege drop needs real or user-namespace root. PRIV is the wrapper.
PRIV= PRIV_SKIP=
U=$(getent passwd 2>/dev/null | awk -F: '$3 > 0 && $3 < 1000 { print $1; exit }')
NOID=4242
while getent passwd "$NOID" >/dev/null 2>&1 || getent group "$NOID" >/dev/null 2>&1; do
    NOID=$((NOID + 1))
done
if [ -z "$U" ]; then
    PRIV_SKIP="no system account in passwd to drop to"
elif [ "$(id -u)" -ne 0 ]; then
    PRIV="unshare --map-root-user --map-auto --"
    $PRIV setpriv --reuid "$(id -u "$U")" --regid "$(id -g "$U")" --clear-groups true 2>/dev/null ||
        PRIV_SKIP="not root and no usable 'unshare --map-root-user --map-auto'"
fi

privilege_drop() {
    if [ -n "$PRIV_SKIP" ]; then
        skip "privilege drop (--user/--group)" "$PRIV_SKIP"
        return
    fi
    home=$(getent passwd "$U" | cut -d: -f6)

    # shellcheck disable=SC2086  # PRIV is a word list, empty when already root
    {
        check "--user NAME: uid, gid and supplementary groups" \
            "$(id -u "$U"):$(id -g "$U"):$(id -G "$U" | sorted)" \
            "$($PRIV "$SPAWN" --user "$U" -- sh -c 'echo "$(id -u):$(id -g):$(id -G)"' |
                { IFS=: read -r u g gs; echo "$u:$g:$(echo "$gs" | sorted)"; })"
        check "--user sets USER, LOGNAME and HOME" "HOME=$home LOGNAME=$U PATH=$DEFAULT_PATH USER=$U " \
            "$($PRIV "$SPAWN" --clear-env --user "$U" -- env | sort | tr '\n' ' ')"
        check "--env overrides the passwd defaults" "/explicit $U" \
            "$($PRIV "$SPAWN" --user "$U" --env HOME=/explicit -- sh -c 'echo "$HOME $USER"')"
        check "--user UID resolves through passwd too" "$(id -u "$U"):$U" \
            "$($PRIV "$SPAWN" --user "$(id -u "$U")" -- sh -c 'echo "$(id -u):$USER"')"
        check "--user NAME --group GID overrides the primary group" "$(id -u "$U"):$NOID" \
            "$($PRIV "$SPAWN" --group "$NOID" --user "$U" -- sh -c 'echo "$(id -u):$(id -g)"')"
        check "numeric uid and gid without passwd entries, groups cleared" "$NOID:$NOID:$NOID" \
            "$($PRIV "$SPAWN" --user "$NOID" --group "$NOID" -- sh -c 'echo "$(id -u):$(id -g):$(id -G)"')"
        check "exit 125 for a uid without passwd entry and no --group" 125 \
            "$(rc $PRIV "$SPAWN" --user "$NOID" -- true)"
        check "--group alone keeps the uid and clears groups" "0:$NOID:$NOID" \
            "$($PRIV "$SPAWN" --group "$NOID" -- sh -c 'echo "$(id -u):$(id -g):$(id -G)"')"
        check "the dropped user cannot regain root" denied \
            "$($PRIV "$SPAWN" --user "$U" -- sh -c 'setpriv --reuid 0 true 2>/dev/null && echo root || echo denied')"

        # $T is mode 0700 and not the dropped user's, so each of these only
        # works if the trampoline acts before it changes uid.
        check "control: the dropped user cannot read the test dir" denied \
            "$($PRIV "$SPAWN" --user "$U" -- sh -c 'cat "$0" 2>/dev/null || echo denied' "$T/file")"
        : >"$T/cg/cgroup.procs"
        pid=$($PRIV "$SPAWN" --cgroup "$T/cg" --user "$U" -- sh -c 'echo $$')
        check "--cgroup is joined before the drop" "$pid" "$(cat "$T/cg/cgroup.procs")"
        check "--chdir happens before the drop" 0 "$(rc $PRIV "$SPAWN" --chdir "$T/dir" --user "$U" -- true)"
        check "--notify-fifo is opened before the drop" 3 \
            "$($PRIV "$SPAWN" --notify-fifo "$T/notify.fifo" --user "$U" -- sh -c \
                'echo "$LILAC_NOTIFY_FD"; echo dropped >&"$LILAC_NOTIFY_FD"')"
        check "the reader hears from the unprivileged child" dropped "$(timeout 5 head -n 1 <&8)"
        check "inherited fds are closed when dropping privileges" "" \
            "$($PRIV "$SPAWN" --user "$U" -- sh -c "$OPEN_FDS" 3<"$T/file" 9<"$T/file")"
    }
}

suite "$T/lilac-spawn" "close_range"
suite "$T/lilac-spawn-procfd" "procfd fallback"

echo "# $n checks: $((n - failed - skipped)) passed, $failed failed, $skipped skipped"
[ "$failed" -eq 0 ]
