#!/usr/bin/env bash
# Verify the installation guards of bin/tmux against a stand-in for brew.
#
# Each scenario builds a throwaway copy of the wrapper and the formula, a fake
# Homebrew prefix holding Homebrew's own tmux, and a brew script that records
# its calls and simulates installs.  The wrapper runs under script(1), so it
# has a terminal on stdin and stderr, as when typed at a prompt.  Nothing
# touches the real Homebrew installation.
#
# Usage: verify_tmux_wrapper.sh [WRAPPER]   (default: ../bin/tmux)
# Exit status: 0 when every scenario passes.

set -u
here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)
wrapper=$(cd "$(dirname "${1:-$here/../bin/tmux}")" && pwd -P)/$(basename "${1:-tmux}")
work=$(mktemp -d "${TMPDIR:-/tmp}/verify_tmux_wrapper.XXXXXX")
trap 'rm -rf "$work"' EXIT
failures=0

write_brew_stub() {
    cat > "$1" <<'EOF'
#!/usr/bin/env bash
p="$FAKE_PREFIX"
echo "$*" >> "$p/brew.log"
write_keg() {
    mkdir -p "$p/opt/tmux/bin"
    printf '{"source": {"tap": "%s"}}\n' "$1" > "$p/opt/tmux/INSTALL_RECEIPT.json"
    printf '#!/bin/sh\necho "%s tmux $*"\n' "$1" > "$p/opt/tmux/bin/tmux"
    chmod +x "$p/opt/tmux/bin/tmux"
}
case "$1" in
    --repository) echo "$p/repo" ;;
    trust) ;;
    list) [ -d "$p/opt/tmux" ] ;;
    uninstall) rm -rf "$p/opt/tmux" ;;
    install)
        sleep "${FAKE_BUILD_SECONDS:-2}"
        if [ "$2" = iamfirecracker/tap/tmux ]; then
            [ -n "${FAKE_BUILD_FAILS:-}" ] && exit 1
            write_keg iamfirecracker/tap
        else
            write_keg homebrew/core
        fi ;;
esac
EOF
    chmod +x "$1"
}

# Prepare a scenario directory with Homebrew's own tmux installed.
prepare() {
    local d="$work/$1"
    mkdir -p "$d/bin" "$d/homebrew-formulae" "$d/prefix/bin"
    cp "$wrapper" "$d/bin/tmux"
    echo '# formula' > "$d/homebrew-formulae/tmux.rb"
    touch -t 202601010000 "$d/homebrew-formulae/tmux.rb"
    write_brew_stub "$d/prefix/bin/brew"
    FAKE_PREFIX="$d/prefix" FAKE_BUILD_SECONDS=0 "$d/prefix/bin/brew" install tmux
    : > "$d/prefix/brew.log"
    echo "$d"
}

# Run the wrapper in directory $1 on a terminal; further arguments are
# VAR=value settings, then -- and the tmux arguments.
run_on_terminal() {
    local d="$1" settings=()
    shift
    while [ $# -gt 0 ] && [ "$1" != -- ]; do settings+=("$1"); shift; done
    shift
    env -i HOME="$HOME" PATH="$d/bin:/usr/bin:/bin" XDG_STATE_HOME="$d/state" \
        HOMEBREW_PREFIX="$d/prefix" FAKE_PREFIX="$d/prefix" "${settings[@]}" \
        script -q /dev/null bash "$d/bin/tmux" "$@" </dev/null
}

count() { grep -c -- "$2" "$1/prefix/brew.log"; }
receipt_tap() { sed -n 's/.*"tap": "\([^"]*\)".*/\1/p' "$1/prefix/opt/tmux/INSTALL_RECEIPT.json" 2>/dev/null; }

check() {
    local name="$1" expected="$2" observed="$3"
    if [ "$expected" = "$observed" ]; then
        echo "PASS  $name: $observed"
    else
        echo "FAIL  $name: expected '$expected', observed '$observed'"
        failures=$((failures + 1))
    fi
}

echo "1. inside tmux, four panes reach their prompt at once"
d=$(prepare inside_tmux)
for _ in 1 2 3 4; do
    run_on_terminal "$d" TMUX=/tmp/s,1,0 -- show-environment >/dev/null 2>&1 &
done
wait
check "brew calls" 0 "$(count "$d" .)"
check "installed tmux" homebrew/core "$(receipt_tap "$d")"

echo "2. the tap build fails; tmux runs three times from a terminal"
d=$(prepare failing_build)
for _ in 1 2 3; do
    run_on_terminal "$d" FAKE_BUILD_FAILS=1 FAKE_BUILD_SECONDS=0 -- -V >"$d/output" 2>&1
done
check "tap install attempts" 1 "$(count "$d" 'install iamfirecracker/tap/tmux')"
check "notice on the third run" 1 "$(grep -c 'failed before; remove' "$d/output")"
check "installed tmux" homebrew/core "$(receipt_tap "$d")"

echo "3. the formula changes after the failure; tmux runs again"
touch "$d/homebrew-formulae/tmux.rb"
: > "$d/prefix/brew.log"
run_on_terminal "$d" -- -V >"$d/output" 2>&1
check "tap install attempts" 1 "$(count "$d" 'install iamfirecracker/tap/tmux')"
check "installed tmux" iamfirecracker/tap "$(receipt_tap "$d")"
check "failure record removed" absent "$([ -e "$d/state/tmux-wrapper/installation.failed" ] && echo present || echo absent)"
check "runs the installed tmux" "iamfirecracker/tap tmux -V" "$(tr -d '\r' < "$d/output" | tail -1)"

echo "4. two terminals run tmux at once"
d=$(prepare concurrent)
run_on_terminal "$d" -- -V >"$d/first" 2>&1 &
sleep 0.5
run_on_terminal "$d" -- -V >"$d/second" 2>&1
wait
check "tap install attempts" 1 "$(count "$d" 'install iamfirecracker/tap/tmux')"
check "second reports the holder" 1 "$(grep -c 'is being installed by process' "$d/second")"

echo "5. a killed installation left its lock behind"
d=$(prepare stale_lock)
mkdir -p "$d/state/tmux-wrapper/installation.lock"
echo 999999 > "$d/state/tmux-wrapper/installation.lock/pid"
run_on_terminal "$d" -- -V >/dev/null 2>&1
check "tap install attempts" 1 "$(count "$d" 'install iamfirecracker/tap/tmux')"
check "lock released" absent "$([ -e "$d/state/tmux-wrapper/installation.lock" ] && echo present || echo absent)"

echo "6. SIGINT during the build"
d=$(prepare interrupted)
run_on_terminal "$d" FAKE_BUILD_SECONDS=5 -- -V >/dev/null 2>&1 &
sleep 1
holder=$(cat "$d/state/tmux-wrapper/installation.lock/pid" 2>/dev/null)
check "lock held during the build" yes "$([ -n "$holder" ] && kill -0 "$holder" 2>/dev/null && echo yes || echo no)"
[ -n "$holder" ] && kill -INT "$holder"
wait
check "lock released" absent "$([ -e "$d/state/tmux-wrapper/installation.lock" ] && echo present || echo absent)"

echo
if [ "$failures" -eq 0 ]; then echo "all scenarios pass"; else echo "$failures check(s) failed"; fi
[ "$failures" -eq 0 ]
