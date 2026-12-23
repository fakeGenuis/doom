#!/bin/sh
# Sync the given mail accounts and keep the latest log for each.
if [ "$#" -eq 0 ]; then
    printf 'Usage: %s ACCOUNT [ACCOUNT ...]\n' "$0" >&2
    exit 2
fi
umask 077
state_dir="${XDG_STATE_HOME:-$HOME/.local/state}/mail"
log_dir="$state_dir/sync"
mkdir -p "$log_dir" || exit 1
exec 9>"$state_dir/mail-sync.lock"
if ! flock -n 9; then
    printf 'Mail sync is already running; skipping this update.\n'
    exit 0
fi
status=0
for account in "$@"; do
    log="$log_dir/$account.log"
    timeout 120s mbsync -c "$HOME/.config/isync/$account-mbsyncrc" -a >"$log" 2>&1
    result=$?
    printf '\n[%s] exit=%s; log=%s\n' "$account" "$result" "$log"
    cat "$log"
    [ "$result" -eq 0 ] || status=1
done
exit "$status"
