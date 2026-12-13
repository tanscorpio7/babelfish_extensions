#!/bin/bash
# CI-only debug wrapper: run.sh <name> <cmd...>
# Logs start/end to ~/dbg/timeline.txt, runs the command under timeout,
# sends stdout/stderr to ~/dbg/out/<name>.{out,err} (stdout to $DBG_STDOUT if set),
# and takes stacks shortly before the timeout fires.
name=$1; shift
D=$HOME/dbg; mkdir -p "$D/out"
ts() { date -u +%Y-%m-%dT%H:%M:%SZ; }
s=$(date +%s)
echo "$(ts) START $name :: $*" | sed 's/PGPASSWORD=[^ ]*/PGPASSWORD=***/g; s/-P [^ ]*/-P ***/g' >> "$D/timeline.txt"
out=${DBG_STDOUT:-$D/out/$name.out}
( sleep "${DBG_STACK_AFTER:-2640}"; bash "$D/bin/stacks.sh" "pretimeout-$name" ) &
w=$!
set +e
timeout --kill-after=60s "${DBG_TIMEOUT:-45m}" "$@" > "$out" 2> "$D/out/$name.err"
rc=$?
pkill -P "$w" 2>/dev/null; kill "$w" 2>/dev/null
[ -n "$DBG_STDOUT" ] && cp "$DBG_STDOUT" "$D/out/$name.out"
echo "$(ts) END $name rc=$rc dur=$(( $(date +%s) - s ))s" >> "$D/timeline.txt"
[ "$rc" -eq 124 ] && echo "$(ts) TIMEOUT $name" >> "$D/timeline.txt"
exit $rc
