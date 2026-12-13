#!/bin/bash
# CI-only debug: stacks.sh <label>
# Backtraces of postgres backends using >50% CPU (instant or lifetime) or active in
# pg_stat_activity, plus client tools (psql, pg_dump*, pg_restore, sqlcmd) and java (jstack).
label=$1
D=$HOME/dbg; f="$D/stacks-$label-$(date -u +%H%M%S).txt"
export PATH=$HOME/psqltarget/bin:$HOME/psqlsource/bin:$PATH
{
echo "### stacks $label at $(date -u +%FT%TZ)"
ps -eo pid,ppid,etime,pcpu,stat,args --sort=-pcpu | cut -c1-400 | head -60
hot=$(top -b -n 2 -d 3 -w 512 | awk '/^top -/{n++} n==2 && $1 ~ /^[0-9]+$/ && $9+0 > 50 {print $1}')
life=$(ps -eo pid,pcpu,args | awk '$3 ~ /^postgres/ && $2+0 > 50 {print $1}')
act=$(PGOPTIONS='-c statement_timeout=20s' timeout 30 psql -h localhost -U runner -d postgres -At \
      -c "select pid from pg_stat_activity where state <> 'idle' and pid <> pg_backend_pid() and backend_type = 'client backend'" 2>/dev/null)
clients=$(pgrep -x 'psql|pg_dump|pg_dumpall|pg_restore|sqlcmd')
javas=$(pgrep -x java)
echo "hot(top)=$hot life=$life active=$act clients=$clients java=$javas"
for p in $(echo $hot $life $act $clients | tr ' ' '\n' | sort -un | head -12); do
  [ -d /proc/$p ] || continue
  echo; echo "===== pid $p: $(ps -o pid,etime,pcpu,stat,args -p $p | tail -1 | cut -c1-400)"
  sudo timeout 120 gdb -p "$p" -batch -ex 'thread apply all bt' 2>&1 | grep -v '^\[New LWP\|^warning:' \
    || sudo timeout 60 eu-stack -p "$p" 2>&1
done
for p in $javas; do
  echo; echo "===== java $p: $(ps -o pid,etime,pcpu,args -p $p | tail -1 | cut -c1-300)"
  timeout 60 jstack "$p" 2>&1 | head -400
done
} > "$f" 2>&1
echo "$(date -u +%FT%TZ) STACKS $label -> $(basename "$f")" >> "$D/timeline.txt"
