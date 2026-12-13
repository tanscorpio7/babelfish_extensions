#!/bin/bash
# CI-only debug watchdog for step 8. Every 5 min writes ~/dbg/snap-<time>.txt.
# Takes stacks at 40 min into step 8 and every 30 min after that. Stops on ~/dbg/STOP.
D=$HOME/dbg
start=$(cat "$D/step8-start.epoch")
next_stack=$((start + 2400))
export PATH=$HOME/psqltarget/bin:$HOME/psqlsource/bin:$PATH
q() { PGOPTIONS='-c statement_timeout=20s' timeout 30 psql -h localhost -U runner -d postgres -X -P pager=off "$@" 2>&1; }
while [ ! -e "$D/STOP" ] && [ $(( $(date +%s) - start )) -lt 23000 ]; do
  now=$(date -u +%H%M%S)
  {
    echo "### snap $(date -u +%FT%TZ) elapsed=$(( $(date +%s) - start ))s"
    echo "--- running postmasters"; ps -eo pid,etime,args | grep '[b]in/postgres'
    echo "--- ps"; ps -eo pid,ppid,etime,pcpu,stat,args --sort=-pcpu | cut -c1-400 | head -80
    echo "--- top"; top -b -n 1 -w 300 | head -30
    echo "--- free"; free -m
    echo "--- df"; df -h
    echo "--- pg_stat_activity"
    q -x -c "select now(), pid, usename, datname, application_name, backend_type, state, wait_event_type, wait_event,
             now()-backend_start as conn_age, now()-xact_start as xact_age, now()-query_start as query_age,
             backend_xid, backend_xmin, query from pg_stat_activity where pid <> pg_backend_pid() order by backend_type, pid"
    echo "--- pg_locks not granted"
    q -c "select l.*, a.query from pg_locks l left join pg_stat_activity a using (pid) where not l.granted"
    echo "--- pg_locks summary"
    q -c "select pid, locktype, mode, granted, count(*) from pg_locks group by 1,2,3,4 order by 5 desc limit 40"
    echo "--- blocking"
    q -c "select pid, pg_blocking_pids(pid), wait_event_type, wait_event, left(query,200) from pg_stat_activity where cardinality(pg_blocking_pids(pid)) > 0"
    echo "--- client file positions"
    for p in $(pgrep -x 'psql|pg_restore|pg_dump|pg_dumpall'); do
      echo "pid $p: $(ps -o etime,pcpu,args -p $p | tail -1 | sed 's/PGPASSWORD=[^ ]*/PGPASSWORD=***/' | cut -c1-400)"
      for fd in $(sudo ls /proc/$p/fd 2>/dev/null); do
        t=$(sudo readlink /proc/$p/fd/$fd)
        case "$t" in /home/runner/upgrade/*)
          pos=$(sudo awk '/^pos:/{print $2}' /proc/$p/fdinfo/$fd)
          sz=$(stat -c %s "$t" 2>/dev/null)
          ln=$(head -c "$pos" "$t" | wc -l); tot=$(wc -l < "$t")
          echo "  fd $fd $t pos=$pos/$sz line~$ln/$tot";;
        esac
      done
    done
    echo "--- active query line in dump files"
    q -At -c "select pid, left(regexp_replace(query, E'\n.*', '', 's'), 200) from pg_stat_activity
              where state = 'active' and application_name in ('psql', 'pg_restore') and pid <> pg_backend_pid()" |
    while IFS='|' read -r bp qt; do
      [ -z "$qt" ] && continue
      for f in /home/runner/upgrade/dump/*; do
        m=$(grep -n -m1 -F -- "$qt" "$f" 2>/dev/null | cut -d: -f1)
        [ -n "$m" ] && echo "backend $bp at $f:$m :: $qt"
      done
    done
  } > "$D/snap-$now.txt" 2>&1
  if [ "$(date +%s)" -ge "$next_stack" ]; then
    bash "$D/bin/stacks.sh" "t$(( ($(date +%s) - start) / 60 ))m"
    next_stack=$((next_stack + 1800))
  fi
  sleep 300
done
echo "$(date -u +%FT%TZ) watchdog exit" >> "$D/timeline.txt"
