#!/bin/zsh
# run.sh SECS LIMITMB SEED...: one hunt for each seed, always from the right folder; any that goes over the memory limit is stopped
cd /tmp/atw23/search/fast || exit 1
secs=$1; lim=$2; shift 2; pids=()
for s in $@; do nice -n 10 ./h18/hunt $secs 1 $s h18/h$s.txt 0 2 1 1 150000 24 > h18/h$s.log 2>&1 & pids+=($!); done
while :; do n=0; for p in $pids; do m=$(ps -o rss= -p $p | tr -d ' '); [[ -z $m ]] && continue; n=$((n+1)); if (( m > lim*1024 )); then kill $p; echo "stopped hunt $p at $((m/1024)) MB"; fi; done; (( n )) || break; sleep 2; done
wait; date; for s in $@; do echo "seed $s: $(cat h18/h$s.txt 2>/dev/null | wc -l | tr -d ' ') plans | $(tail -1 h18/h$s.log | cut -c1-420)"; done
