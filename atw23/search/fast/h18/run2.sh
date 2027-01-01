#!/bin/zsh
# run2.sh SECS LIMITMB SEED:WHOLE:PAIRS:OTHERSIGN:STEPS...: one hunt for each setting, always from the right folder; any that goes over the memory limit is stopped
cd /tmp/atw23/search/fast || exit 1
secs=$1; lim=$2; shift 2; pids=()
for a in $@; do IFS=: read s wh pairs other steps <<< "$a"; nice -n 10 ./h18/hunt $secs 1 $s h18/h${s}.txt $wh 2 $pairs $other $steps 24 > h18/h${s}.log 2>&1 & pids+=($!); done
while :; do n=0; for p in $pids; do m=$(ps -o rss= -p $p | tr -d ' '); [[ -z $m ]] && continue; n=$((n+1)); if (( m > lim*1024 )); then kill $p; echo "stopped hunt $p at $((m/1024)) MB"; fi; done; (( n )) || break; sleep 2; done
wait; date; for a in $@; do s=${a%%:*}; echo "$a: $(cat h18/h${s}.txt 2>/dev/null | wc -l | tr -d ' ') plans | $(tail -1 h18/h${s}.log | cut -c1-420)"; done
