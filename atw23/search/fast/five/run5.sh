#!/bin/zsh
# run5.sh SECS LIMITMB NAME:SIZES:EIGHTHS:PAIRS:OTHERSIGN:STEPS...: one five-group hunt for each setting; any that goes over the memory limit is stopped
cd /tmp/atw23/search/fast || exit 1
secs=$1; lim=$2; shift 2; pids=(); seed=500
for a in $@; do IFS=: read n z e k o s <<< "$a"; seed=$((seed+1)); nice -n 10 ./five/hunt5 $secs 1 $seed five/${n}.txt $z $e $k $o $s 24 > five/${n}.log 2>&1 & pids+=($!); done
while :; do n=0; for p in $pids; do m=$(ps -o rss= -p $p | tr -d ' '); [[ -z $m ]] && continue; n=$((n+1)); if (( m > lim*1024 )); then kill $p; echo "stopped hunt $p at $((m/1024)) MB"; fi; done; (( n )) || break; sleep 2; done
wait; date; for a in $@; do n=${a%%:*}; echo "$a: $(cat five/${n}.txt 2>/dev/null | wc -l | tr -d ' ') plans | $(tail -1 five/${n}.log | cut -c1-420)"; done
