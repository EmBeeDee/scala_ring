#!/bin/zsh
# run.sh SECS SEED:ORDER:STEPS:PARTS...: waits for the two-18s hunt to end, then one irregular-plan search for each setting
cd /tmp/atw23/search/fast || exit 1
while pgrep -f "h18/hunt 7200" > /dev/null; do sleep 5; done
secs=$1; shift; date
for a in $@; do IFS=: read s g n k <<< "$a"; nice -n 10 ./irr/irr $secs $s $g $n $k 200000 irr/i${s}.txt 9.5 > irr/i${s}.log 2>&1 & done
wait; date; for a in $@; do s=${a%%:*}; echo "$a: $(cat irr/i${s}.txt 2>/dev/null | wc -l | tr -d ' ') plans | $(tail -1 irr/i${s}.log | cut -c1-300)"; done
