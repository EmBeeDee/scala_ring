#!/bin/zsh
# screen.sh SECONDS OPTIONS PLAN...: anneals each plan in turn, three at a time, one thread each
cd /tmp/atw23/search/fast; secs=$1; opt=$2; shift 2
printf '%s\n' "$@" | xargs -P 3 -I{} zsh -c "nice -n 5 ./atw2 plan=v/{}.plan threads=1 temps=10 start=\$(cat v/{}.start) secs=$secs $opt out=v/{}.out > v/{}.log 2>&1"
