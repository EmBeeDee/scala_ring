#!/bin/zsh
# screen2.sh DIR SECONDS SUFFIX OPTIONS PLAN...: anneals each plan in turn, three at a time, one thread each
cd /tmp/atw23/search/fast; d=$1; secs=$2; x=$3; opt=$4; shift 4
printf '%s\n' "$@" | xargs -P 3 -I{} zsh -c "nice -n 5 ./atw2 plan=$d/{}.plan threads=1 temps=10 start=\$(cat $d/{}.start) secs=$secs $opt out=$d/{}$x.out > $d/{}$x.log 2>&1"
