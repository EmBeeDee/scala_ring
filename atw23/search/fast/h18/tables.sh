#!/bin/zsh
# tables.sh LIST:N:DIR ...: prepare each plan, work out its music table with two threads, and rank its arrangements
cd /tmp/atw23/search/fast
for a in $@; do
  f=(${(s.:.)a}); s=$SECONDS
  python3 prep18.py $f[1] $f[2] $f[3] && ./table18.sh $f[3] 2 && python3 rank18.py $f[3] 9 4 > $f[3]/rank.log; echo "$a $((SECONDS-s)) s"; cat $f[3]/rank.log
done
