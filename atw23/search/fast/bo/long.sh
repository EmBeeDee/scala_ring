#!/bin/zsh
# long.sh PLAN START SEED SECS OUT: long search on one bobs-only plan, aiming for CompLib's score and the key runs
cd /tmp/atw23/search/fast/bo
nice -n 5 caffeinate -i ../atw8 plan=../q0/$1.plan start=$2 seed=$3 secs=$4 delight=1 maxpair=12 names=../named.txt wn=1 threads=1 temps=12 pv1=0.8 pc1=6.5 wm=0.1 wt=0.5 wr=0.6 out=$5.out > $5.log 2>&1
