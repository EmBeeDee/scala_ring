#!/bin/zsh
# screen.sh PLAN SECS: short search on one bobs-only plan from its best starting course, aiming for CompLib's score and the key runs
cd /tmp/atw23/search/fast/bo
nice -n 5 ../atw8 plan=../q0/$1.plan starts=1 seed=1 secs=$2 delight=1 maxpair=12 names=../named.txt wn=1 threads=1 temps=12 pv1=0.8 pc1=6.5 wm=0.1 wt=0.5 wr=0.6 out=s-$1.out > s-$1.log 2>&1
