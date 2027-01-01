#!/bin/zsh
# run23.sh VERSION SEED SECS OUT: search methods for one version of the 23-method plan, aiming for CompLib's score and the key runs
cd /tmp/atw23/search/fast/cl500
nice -n 5 caffeinate -i ../atw8 plan=../c3/$1.plan start=$(cat ../c3/$1.start) seed=$2 secs=$3 delight=1 maxpair=12 names=../named.txt wn=1 threads=1 temps=12 pv1=0.8 pc1=6.5 wm=0.1 wt=0.5 wr=0.6 out=$4.out > $4.log 2>&1
