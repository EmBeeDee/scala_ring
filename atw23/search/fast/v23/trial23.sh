#!/bin/zsh
# trial23.sh SECS SEED VERSION...: short method trials of versions of the 23-method plans, four at once, with the settings of the last long runs
cd /tmp/atw23/search/fast/v23
secs=$1; seed=$2; shift 2
one() { nice -n 5 caffeinate -i ../atw8 plan=$1.plan start=$(<$1.start) seed=$2 secs=$3 delight=1 maxpair=12 names=../named.txt wn=1 threads=1 temps=12 pv1=0.8 pc1=6.5 wm=0.1 wt=0.5 wr=0.6 out=T$2-$1.out > T$2-$1.log 2>&1; }
integer n=0
for v in $@; do one $v $seed $secs & (( ++n % 4 )) || wait; done; wait
