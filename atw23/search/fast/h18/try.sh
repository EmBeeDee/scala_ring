#!/bin/zsh
# try.sh DIR PLAN SEED SECS OUT: method search on one plan, with the settings of the last long runs; methods after an 18 lead end may not open with 8ths place
cd /tmp/atw23/search/fast/h18
for f in rowmusic.txt ../named.txt $1/$2.plan $1/$2.start $1/$2.txt; do [[ -s $f ]] || { echo "missing $f"; exit 1; }; done
no8=$(python3 ../follow.py $1/$2.txt); [[ -n $no8 ]] || { echo "no letters follow the 18 lead ends"; exit 1; }; echo "$1 $2 after an 18 lead end: $no8"
nice -n 5 caffeinate -i ../atw8 plan=$1/$2.plan start=$(<$1/$2.start) seed=$3 secs=$4 no8=$no8 delight=1 maxpair=12 names=../named.txt wn=1 threads=1 temps=12 pv1=0.8 pc1=6.5 wm=0.1 wt=0.5 wr=0.6 out=$5.out > $5.log 2>&1
