#!/bin/zsh
cd /tmp/atw23/search/fast
for i in $(seq $1 $2); do python3 plan2txt.py "$(cat v/a$i.txt)" > v/a$i.plan && echo "a$i $(./atw plan=v/a$i.plan delight=1 maxpair=12 secs=1 threads=2 out=/dev/null | grep -E '^starts|after|NO METH' | tr '\n' ' ')" >> v/proxy.log; done
