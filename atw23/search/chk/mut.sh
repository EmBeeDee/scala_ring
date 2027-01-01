#!/bin/zsh
# usage: mut.sh: tests the tree as it stands, then with each bug on its own, in one copy so that only changed files are recompiled
S=/tmp/atw23/search; A=src/main/scala/net/snowtiger/spliced/atw/anneal
rsync -a --delete --exclude .git --exclude target /tmp/atw23/../ /tmp/atw23-build3/; cd /tmp/atw23-build3
touch $A/*.scala
run() { "/Applications/IntelliJ IDEA.app/Contents/plugins/maven/lib/maven3/bin/mvn" -o test "-Dtest=$2" -DfailIfNoTests=false > $S/chk/mut_$1.log 2>&1; echo "$1:"; grep "^Tests run.*[0-9]$\|^  [a-zA-Z]*(net\|ERROR.*error" $S/chk/mut_$1.log | cut -c1-150; }
run none 'AtwPlanTest,CompositionImproverTest'
python3 - <<'P'
p='src/main/scala/net/snowtiger/spliced/atw/anneal/AtwPlan.scala'; s=open(p).read(); a='piecesOfWork(leads.map(_.letter).zip(leadHeads))==letters.size*49'; assert s.count(a)==1; open(p,'w').write(s.replace(a,'leads.size>0'))
p='src/main/scala/net/snowtiger/spliced/atw/anneal/BestRefill.scala'; s=open(p).read(); a='others+values(i)>bestValue && !cutShort'; assert s.count(a)==1; open(p,'w').write(s.replace(a,'others+values(i)>bestValue+20 && !cutShort'))
P
run plan+refill 'AtwPlanTest,CompositionImproverTest'
