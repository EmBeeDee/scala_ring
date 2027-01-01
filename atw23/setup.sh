#!/bin/zsh
# Makes the search programs ready to run. Safe to run again, and needed again after /tmp is cleared.
# The scripts look for everything under /tmp/atw23, which this points at the folder it is in.
# Compile scala_ring itself first, as the prover uses its classes.
set -e
H=${0:A:h}
if [[ -e /tmp/atw23 && ! -L /tmp/atw23 ]]; then echo "/tmp/atw23 is in the way"; exit 1; fi
ln -sfn $H /tmp/atw23

cd $H/search
mkdir -p run chk/out methodlib
tar xzkf data.tar.gz 2>/dev/null || true
for f in S8 D8; do [[ -s methodlib/$f ]] || curl -sSf -o methodlib/$f https://methods.cccbr.org.uk/mslibs/$f; done

find $H -name '*.cpp' | while read f; do [[ ${f:r} -nt $f ]] || echo $f; done |
	xargs -P 4 -I {} zsh -c 'f={}; clang++ -std=c++17 -O3 -march=native -w -o ${f:r} $f || echo "not compiled: $f"'
zsh chk/scalac.sh chk/src/Show.scala
echo "ready in /tmp/atw23"
