#!/bin/zsh
# usage: run.sh seconds heap main args...
R=~/.m2/repository; T=$1; H=$2; shift 2
cd /tmp/atw23/search/run
exec perl -e 'alarm shift; exec @ARGV' $T java -XX:ParallelGCThreads=3 -Xmx$H -cp /tmp/atw23/search/chk/out:/tmp/atw23/../target/classes:$R/org/scala-lang/scala-library/2.13.16/scala-library-2.13.16.jar:$R/org/scala-lang/modules/scala-xml_2.13/1.3.0/scala-xml_2.13-1.3.0.jar "$@"
