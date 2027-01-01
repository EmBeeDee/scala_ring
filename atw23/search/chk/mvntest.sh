#!/bin/zsh
# usage: mvntest.sh [maven args]: copies the working tree and tests the copy
S=/tmp/atw23/search; rsync -a --delete --exclude .git --exclude target /tmp/atw23/../ /tmp/atw23-build2/; cd /tmp/atw23-build2
"/Applications/IntelliJ IDEA.app/Contents/plugins/maven/lib/maven3/bin/mvn" -o "$@" 2>&1 | grep -v "^\[INFO\] *$\|^\[INFO\] ---\|WARN"
