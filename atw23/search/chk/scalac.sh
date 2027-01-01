#!/bin/zsh
R=~/.m2/repository; CJ=$(find $R/org/scala-lang/scala-compiler/2.13.16 $R/org/scala-lang/scala-reflect/2.13.16 $R/org/scala-lang/scala-library/2.13.16 $R/org/jline $R/net/java/dev/jna $R/io/github/java-diff-utils -name '*.jar' 2>/dev/null | tr '\n' ':')
java -cp "$CJ" scala.tools.nsc.Main -cp /tmp/atw23/../target/classes:$R/org/scala-lang/scala-library/2.13.16/scala-library-2.13.16.jar -d /tmp/atw23/search/chk/out "$@"
