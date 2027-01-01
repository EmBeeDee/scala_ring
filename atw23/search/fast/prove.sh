#!/bin/zsh
# prove.sh PLANTXT LINEFILE SECTION TITLE NOTE MDFILE: write one set of methods as a numbered composition in MDFILE, then prove it with the repo's own classes
D=/tmp/atw23/search/fast; W=$D/prove/$3; mkdir -p $W; cd $D
sed -e "s#/tmp/atw23/compositions.md#$6#" -e "s#'chk-line.txt'#'$W/line.txt'#" save18.py > $W/save.py
python3 -I - "$1" "$2" "$3" "$4" "$5" $W/save.py <<'P'
import sys; sys.path.insert(0,'.'); src=sys.argv[6]; sys.argv=['x']+sys.argv[1:6]; exec(open(src).read())
P
cd ../chk; ./run.sh 60 2g Show $W/line.txt 2>&1 | grep 'PROVED\|FALSE\|xception' | cut -c1-240
