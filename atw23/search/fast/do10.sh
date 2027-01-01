#!/bin/zsh
cd /tmp/atw23/search/fast
python3 -I -c "
import sys; sys.path.insert(0,'.'); __name__='__main__'; sys.argv=['x','$1','$2','10','Two 8ths place methods, much better methods','Built like Mythical Beasts: four groups ringing 6, 6, 6 and 5 leads in each of seven courses, with 39 bobs and two singles. The two methods with an 18 lead end have no calls after them. Tenors fixed throughout, every lead different, and no two bells on the front for more than half a lead.']; exec(open('save18.py').read())"
cd ../chk; ./run.sh 60 2g Show $PWD/../fast/chk-line.txt 2>&1 | grep 'PROVED\|FALSE\|xception' | cut -c1-200
