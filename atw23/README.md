# One-part peals of 23-spliced major with all the work

Searches for true one-part peals of 23 treble-dodging major methods in which every bell rings all the work of every method, and every one of the 161 leads is different. They set out to improve on Mark B Davies's "Mythical Beasts", and use new methods made to fit the composition.

| | What is in it |
|---|---|
| `compositions.md` | The 31 peals worth keeping, each proved, with ratings for every peal and method |
| `HANDOVER.md` | What the work is for, what has been decided and searched, and how to carry on |
| `THEMES.md` | The method names and hidden words, the themes still unused, and how to change names on CompLib |
| `search` | The search programs, the provers and their data |
| `early` | The first programs, for groups, callings and music |
| `setup.sh` | Makes the programs ready to run |

A tidy version of the first search, with tests, is in the main source as `net.snowtiger.spliced.atw.anneal`. The programs here go a good deal further, and are as they were used: many were written for one job.

## The peals on CompLib

Nothing here has been published by being listed: each entry is private on CompLib until its composer publishes it.

| Opus | CompLib | Composition | Plan | Lead heads | CompLib music score |
|---|---|---|---|---|---|
| 6 | 175686 | 5 | 9+7+7, all whole courses, with 20 singles | 6e 4c 4f 3a 3b 3d | 401 |
| 7 | 175728 | 12 | 6+6+6+5, two 8ths place methods | 7c 5e 3a 3b 2d 1f 1j 1l | 473 |
| 8 | 175729 | 13 | 6+6+6+5, two 8ths place methods | 7c 5e 3a 3b 2d 1f 1j 1l | 498 |
| 9 | 175759 | 16 | One group of 23 | 14d 4a 4b 1c | 504 |
| 10 | 175760 | 14 | 6+6+6+5, two 8ths place methods | 7c 5e 3a 3b 2d 1f 1j 1l | 506 |
| 11 | 175762 | 18 | 6+6+6+5, two 8ths place methods | 7c 5e 3a 3b 2d 1f 1j 1l | 544 |
| 12 | 175770 | 19 | 6+6+6+5, two 8ths place methods | 7c 5e 3a 3b 2d 1f 1j 1l | 543 |
| 13 | 175776 | 20 | 6+6+6+5, bobs only | 6c 5d 4b 3e 3f 2a | 525 |
| 14 | 175796 | 21 | 6+6+6+5, two 8ths place methods | 5a 5f 3c 3d 3e 2b 1k 1l | 543 |
| 15 | 175845 | 26 | 6+6+6+5, two 8ths place methods | 5a 4d 4e 3b 3f 2c 1g 1l | 533 |
| 16 | 175855 | 27 | One group of 23 | 14d 4a 4b 1c | 489 |
| 17, Deep Magic | 175868 | 28 | 6+6+6+5, two 8ths place methods | 5a 5f 3c 3d 3e 2b 1k 1l | 534 |
| 18, Geniuses | 175870 | 29 | One group of 23 | 14d 4a 4b 1c | 503 |
| 19 | 175889 | 31 | One group of 23, every method Delight | 14c 4e 4f 1d | 504 |

The best of each kind are Op. 17 (two 8ths place methods) and Op. 18 (one group of 23 methods). Op. 19 is the only one whose methods are all Delight, apart from composition 30, which is not on CompLib.

## Running the programs

This needs a Mac with the Xcode command line tools, Python 3, a JDK, and `scala_ring` compiled with Maven. Then

    ./setup.sh

compiles everything in about a minute, unpacks the data beside the programs and points `/tmp/atw23` at this folder, which is where the scripts look for their files. It also downloads the Central Council's lists of named Surprise and Delight Major methods (`S8` and `D8` from methods.cccbr.org.uk), which are not kept here.

What the main programs do:

| Job | Program, under `search/fast` |
|---|---|
| Fill a plan with methods, scoring music, stiffness, falseness and repeated sections | `atw14.cpp` |
| The same without the charge for repeated sections | `atw13.cpp` |
| Find 23 whole courses joined by bobs for one group of 23 methods | `big3.cpp` |
| Look for more even lead head spreads for that group | `spread` |
| Look for 6+6+6+5 plans with two 8ths place methods | `h18/hunt.cpp` |
| Look for five-group and irregular plans | `five`, `irr` |
| Run long searches, a few at a time | `night`, `v23` |
| Prove a set of methods and write it into `compositions.md` | `prove.sh` |
| Rate, compare and check finished compositions | `nov` |

To fill a plan, for example the plan of Op. 18, run this in `search/fast/v23`:

    ../atw14 plan=v028.plan start=39 seed=1 secs=5400 out=try.out wm=0.2 wt=0.5 wr=0.6 ws=0.3 wf=0.1 wd=0.3 wv=3 delight=1 maxpair=12 names=../named.txt unnamed=1 threads=1 temps=12 pv1=0.8 pc1=6.5

It spends its first 45 seconds or so listing the possible methods, and the first true sets follow after another minute. Each line of `try.out` is then a true set of methods: the time, method music, peal music, and after the bar the half leads of methods A to W. `HANDOVER.md` explains the options.

## How a composition is checked

`prove.sh` rings a set from its place notation in Python and writes it into the file, then proves it again with the `AtwPlan` and `AtwComposition` classes of `scala_ring`, which share no code with the Python. Both check that it is 5152 different changes, comes round, and has all 1127 pieces of work and 161 different leads.
