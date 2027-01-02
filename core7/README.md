# Three-part all-the-work peals of the Core 7

Searches for true peals of the Core 7 with all the work (343 of 343), tenors together, which are as nearly an exact three-part as possible. The methods are Bristol (B), Cambridge (C), Cornwall (O), Lessness (E), London (L), Superlative (S) and Yorkshire (Y).

The code is C++, Python, Java and some standalone Scala, so it sits outside `src` and is not part of the Maven build. It carries on from `PPE3PartInexact.scala` and the `atw3part` package.

| Folder | What is in it |
|---|---|
| `peals` | The 24 best peals, with CompLib grids |
| `results` | Everything else worth keeping from the searches, including near misses |
| `search` | The search programs |
| `tools` | The prover, the scorer and the CompLib grid maker |

## How the peals are written

`-` is a bob (14) and `'` a single (1234), written after the lead they are called at. `|` ends a part. Brackets mark leads that are not the same in every part. CompLib and other composers write W for Cornwall.

Three of bells 2 to 6 change places from part to part and the other two come back to where they started. 7 and 8 are at home at every part end and course each other throughout.

## The peals

All 24 are true with all the work, by two provers which share no code. Peal X is `peals/X.txt`, and its CompLib grid is `peals/X-complib-3part.tsv`. U has no grid.

A substitution is a stretch of leads rung differently in one part, or one course that differs from part to part. A to H came before the rule that a substitution should lie between one call and the next, and break it in many places.

| Peal | CompLib name | Changes | Substitutions | 5678s (back) | 8765s | 4-bell runs | Changes of method | Longest run of a method | Fewest and most leads of a method |
|---|---|---|---|---|---|---|---|---|---|
| A | ATW1 | 5088 | many | 16 (11) | 8 | 113 | 118 | 4 | 17–28 |
| D | ATW3 | 5216 | many | 19 (13) | 9 | 110 | 129 | 3 | 15–29 |
| E | ATW2 | 5280 | many | 9 (6) | 12 | 120 | 123 | 4 | 17–37 |
| F | ATW4 | 5120 | many | 25 (17) | 9 | 113 | 137 | 3 | 13–28 |
| G | – | 5024 | many | 19 (15) | 6 | 115 | 130 | 3 | 18–29 |
| H | ATW5 | 5088 | many | 24 (18) | 4 | 115 | 134 | 4 | 15–26 |
| J | ATW6 | 5056 | 5 | 30 (24) | 14 | 138 | 129 | 4 | 19–28 |
| K | ATW7 | 5408 | 4 | 25 (15) | 4 | 109 | 106 | 5 | 16–31 |
| L | – | 5120 | 4 | 22 (14) | 4 | 109 | 116 | 5 | 14–28 |
| M | ATW8 | 5184 | 4 | 27 (24) | 17 | 131 | 119 | 4 | 16–29 |
| N | ATW9 | 5120 | 3 | 24 (14) | 4 | 109 | 104 | 7 | 10–30 |
| P | – | 5184 | 4 | 20 (14) | 16 | 108 | 112 | 5 | 15–28 |
| Q | ATW10 | 5184 | 3 | 21 (14) | 3 | 113 | 104 | 5 | 13–29 |
| R | ATW19 | 5184 | 4 | 27 (24) | 17 | 135 | 122 | 4 | 15–29 |
| S | ATW20 | 5024 | 4 | 24 (21) | 17 | 127 | 116 | 4 | 19–28 |
| T | ATW11 | 5152 | 4 | 24 (24) | 9 | 128 | 123 | 5 | 10–42 |
| U | – | 5152 | 3 | 18 (18) | 9 | 106 | 92 | 7 | 11–36 |
| V | ATW12 | 5120 | 2 | 24 (24) | 15 | 115 | 100 | 7 | 18–33 |
| W | ATW13 | 5120 | 3 | 27 (24) | 15 | 135 | 101 | 8 | 15–33 |
| X | ATW14 | 5056 | 4 | 27 (24) | 18 | 131 | 123 | 4 | 14–41 |
| Y | ATW15 | 5120 | 3 | 27 (24) | 15 | 134 | 98 | 8 | 16–33 |
| Z | ATW16 | 5152 | 3 | 25 (22) | 17 | 147 | 108 | 7 | 11–39 |
| AA | ATW17 | 5152 | 3 | 25 (22) | 17 | 143 | 112 | 4 | 11–39 |
| AB | [ATW18](https://complib.org/composition/175831) | 5056 | 2 | 24 (24) | 15 | 115 | 106 | 7 | 16–33 |

24 is the most 5678s there can be at the back. The best of these on fewest substitutions are V and AB; there are now peals with one, if a few leads can have the tenors split (see below). Of those with three, Z has the most music and W and Y the best mixture.

AB was made public on CompLib as ATW18 on 1 January 2027, the first of these to be published. CompLib and this table count its changes of method as 106. Counted round the peal, from the last lead back to the first as well, there are 107.

### The request on CompLib

[CompLib issue 628](https://complib.org/issue/628) asks for an exact three-part of the Core 7 with all the work, the tenors strictly together, and only fourths place bobs and singles, with 2, 3 and 4 changing places from part to part if possible. The thread later allows a three-part which is not exact, with a substitution or omission in one part.

AB meets all of that except being exact: it has a course put in in one part, and another course whose methods differ from part to part. A search of CompLib that day, from 5000 to 5400 changes, found no other public three-part of these methods with all the work and the tenors strictly together. Whether an exact one exists is still open. "What has been ruled out" below goes part of the way to showing that it does not.

## How the searches developed

1. **`search/early`** (Scala): an exact block with two courses in each part whose methods differ from part to part, then a few substitutions in single parts. `Core7Blocks.scala` holds the tables; `shared`, `sections`, `subs` and `blocks` each look for a different kind of peal. Found A to L.
2. **`search/linked-blocks`** (C++ and Python): blocks that are always round and linked, annealed towards truth and all the work.
   - `fill*.cpp` and `rank-blocks-by-music.cpp` take a block and look for the substitutions to complete it. Found M to S.
   - `seven-courses-plus-inserted*.cpp` search a block together with whole courses put in in one part and one course that differs by part. Found T onwards.
   - `change-a-run.cpp` and `put-a-run-in.cpp` finish near misses with one more change.
   - `climb*.py`, `long-run*.py`, `chase-near-misses.py` and `shake-good-callings.py` run those programs for hours at a time. Shaking a good calling hard and letting it settle elsewhere found far more than starting from nothing.
3. **`search/whole-courses`** (C++, Python and Java): complete searches, not annealing. See below.

## What has been ruled out

A whole course of one method rings all of that method's work, so a block built from whole courses only has to be true and to link up. There are few enough of these to try every one. In each search below, the methods not in whole courses may be split up in any way, and the tenors are together.

| Design | Most changes | Result |
|---|---|---|
| Exact, whole courses of all seven methods | any | None: no seven such courses are true together |
| Exact, four or more whole courses | 5184 | None |
| One substitution, a whole course of one method put in in one part; four or more whole courses in the block | 5120 | None |
| One substitution, a course which differs by part and has the work of two or three methods; whole courses of the rest, or of all but one | any | None: 184 sets of courses are true together, all with one method split, and none gives a peal |
| One substitution, a course which differs by part and has the work of two methods; whole courses of three of the rest, and the other two split | 5184 | None: 40 choices of methods, with 856 sets of courses true together |

Still open: exact peals with fewer than four whole courses, one substitution with fewer than four whole courses in the block, one substitution where the course put in has more than one method, and one course which differs by part with two methods split, where that course has all three of Cambridge, Superlative and Yorkshire (77 sets of courses) or the peal is longer than 5184, or with more methods split.

`VariedCourse.java` can also search for exact peals with three whole courses. There are 14,254 sets of courses true together. From samples, trying them all would take about 1,150 hours of one thread up to 5088 changes, the shortest an exact three-part peal can be, and about ten times that up to 5184.

`check-search.py` tests that the C++ search leaves nothing out. `VariedCourse.java`, which did the searches with a course which differs by part, has its own tests (`check`).

`MusicSearch.java` looked for a more musical peal on the plan of AB. On AB's own calling it got no further than 427 against AB's 424, by this project's `MusicCompLib`, and still with seven leads of Bristol together. Starting from AA, and from X cut back to the same plan, it found no peal. It anneals, so this rules nothing out.

## Annealing for simpler peals

On 1 January 2027, `MusicSearch.java` was given more plans, and looked for peals with fewer substitutions than AB, or as few but no more than four leads of a method together. Each plan had between five minutes and half an hour, on one to four threads, mostly from 5024 to 5184 changes; the plan with two differing courses then had another hour on eight. None gave a new peal. They anneal, so none of this rules anything out: in about a minute the same program got no nearer than 4 to an exact peal without London, and there is one.

"Short" is false pairs of leads and missing pieces of work, added together.

| Plan | Nearest to a peal |
|---|---|
| Exact | 17 short |
| One course put in in one part | 12 short |
| One course which differs by part | 5 short; the nearest true one is 7 pieces of work short |
| One course which differs by part and one put in (AB's plan), from near misses of the plan above | Peals on AB's own calling only, with music up to 422 and seven leads of Bristol together. With no more than four together, 3 short |
| The same plan, from AA without its third substitution | 2 short: nothing better than the start |
| The same plan, from X cut back to it | 4 short |
| Two courses which differ by part, and nothing put in | 1 short, many times |

The last plan is the most promising. These are two of its near misses, both with no more than four leads of a method together. The first is true and a piece of work short, in 5024 changes. The second has all the work, in 5088 changes, but two rows are repeated.

```
Y'[OBELLO]'SC-SO-BBO-B-O'LCYO-L'L-LES-BBBOB-B-O-EEE-BO'[YCCCSCC]'O'B'L-B-OOE-SY |
Y'[ELS]'SC-SO-BBO-B-O'LCYO-L'L-LES-BBBOB-B-O-EEE-BO'[CYYSSYY]'O'B'L-B-OOE-SY |
Y'[EELLEEE]'SC-SO-BBO-B-O'LCYO-L'L-LES-BBBOB-B-O-EEE-BO'[CSYCYCS]'O'B'L-B-OOE-SY |

EE-SSC'[OBLOE]'SC-YO-OO-B-O'LYYO-L'E-EES-BBOBB-B-E-EOB-BO'[SYSCSCS]'O'B'O-OC-EO |
EE-SSC'[LLLELLE]'SC-YO-OO-B-O'LYYO-L'E-EES-BBOBB-B-E-EOB-BO'[YCSYYCY]'O'B'O-OC-EO |
EE-SSC'[ECL]'SC-YO-OO-B-O'LYYO-L'E-EES-BBOBB-B-E-EOB-BO'[CSYSSYC]'O'B'O-OC-EO |
```

An exact finishing step tried every way to ring the two courses, in all the parts at once, for blocks close to a peal. In the first run, of about 1.2 million blocks, nearly all were ruled out quickly, but it stopped after 2,000 steps on each of the rest, and gave up on nearly all of those (about 10,000). The limit is now 200,000 steps. With that, a run of an hour from lines 35 to 45 of `near-simpler-peals.txt` tried about 1.27 million blocks, and made a full search of 15,183 of them. It gave up on 2, and none of the others could be finished. That only covers the blocks it reached, which began from similar callings, so it does not rule out the plan. The most musical block 1 short which it showed has music 437, and is line 46.

## One substitution, with a few leads of split tenors

CompLib 149367, which Mark found in 2025, is 4448 changes with all the work. Yorkshire, Superlative and Cambridge are each rung in it as one whole course with the tenors split, one in each part, between two singles. The other 118 leads have the tenors together, and need only do the work of the other four methods. None of the searches above could find this, as they keep the tenors together throughout.

`search/split-tenors` has two programs for this plan. On 2 January 2027 `OneCourse.java` found the first peals with only one substitution. This is the first, in 5184 changes:

```
L-LEC-OLLOB'L-OC'BLOL-OEOEO-B-L-L'BBB-BBB'EO-E'[CCCCCCC]'OOBB'SO'BE'EEEEE'E- |
L-LEC-OLLOB'L-OC'BLOL-OEOEO-B-L-L'BBB-BBB'EO-E'[YYYYYYY]'OOBB'SO'BE'EEEEE'E- |
L-LEC-OLLOB'L-OC'BLOL-OEOEO-B-L-L'BBB-BBB'EO-E'[SSSSSSS]'OOBB'SO'BE'EEEEE'E- |
```

The second has `LEY` for `LEC` in every part. Both are true with all the work, by two provers which share no code.

| Peal | Changes | Music | Changes of method, round the peal | Longest run of a method | Leads of B, C, E, S, Y, L and O | Leads with the tenors split | Calls |
|---|---|---|---|---|---|---|---|
| With `LEC` | 5184 | 385 | 96 | 7 | 36, 13, 36, 10, 7, 27, 33 | 21 | 60 |
| With `LEY` | 5184 | 383 | 96 | 7 | 36, 10, 36, 10, 10, 27, 33 | 21 | 60 |

They have few leads of Cambridge, Superlative and Yorkshire, and those in the substitution are not spliced. `OneSection.java` looks for better ones: the leads which differ can be spliced, poor balance and long runs cost something, and the section can be made to vary in one part only.

Of the sections which have Cambridge, Superlative and Yorkshire in one part each at every lead, only a whole course of each does all 147 pieces of their work. The best of the others do 141, so a spliced section needs some of the three methods in the rest of the block as well. With `-Deach=true` the search uses only these sections. So far it has come within two false pairs of leads of a peal, each counted once for its three copies, with a spliced section, 13 or more leads of each method and no more than four together. Varying one part only has come no nearer than 11 short, in 13 minutes. These searches anneal, so none of this rules anything out.

## The results

| File | Contents |
|---|---|
| `best.txt`, `found.txt`, `improved.txt`, `shared-family-A.txt` | The first peals, and relatives of A |
| `two-parts-same.txt`, `part-end-34256.txt`, `shared-first.txt`, `shared-improved.txt` | Relatives of D and E, and others with part end 34256 |
| `three-notes.txt`, `four-notes.txt` | Three or four CompLib footnotes: relatives of F, G and H |
| `one-section.txt`, `four-sections.txt` | Substitutions between one call and the next: relatives of J, K and L |
| `four-notes-5184.txt`, `three-notes-5184.txt`, `four-notes-one-part-each.txt`, `three-notes-more-bristol.txt` | Relatives of M, N, P and Q, up to 5184 changes |
| `musical-four-substitutions.txt` | Relatives of R and S |
| `seven-courses-plus-two-peals.txt`, `two-`, `three-` and `four-substitution-peals.txt` | The best of the long run: relatives of T to Y |
| `found-musical-run.txt`, `found-overnight.txt` | The best on each calling from the later runs, among them Z, AA and AB |
| `near-two-substitutions.txt`, `near-inserted-courses.txt` | True and round, but a few pieces of work short |
| `seven-course-blocks.txt`, `balanced-three-notes-blocks.txt`, `musical-blocks-with-lessness-lead.txt`, `one-piece-short-four-notes.txt`, `one-short-three-notes-musical.txt`, `one-or-two-short-three-notes.txt` | Blocks only, one part each, some used as starting points |
| `one-substitution-peals.txt` | The two peals with one substitution, with 21 leads of split tenors |
| `near-simpler-peals.txt` | The near misses from annealing for simpler peals, for `MusicSearch.java` to start from. Lines 1 to 34 have one course which differs by part, and lines 35 to 46 have two and are 1 short |

## Building and running

`./build.sh` builds the C++ programs beside their sources. The Python needs nothing beyond its standard library. Run the searches from an empty work folder, because they write their files there.

```
python3 tools/prover.py
python3 search/linked-blocks/check-grid.py peals/V.txt peals/V-complib-3part.tsv
python3 search/whole-courses/check-search.py
python3 search/whole-courses/every-choice.py 2 0 54 1 6 exact
python3 search/whole-courses/prove-found.py exact.found
python3 search/linked-blocks/long-run-musical.py run1 .05 1 600
java search/whole-courses/VariedCourse.java sets
java search/whole-courses/VariedCourse.java CY BESO L 280 8
java search/whole-courses/VariedCourse.java check 1 8
java -cp "../target/classes;scala-library.jar" search/music/MusicSearch.java AB 4 600 music=.008
java -cp "../target/classes;scala-library.jar" search/music/MusicSearch.java check
java -Dkind=pair -cp "../target/classes;scala-library.jar" search/music/MusicSearch.java results/near-simpler-peals.txt#39+40+41 4 600 work=.8 run=.6 music=.001 least=7 most=162
java -cp "../target/classes;scala-library.jar" search/split-tenors/OneCourse.java 4 600 moves=8
java -Deach=true -cp "../target/classes;scala-library.jar" search/split-tenors/OneSection.java 4 1800 moves=1.5 each=13
```

- `every-choice.py` takes the number of split methods, 1 to put a course in or 0 for none, the most leads in a part, the number of shares to cut each case into, how many to run at once, and a name for its files.
- `VariedCourse.java` takes the methods of the varied course, the whole methods, the split method, the most leads in a part (280 is no limit) and the number of threads; or `sets`; or `check`, a test from 1 to 4 and the number of threads. It needs Java 16 or later.
- `OneCourse.java` and `OneSection.java` take the number of threads, how many seconds to run, and any settings to change (they are listed at the top of each file); or `check`, their tests. `OneSection.java` can start from a file of peals or near misses (`from=`). They need the same class path as `MusicSearch.java`.
- `MusicSearch.java` takes the peal to start from, or a file of near misses and the lines to use, the number of threads, how many seconds to run, and any settings to change (they are listed at the top of the file); or `check`, its test. `-Dkind=` chooses the plan: `both` (AB's, used if none is given), `exact`, `putin`, `differs` or `pair`. It needs this project compiled and the Scala library on the class path, and Java 21.
- `long-run-musical.py` takes a name, the weight for music, a random seed and how many seconds to run.
- `shake-good-callings.py` takes a name, the kind of start (`shake`, or `cold` to begin from nothing), then the same three. It needs a copy of `search/linked-blocks/donors` in the work folder.

The Scala uses this project's `Row`, `PN` and `NamedMethod`. Compile the files in `search/early` first, then `shared`, `sections` and `blocks`, each with those before it on the class path; `subs` needs only the first two.

## Credits

David B Wilson's exact three-part 5088 of these methods without London ([CompLib 141144](https://complib.org/composition/141144)) gave the idea for the whole-course searches. It is also noted in `PPE3Part.scala`, and the prover and `check-search.py` use it as a test.

Richard Weeks has an exact three-part of all seven methods with the tenors split, in 5376 changes ([CompLib 142952](https://complib.org/composition/142952)).
