# Handover: one-part peals of 23-spliced major with all the work

For whoever carries this on, person or Claude session. It says what Mark wants, what has been found, what has been searched and how, and what has not been tried. `README.md` says what the folders are and how to build the programs; `compositions.md` has the peals; `THEMES.md` has the method names, and the themes and words still unused.

State at 1 January 2027. No searches are running.

## Where it stands

Mark's rung peal "Mythical Beasts" was the one to beat: method music 733, and 11 of its 23 methods have -56- as their second section. Every peal now on CompLib has better method music and far more peal music.

Mark means to publish two, and has named the methods of both to a theme:

| | Op. 17, Deep Magic | Op. 18, Geniuses |
|---|---|---|
| Composition | 28 | 29 |
| Plan | 6+6+6+5, two 8ths place methods | One group of 23 methods |
| Calls | 39 bobs, 2 singles | 33 bobs, no singles |
| 5678s, 8765s, 4-bell runs | 35, 21, 179 | 32, 27, 163 |
| Method music | 835 | 877 |
| CompLib score | 534 | 503 |
| Changes of method | 158 | 146 |

Op. 19 (composition 31) is an extra: the same plan family as Op. 18, with every method Delight. It has 25 5678s, 19 8765s and 157 4-bell runs, and scores 504. Its methods still have working names, A-MB15 to W-MB15. CompLib pointed out that E-MB15 is an extension of Caernarvon Delight Minor, so that name might suit it. Composition 30 is all Delight too, with better methods but -56- second in 12 of them, and is not on CompLib by Mark's choice.

Publishing is for Mark to do. Never press Publish on CompLib.

## What Mark asks for

Musts:

- True, one part, all the work of 23 methods, 5152 changes, and 161 different leads.
- 7 and 8 fixed throughout. The start is the rotation with the nicest coursing orders and most music.
- No static work on the front: no pair of bells there for more than half a lead (`maxpair=12`).
- No 78 places except at the half lead. Flag any method that has them.
- Never two library methods with the same first letter, and preferably no library methods at all, because Mark names the methods to a theme. Delight methods are welcome.
- For the published peal with one group of 23 methods, the best spread of lead heads there is, which is 14-4-4-1.

Aims, roughly in order:

- Musical, varied, lively methods.
- The important music: 5678s, 8765s and the total of 4-bell runs. A CompLib score over 500 is wanted, but not at their expense.
- Bobs only, or few singles.
- Different sections. The opening section matters most, as different starts make spliced exciting to ring. Many methods with the same second section is a fault. The place where the treble moves between dodging positions matters less.
- Gentle marking down of stiff lines and falseness, so that a very musical method can still get in.

With each new composition, give the spread of right-place and wrong-place methods and the variety of sections, and keep the ratings in `compositions.md` up to date. New finds go in the file only, unless Mark asks for them on CompLib, and entries there stay private.

## The plans

A method has all the work if each of bells 2 to 8 rings each of its seven place bells, so each method needs seven leads. The methods fall into groups, each with its own courses. A group can ring whole courses, as many as it has methods. A group of six can instead ring seven part courses, each leaving out a different lead, and a group of five can ring seven that each leave out two.

One group of 23 methods on 23 whole courses:

- 161 leads are 23 courses of 7, every method rings one lead at each position, and 33 bobs join the lot. Singles are no help, as all the courses are in course.
- Tens of thousands of sets of courses gave only two that work. One needs a single group of lead heads; the other allows up to four, at most 14 methods sharing one. That 14-4-4-1 limit was checked completely, for every sharing of the leads, choice of lead heads and set of bobs.
- More even spreads can share out the leads, but leave 31 or more round blocks, which needs 15 or more places for three bobs, and the known courses have 13. About 240 sets of courses with 15 or 16 such places were found, and none could be shared out.
- There are 130 different versions of the plan. `search/fast/v23/versions.txt` lists 238, the rest being reversals or renamings.

6+6+6+5:

- Three groups of six and one of five. With one six on six whole courses and the rest in part courses there are 39 bobs and no singles (Op. 13). With all four in part courses there can be two methods with 8ths place lead ends, and 39 bobs and 2 singles (Ops 7, 8, 10 to 12, 14, 15 and 17).
- An 8ths place method only fits in a part course, straight after the missing lead, and is never called.

Lead head letters are a to f with 2nds place at the lead end and g, h, j, k, l, m with 8ths place.

Which plan file goes with which peal, all under `search/fast`:

| Plan | Compositions |
|---|---|
| `v23/v028` (the same as `c3/p2`), start 39 | 16, 27, 29 (Ops 9, 16, 18) |
| `v23/v003` (the same as `c3/p1`), start 7 | 15, 30, 31 (Op. 19) |
| `v23/v024`, start 7 | 23, 25 |
| `c3/p0` | 17 |
| `h18/a4/p0` | 21, 22, 28 (Ops 14, 17) |
| `h18/g9y/p6` | 24, 26 (Op. 15) |
| `g0/p2` | 14, 18, 19 (Ops 10, 11, 12) |
| `q0/p7` | 20 (Op. 13) |

Each has a `.plan` file (one line for each method: its letter, its lead head group from 1 to 6 or 7 to 12 for 8ths place, and seven lead heads), a `.start` file with the best start, and a `.txt` file with the calling.

## What has been searched

One group of 23, 14-4-4-1, eight versions:

| Version | Searched | Best |
|---|---|---|
| v028 | Seven runs of 60 to 90 minutes | Op. 18 |
| v003 | Three long runs, and about two hours for Delight alone | Composition 15, Op. 19 |
| v045 | One long run | Nothing better |
| v032 | Trials and two long runs | 29, 19, 155, method music 945, about 489 |
| v053 | Trials and a long run | 26, 23, 156, method music 864, about 478 |
| v068 | Trials, a long run and restarts, and Delight alone | 31, 19, 162, method music 829, 20 Delight, about 512 |
| v058, v061 | Trials of a few minutes | Well behind |

The figures are 5678s, 8765s and 4-bell runs, then CompLib's score by estimate. The sets are in `search/fast/night/five-results`, and those for Delight in `search/fast/night/delight-results`.

Two 8ths place methods: Op. 14's plan has had at least four 90-minute runs and looks worked out. Of 17 plans found on 31 December, 12 had about ten short trials each, and only four of those a long run.

Tried without success, by random search, so not proofs:

- Three groups joined by bobs alone, of any sizes. 9+7+7 works with 12 to 20 singles, but scored worse.
- Two 8ths place methods with bobs alone. An hour never once joined the courses.
- Three 8ths place methods, or two with a six on whole courses.
- Five groups, 5+5+5+4+4, all in part courses.
- Irregular plans, where courses are rung with any number of leads and the methods fall in no tidy groups: three process-hours.

## What is left to try

- Many short runs of v028 from different starts. Op. 9 has 14 more 4-bell runs than Op. 18, and a 75-second run found one between the two, with 29, 26 and 172.
- v003 for Delight. It was still improving slowly when it stopped. v068 was not.
- Eight of the 12 little-tried plans with two 8ths place methods have never had a long run. What music a plan can hold says little about how good its true sets are, so only trials with methods settle it.
- The hunt for new sets of courses with two 8ths place methods was still turning up new ones when it stopped.

## Running a search

The fill program is `atw14`. Its options:

| Option | Meaning |
|---|---|
| `plan`, `start` | The plan file, and the number in its `.start` file |
| `secs`, `seed`, `threads`, `out` | Length, random seed, threads and the file for results |
| `temps=12` | Twelve copies at different temperatures which swap places. `pv1=0.8 pc1=6.5` go with it |
| `wm`, `wt`, `wr` | Weights for method music, the peal's whole music, and its 5678s, 8765s and runs |
| `ws`, `wf` | Charges for stiffness and for each method's own falseness |
| `wd` | Charge for a method whose own music is under 25 |
| `wv`, `same=5` | Charge for each method over five with the same second section |
| `delight` | 0 for Surprise only, 1 to allow Delight, 2 for Delight only |
| `maxpair=12` | The most rows one pair of bells may be on the front |
| `names=../named.txt unnamed=1` | Leave out the library methods |
| `no8=LETTERS` | Methods which always follow an 8ths place lead end, so must not start with 8ths place. Needed for the plans with two |
| `init=FILE` | Start from a set of half leads in the form of a results line, with `?` for a method left open |

Useful weights, as `wm wt wr ws wf wd`: 0.2 0.5 0.6 0.3 0.1 0.3 for an even balance, 0.15 0.4 1.1 0.3 0.1 0.3 for more of the important music, and 0.2 0.45 0.85 0.3 0.1 0.3 between them.

What has worked:

1. Trials of four to eight minutes on each version, from nothing and from old sets.
2. 90-minute runs on the best few.
3. Restarts from the best sets with some methods left open. This took composition 23 from 520 to 543, so always try it before giving up on a plan. Restarts gain most in their first few minutes.

`night/five.py` and `night/delight2.py` run such a series by themselves and are good ones to copy. Each takes `test` as an argument, which tries every step in seconds.

On Mark's 10-core Mac run at most four at a time, with `nice`, and watch the memory: the plan hunters once filled it.

## Adding a composition

From `search/fast`:

1. Choose a set: `nov/choose.py PLANTXT OUT...` lists the unbeaten ones, and `nov/cands.py` writes one out. For a Delight search use `night/all30.py`.
2. Put that one results line in a file, and prove it into `compositions.md`:

       ./prove.sh v23/v003.txt LINEFILE 32 "Title" "A paragraph about it" /tmp/atw23/compositions.md

   It must say PROVED, and with 161 different leads. Giving a number already in the file replaces that composition.
3. `python3 nov/ratings.py /tmp/atw23/compositions.md` writes the ratings again for them all.
4. `nov/places.py` gives right and wrong place and any 78s, `nov/variety.py 32` the sections, and `nov/compare.py 29 32` sets peals side by side.

`compositions.md` can be written again from scratch by these tools without a difference, so a `git diff` after step 3 should show only the new composition.

## Putting one on CompLib

CompLib has no way to send in a file, so it is done through its forms, signed in as Mark. Mark signs in; never sign out or change the account.

1. Methods first. Open `/method/65042/copy`, change the name to the next series (`A-MB16` and so on) and the notation to the half lead followed by `,12` or `,18`, then Validate and Save. CompLib refuses notation it already has, so search first and use the existing method. A warning about a related method is not an error, but it moves the Save button down.
2. Open `/composition/<id>/copy` for a private entry with no title in brackets, such as 175796. Set the opus number. In the Methods tab clear the titles, which removes the rows, and type each new one (`A-MB16 Delight Major`).
3. In the Calling tab clear the grid and type in the one from `python3 nov/gridany.py 32 WMH`. The columns stay in the order of the entry copied: W, M, H for 175796.
4. It must show 5152 changes and no errors before Save. Then read it all back and compare it with the file, and check that it is marked private and the earlier entries are as they were.

CompLib's score counts front and back 4-bell and longer runs, 5678s, 6578s, crus and 5678 combinations, and a few named rows. The estimates in `compositions.md` were anything from 6 too high to 17 too low for the entries made so far.

## Other things to know

- Op. 15 has two library methods, Thamesford and Millett. C 58-56.14-56-38-14-58-16.34.58 and W -58-14-58-16-12-1458-34.12.38, both 18 lead end, take their place with no change to the music.
- Most of the programs are short and closely written, and one job's script often borrows from another's (`detail.py`, `show18.py`, `cls/score.py` and `names.py` are the common ones).
- The other peals on CompLib of this sort are few: two one-parts of 23-spliced with all the work, each method rung for a whole course, and a 24-spliced of 6+6+6+6 by Colin Wyld (140719), which scores 391.
- The Core 7 three-part work in `core7` is separate.
