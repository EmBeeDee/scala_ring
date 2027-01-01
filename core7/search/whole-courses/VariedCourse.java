import java.util.*;
import java.util.concurrent.*;
import java.util.concurrent.atomic.*;

/**
 * A complete search for peals with one substitution: an exact three-part block, apart from one course whose methods differ
 * from part to part (the varied course).
 *
 * The varied course must ring all the work of 5, 6 and 7 in its own methods: with three parts, that means each of those
 * methods is rung in some part at each of its seven leads. Every other method is either a whole course, rung alike in all parts
 * and in any number of pieces, or is split up in any way. What the varied course lacks for 2, 3 and 4 may come from the block.
 * Any other method with the same lead heads may be rung in the varied course too, and if it is a split method it may do some of its
 * work there (the helped method): then the block must do only what the varied course could not.
 *
 * The search is depth first over the leads of one part. It starts from one lead of one course, which is enough because every
 * block passes through them all. Branches are cut only where the leads left cannot be enough to reach the courses not yet
 * rung, or to finish the split methods.
 *
 * Arguments: varied methods (or - for none), whole methods, split methods (or -), most leads in a part, threads.
 * Or: sets, to count the sets of courses for every choice of methods. Or: check, the test (1 to 4) and threads.
 */
public class VariedCourse
{
	static final String NAMES = "BCESYLO";
	static final String[] HALF_LEADS = {"-58-14.58-58.36.14-14.58-14-18", "-38-14-1258-36-14-58-16-78", "-38-14-56-16-12-58-14-58",
			"-36-14-58-36-14-58-36-78", "-38-14-58-16-12-38-14-78", "38-38.14-12-38.14-14.58.16-16.58", "-56-14-56-38-14-58-14-58"};
	static final String[] LEAD_ENDS = {"18", "12", "12", "12", "12", "12", "18"};
	static final String CALLS = "p-'";
	static final int PLAIN_METHOD = NAMES.indexOf('Y');
	/** The part end: bell b in one part is PART_END[b-1] in the next */
	static final int[] PART_END = {1,3,4,2,5,6,7,8};
	static final int HEADS = 840, ORBITS = 280, LEADS = ORBITS*7, COURSES = 40, WORDS = (LEADS+63)/64;
	static final int VARIED = 7, NOT_NEEDED = -1, FAR = 99;

	// ------------------------------------------------------------------ rows and leads

	static final List<List<String>> NOTATION = new ArrayList<>();
	static
	{
		for (String s : HALF_LEADS)
		{
			List<String> half = new ArrayList<>();
			String places = "";
			for (char c : s.toCharArray())
				if (c=='-' || c=='.')
				{
					if (!places.isEmpty()) half.add(places);
					places = "";
					if (c=='-') half.add("");
				}
				else places+= c;
			if (!places.isEmpty()) half.add(places);
			List<String> lead = new ArrayList<>(half);
			for (int i = half.size()-2; i>=0; i--) lead.add(half.get(i));
			if (lead.size()!=31) throw new IllegalStateException(s);
			NOTATION.add(lead);
		}
	}

	static int[] change(int[] row, String places)
	{
		int[] next = row.clone();
		for (int i = 1; i<=8; )
			if (places.indexOf('0'+i)>=0) i++;
			else { int b = next[i-1]; next[i-1] = next[i]; next[i] = b; i+= 2; }
		return next;
	}
	static int key(int[] row) { int k = 0; for (int b : row) k = k*10+b; return k; }
	static int[][] lead(int[] head, int method)
	{
		int[][] rows = new int[32][];
		rows[0] = head;
		for (int i = 0; i<31; i++) rows[i+1] = change(rows[i], NOTATION.get(method).get(i));
		return rows;
	}
	static int[] nextHead(int[] leadEnd, int method, int call) { return change(leadEnd, call==0 ? LEAD_ENDS[method] : call==1 ? "14" : "1234"); }
	static int[] rename(int[] row, int[] bells) { int[] r = new int[8]; for (int i = 0; i<8; i++) r[i] = bells[row[i]-1]; return r; }

	record Proof(int length, int repeats, int work, boolean round)
	{
		boolean isPeal(int workNeeded) { return repeats==0 && round && work==workNeeded; }
	}
	/** Proves a whole peal from scratch, by its rows, counting the work of the methods given. Uses none of the tables below. */
	static Proof prove(int[] start, String peal, List<Integer> methods)
	{
		String s = peal.replaceAll("[^A-Z'-]", "");
		Set<Integer> rows = new HashSet<>(), work = new HashSet<>();
		int length = 0;
		int[] head = start;
		for (int i = 0; i<s.length(); )
		{
			int m = NAMES.indexOf(s.charAt(i++)), call = 0;
			if (i<s.length() && !Character.isLetter(s.charAt(i))) call = CALLS.indexOf(s.charAt(i++));
			int[][] lead = lead(head, m);
			for (int[] row : lead) { rows.add(key(row)); length++; }
			if (methods.contains(m)) for (int p = 1; p<8; p++) work.add(m*100+head[p]*10+p);
			head = nextHead(lead[31], m, call);
		}
		return new Proof(length, length-rows.size(), work.size(), Arrays.equals(head, start));
	}

	// ------------------------------------------------------------------ tables
	// An orbit is a lead head with its two others in the other parts. A lead rung in all three parts is numbered orbit*7+method.

	static final List<int[]> heads = new ArrayList<>();
	static final Map<Integer,Integer> headIndex = new HashMap<>();
	static final int[] orbit = new int[HEADS], part = new int[HEADS], firstHead = new int[ORBITS], courseOf = new int[ORBITS];
	static final int[][][] next = new int[HEADS][7][3];
	static final int[][] courses = new int[COURSES][7];
	static final long[][] falseTo = new long[LEADS][WORDS];
	static final boolean[] trueInItself = new boolean[LEADS];
	/** For each lead, the work it does in its method: 7 places each for 5, 6 and 7, then 7 for the bells which change from part to part */
	static final int[] workOf = new int[LEADS];
	static final long[][][] leadsWithWork = new long[7][28][WORDS];

	static void set(long[] bits, int i) { bits[i>>6]|= 1L<<(i&63); }
	static boolean get(long[] bits, int i) { return (bits[i>>6]>>>(i&63)&1)!=0; }
	static void or(long[] to, long[] from) { for (int i = 0; i<WORDS; i++) to[i]|= from[i]; }
	static boolean meet(long[] a, long[] b) { for (int i = 0; i<WORDS; i++) if ((a[i]&b[i])!=0) return true; return false; }

	static void permute(int[] row, int i, List<int[]> out)
	{
		if (i==6) { out.add(row.clone()); return; }
		for (int j = i; j<6; j++)
		{
			int b = row[i]; row[i] = row[j]; row[j] = b;
			permute(row, i+1, out);
			b = row[i]; row[i] = row[j]; row[j] = b;
		}
	}

	static void buildTables()
	{
		List<int[]> courseHeads = new ArrayList<>();
		permute(new int[]{1,2,3,4,5,6,7,8}, 1, courseHeads);
		for (int[] courseHead : courseHeads)
		{
			int[] h = courseHead;
			for (int i = 0; i<7; i++)
			{
				headIndex.put(key(h), heads.size());
				heads.add(h);
				h = nextHead(lead(h, PLAIN_METHOD)[31], PLAIN_METHOD, 0);
			}
		}
		Arrays.fill(orbit, -1);
		int n = 0;
		for (int h = 0; h<HEADS; h++)
			if (orbit[h]<0)
			{
				firstHead[n] = h;
				int[] row = heads.get(h);
				for (int p = 0; p<3; p++) { int k = headIndex.get(key(row)); orbit[k] = n; part[k] = p; row = rename(row, PART_END); }
				n++;
			}
		for (int h = 0; h<HEADS; h++)
			for (int m = 0; m<7; m++)
			{
				int[] leadEnd = lead(heads.get(h), m)[31];
				for (int c = 0; c<3; c++) next[h][m][c] = headIndex.getOrDefault(key(nextHead(leadEnd, m, c)), -1);
			}
		Arrays.fill(courseOf, -1);
		n = 0;
		for (int o = 0; o<ORBITS; o++)
			if (courseOf[o]<0)
			{
				int h = firstHead[o];
				for (int i = 0; i<7; i++) { courseOf[orbit[h]] = n; courses[n][i] = orbit[h]; h = next[h][PLAIN_METHOD][0]; }
				n++;
			}
		Map<Integer,List<Integer>> leadsWithRow = new HashMap<>();
		for (int x = 0; x<LEADS; x++)
		{
			int[] head = heads.get(firstHead[x/7]);
			Set<Integer> rows = new HashSet<>();
			for (int[] row : lead(head, x%7))
			{
				int[] second = rename(row, PART_END);
				rows.add(Math.min(key(row), Math.min(key(second), key(rename(second, PART_END)))));
			}
			trueInItself[x] = rows.size()==32;
			for (int row : rows) leadsWithRow.computeIfAbsent(row, k -> new ArrayList<>()).add(x);
			for (int p = 1; p<8; p++)
				if (head[p]<8) workOf[x]|= 1<<(head[p]>=5 ? (head[p]-5)*7+p-1 : 21+p-1);
			// The other two heads of the orbit put 2, 3 and 4 in the same three places, so this is all the work of the three leads
			if (trueInItself[x])
				for (int w = 0; w<28; w++) if ((workOf[x]>>w&1)!=0) set(leadsWithWork[x%7][w], x);
		}
		for (List<Integer> l : leadsWithRow.values())
			for (int a : l) for (int b : l) if (a!=b) set(falseTo[a], b);
	}

	static long[] leadsOfCourse(int course, int method) { long[] b = new long[WORDS]; for (int o : courses[course]) set(b, o*7+method); return b; }
	static long[] falseToCourse(int course, int method) { long[] b = new long[WORDS]; for (int o : courses[course]) or(b, falseTo[o*7+method]); return b; }
	static boolean courseIsTrue(int course, int method)
	{
		for (int o : courses[course]) if (!trueInItself[o*7+method]) return false;
		return !meet(leadsOfCourse(course, method), falseToCourse(course, method));
	}

	/** Renaming 5 and 6, or 2 and 3, turns any block into another as good, so only one varied course of each such group is tried */
	static boolean isFirstOfItsKind(int course)
	{
		int[] head = heads.get(firstHead[courses[course][0]]);
		for (int[] swap : new int[][]{{1,2,3,4,6,5,7,8}, {1,3,2,4,5,6,7,8}, {1,3,2,4,6,5,7,8}})
			if (courseOf[orbit[headIndex.get(key(rename(head, swap)))]]<course) return false;
		return true;
	}

	// ------------------------------------------------------------------ the varied course

	/** The methods which join the same lead heads as the given one, plain and called */
	static List<Integer> sameLeadHeads(int method)
	{
		List<Integer> same = new ArrayList<>();
		for (int m = 0; m<7; m++)
		{
			boolean ok = true;
			for (int h = 0; h<HEADS && ok; h++) ok = Arrays.equals(next[h][m], next[h][method]);
			if (ok) same.add(m);
		}
		return same;
	}

	/**
	 * Chooses the methods of the varied course in each part. There are 21 places, a lead in a part, and up to three methods for each, so
	 * every set of choices is the bits of a long. The place or piece of work with the fewest choices left is always settled first.
	 */
	static class Filler
	{
		final int[][] head = new int[7][3], chosen = new int[7][3];
		final List<Integer> group, methods;
		/** The choices which cannot go with each choice: another method at the same place, or a lead false to it */
		final long[] clash = new long[63];
		final int[][] rowsOf = new int[63][];

		Filler(int course, List<Integer> methods)
		{
			this.methods = methods;
			group = sameLeadHeads(methods.get(0));
			for (int i = 0; i<7; i++) for (int h = 0; h<HEADS; h++) if (orbit[h]==courses[course][i]) head[i][part[h]] = h;
			Map<Integer, Long> withRow = new HashMap<>();
			for (int x = 0; x<63; x++)
				if (x%3<group.size())
				{
					rowsOf[x] = Arrays.stream(lead(heads.get(head[x/9][x/3%3]), group.get(x%3))).mapToInt(VariedCourse::key).toArray();
					for (int row : rowsOf[x]) withRow.merge(row, 1L<<x, (a, b) -> a|b);
				}
			for (int x = 0; x<63; x++)
				if (rowsOf[x]!=null)
				{
					for (int row : rowsOf[x]) clash[x]|= withRow.get(row);
					clash[x] = (clash[x]|7L<<x/3*3)&~(1L<<x);
				}
		}
		/** True to the rows already rung, and with at least the work given. Without any other method of the group, if that can be done. */
		boolean fill(Set<Integer> rowsRung, Set<Integer> work)
		{
			long all = 0, varied = 0;
			for (int x = 0; x<63; x++)
				if (rowsOf[x]!=null && Arrays.stream(rowsOf[x]).noneMatch(rowsRung::contains))
				{
					all|= 1L<<x;
					if (methods.contains(group.get(x%3))) varied|= 1L<<x;
				}
			// one of each of these sets of choices is needed: a method at each place, each varied method at each lead, and the work
			List<Long> needs = new ArrayList<>();
			for (int i = 0; i<21; i++) needs.add(7L<<i*3);
			for (int i = 0; i<7; i++) for (int m : methods) needs.add(0b1001001L<<i*9+group.indexOf(m));
			for (int w : work)
			{
				long can = 0;
				for (int x = 0; x<63; x++) if (rowsOf[x]!=null && group.get(x%3)==w/100 && heads.get(head[x/9][x/3%3])[w%10]==w/10%10) can|= 1L<<x;
				needs.add(can);
			}
			long[] list = needs.stream().mapToLong(Long::longValue).toArray();
			return fill(varied, 0, list) || all!=varied && fill(all, 0, list);
		}
		private boolean fill(long left, long taken, long[] needs)
		{
			long next = 0;
			int fewest = 64;
			for (long need : needs)
				if ((need&taken)==0)
				{
					int n = Long.bitCount(need&left);
					if (n==0) return false;
					if (n<fewest) { fewest = n; next = need&left; }
				}
			if (next==0)
			{
				for (long t = taken; t!=0; t&= t-1) { int x = Long.numberOfTrailingZeros(t); chosen[x/9][x/3%3] = group.get(x%3); }
				return true;
			}
			for (; next!=0; next&= next-1)
			{
				int x = Long.numberOfTrailingZeros(next);
				if (fill(left&~clash[x], taken|1L<<x, needs)) return true;
				left&= ~(1L<<x);
			}
			return false;
		}
		int methodAt(int h) { for (int i = 0; i<7; i++) for (int p = 0; p<3; p++) if (head[i][p]==h) return chosen[i][p]; throw new IllegalStateException(); }
	}

	static List<Integer> workAt(int h, int method)
	{
		List<Integer> work = new ArrayList<>();
		for (int p = 1; p<8; p++) work.add(method*100+heads.get(h)[p]*10+p);
		return work;
	}

	// ------------------------------------------------------------------ the sets of courses

	record Design(List<Integer> varied, List<Integer> whole, List<Integer> split)
	{
		Design(String v, String w, String s) { this(methods(v), methods(w), methods(s)); }
		static List<Integer> methods(String s) { List<Integer> l = new ArrayList<>(); for (char c : s.toCharArray()) if (c!='-') l.add(NAMES.indexOf(c)); return l; }
		static String names(List<Integer> l) { StringBuilder s = new StringBuilder(); for (int m : l) s.append(NAMES.charAt(m)); return l.isEmpty() ? "-" : s.toString(); }
		List<Integer> methods() { List<Integer> l = new ArrayList<>(varied); l.addAll(whole); l.addAll(split); return l; }
		int work() { return 49*methods().size(); }
		public String toString() { return "varied "+names(varied)+", whole "+names(whole)+", split "+names(split); }
	}

	/** Each set has the varied course first, if there is one, then a course for each whole method */
	static List<int[]> courseSets(Design d, boolean oneOfEachKind)
	{
		List<int[]> sets = new ArrayList<>();
		if (d.varied.isEmpty()) { pick(d, new int[d.whole.size()], 0, 0, new long[WORDS], oneOfEachKind, sets); return sets; }
		for (int c = 0; c<COURSES; c++)
		{
			if (oneOfEachKind && !isFirstOfItsKind(c)) continue;
			if (!new Filler(c, d.varied).fill(Set.of(), Set.of())) continue;
			long[] bad = new long[WORDS];
			for (int m : d.varied) or(bad, falseToCourse(c, m));
			int[] set = new int[d.whole.size()+1];
			set[0] = c;
			pick(d, set, 1, 1, bad, false, sets);
		}
		return sets;
	}
	private static void pick(Design d, int[] set, int i, int varied, long[] bad, boolean oneOfEachKind, List<int[]> sets)
	{
		if (i==set.length) { sets.add(set.clone()); return; }
		int m = d.whole.get(i-varied);
		next: for (int c = 0; c<COURSES; c++)
		{
			for (int j = 0; j<i; j++) if (set[j]==c) continue next;
			if (oneOfEachKind && i==0 && !isFirstOfItsKind(c)) continue;
			if (!courseIsTrue(c, m) || meet(leadsOfCourse(c, m), bad)) continue;
			long[] b = bad.clone();
			or(b, falseToCourse(c, m));
			set[i] = c;
			pick(d, set, i+1, varied, b, oneOfEachKind, sets);
		}
	}

	// ------------------------------------------------------------------ joining a set up

	static class Totals
	{
		final AtomicLong nodes = new AtomicLong(), blocks = new AtomicLong(), notFilled = new AtomicLong();
		final Set<String> peals = ConcurrentHashMap.newKeySet();
		final Map<Integer,Integer> blocksByLeads = new ConcurrentSkipListMap<>();
		final AtomicInteger leastMissing = new AtomicInteger(FAR);
		final Set<String> blockStrings = ConcurrentHashMap.newKeySet();
		boolean keepBlocks = false;
		/** Whether the block must do what the varied course could not for the helped method. Off only for a test: then any block is tried. */
		boolean demandHelped = true;
	}

	static class Joiner
	{
		/** The share of the work is decided after this many linking leads */
		static final int SHARE_DEPTH = 4;
		final Design d; final int[] set; final int maxLinks, share, shares; final Totals totals; final boolean prune;
		final int variedMethod, startOrbit, startHead;
		final int[] need = new int[ORBITS], linksTo = new int[ORBITS], nearest = new int[COURSES], wayBack = new int[ORBITS];
		final boolean[] rung = new boolean[ORBITS], owed = new boolean[ORBITS], courseBegun = new boolean[COURSES], isSplit = new boolean[7];
		final int[] missing = new int[7], splitLeads = new int[7], split;
		/** For each split method and piece of work, a lead which could do it when last looked for */
		final int[][] witness = new int[7][28];
		final int[] path = new int[ORBITS];
		final long[][] taken;
		int pathLength = 0, left, links = 0, run = 0, debt = 0, splitLeadsNeeded = 0;
		long nodes = 0, shareCount = 0;
		/** The split method which may be rung in the varied course, or -1; which of its leads there are still true; what those could do */
		int helped = -1, open = 127;
		final int[] couldDo = new int[128], closes;
		boolean possible = true;

		Joiner(Design d, int[] set, int maxLeads, int share, int shares, boolean prune, Totals totals)
		{
			split = d.split.stream().mapToInt(Integer::intValue).toArray();
			this.d = d; this.set = set; this.share = share; this.shares = shares; this.totals = totals; this.prune = prune;
			maxLinks = maxLeads-7*set.length;
			left = 7*set.length;
			variedMethod = d.varied.isEmpty() ? -1 : d.varied.get(0);
			taken = new long[Math.max(maxLinks, 0)+2][WORDS];
			Arrays.fill(need, NOT_NEEDED);
			int v = d.varied.isEmpty() ? 0 : 1;
			for (int i = 0; i<set.length; i++)
				for (int o : courses[set[i]])
				{
					need[o] = i<v ? VARIED : d.whole.get(i-v);
					for (int m : i<v ? d.varied : List.of(need[o])) or(taken[0], falseTo[o*7+m]);
				}
			for (int f : d.split) { isSplit[f] = true; missing[f] = (1<<28)-1; }
			closes = findHelp();
			for (int f : split) countSplitLeads(f);
			findLinks();
			findWaysBack();
			startOrbit = courses[set[0]][0];
			startHead = firstHead[startOrbit];
			courseBegun[set[0]] = true;
			for (int c : set)
			{
				nearest[c] = FAR;
				for (int o : courses[c]) nearest[c] = Math.min(nearest[c], linksTo[o]);
				if (nearest[c]==FAR) possible = false;
				else if (c!=set[0]) debt+= nearest[c];
			}
			if (prune && !splitCanFinish(taken[0])) possible = false;
		}

		int methodAt(int o) { return need[o]==VARIED ? variedMethod : need[o]; }

		/**
		 * Each lead of the varied course has a part to spare for the helped method when two methods vary, so it may do its work for 5, 6 and 7
		 * at any lead where it is true. A changing bell's place is done for all three bells only by the three leads which have one there.
		 * Returns, for each lead of the block, which leads of the helped method in the varied course it is false to.
		 */
		private int[] findHelp()
		{
			if (d.varied.size()!=2) return null;
			for (int f : d.split) if (sameLeadHeads(variedMethod).contains(f)) helped = f;
			if (helped<0) return null;
			int[] closes = new int[LEADS];
			for (int i = 0; i<7; i++)
			{
				int x = courses[set[0]][i]*7+helped;
				for (int y = 0; y<LEADS; y++) if (get(falseTo[x], y)) closes[y]|= 1<<i;
			}
			for (int i = 1; i<set.length; i++) for (int o : courses[set[i]]) open&= ~closes[o*7+d.whole.get(i-1)];
			for (int s = 0; s<128; s++)
				for (int w = 0; w<28; w++)
				{
					int n = 0;
					for (int i = 0; i<7; i++) if ((s>>i&1)!=0) n+= workOf[courses[set[0]][i]*7+helped]>>w&1;
					if (n>=(w<21 ? 1 : 3)) couldDo[s]|= 1<<w;
				}
			return closes;
		}
		/** The work of a split method which only leads still to come can do */
		private int lacking(int f) { return f!=helped ? missing[f] : totals.demandHelped ? missing[f]&~couldDo[open] : 0; }
		private void countSplitLeads(int f) { int n = leadsNeeded(lacking(f)); splitLeadsNeeded+= n-splitLeads[f]; splitLeads[f] = n; }

		/** The fewest linking leads it takes to come into each needed lead by way of a call from some other */
		private void findLinks()
		{
			int[] dist = new int[ORBITS];
			Arrays.fill(dist, FAR);
			Arrays.fill(linksTo, FAR);
			ArrayDeque<Integer> queue = new ArrayDeque<>();
			for (int o = 0; o<ORBITS; o++)
				if (need[o]!=NOT_NEEDED) for (int c = 1; c<3; c++) reach(next[firstHead[o]][methodAt(o)][c], 0, dist, queue);
			while (!queue.isEmpty())
			{
				int o = queue.poll();
				for (int m = 0; m<7; m++)
					if (trueInItself[o*7+m] && !get(taken[0], o*7+m))
						for (int c = 0; c<3; c++) reach(next[firstHead[o]][m][c], dist[o], dist, queue);
			}
		}
		private void reach(int h, int links, int[] dist, Deque<Integer> queue)
		{
			if (h<0) return;
			int o = orbit[h];
			if (need[o]!=NOT_NEEDED) linksTo[o] = Math.min(linksTo[o], links);
			else if (links+1<dist[o]) { dist[o] = links+1; queue.add(o); }
		}

		/** The fewest linking leads, counting the one rung there, from each link to any needed lead */
		private void findWaysBack()
		{
			Arrays.fill(wayBack, FAR);
			for (int o = 0; o<ORBITS; o++) if (need[o]!=NOT_NEEDED) wayBack[o] = 0;
			for (boolean changed = true; changed; )
			{
				changed = false;
				for (int o = 0; o<ORBITS; o++)
					if (need[o]==NOT_NEEDED)
						for (int m = 0; m<7; m++)
							if (trueInItself[o*7+m] && !get(taken[0], o*7+m))
								for (int c = 0; c<3; c++)
								{
									int g = next[firstHead[o]][m][c];
									if (g>=0 && wayBack[orbit[g]]+1<wayBack[o]) { wayBack[o] = wayBack[orbit[g]]+1; changed = true; }
								}
			}
		}
		/** Whether there are links enough to get back to a needed lead from the one with this head */
		private boolean canReturn(int h) { return !prune || links+wayBack[orbit[h]]<=maxLinks; }

		/** Each lead does one place of each of 5, 6 and 7, and three places for the other bells */
		static int leadsNeeded(int missing)
		{
			return Math.max(Math.max(Integer.bitCount(missing&127), Integer.bitCount(missing>>7&127)),
					Math.max(Integer.bitCount(missing>>14&127), (Integer.bitCount(missing>>21)+2)/3));
		}
		private boolean splitCanFinish(long[] taken)
		{
			for (int f : split)
				work: for (int q = lacking(f); q!=0; q&= q-1)
				{
					int w = Integer.numberOfTrailingZeros(q), last = witness[f][w];
					long[] with = leadsWithWork[f][w];
					if (get(with, last) && !get(taken, last)) continue;
					for (int i = 0; i<WORDS; i++)
					{
						long left = with[i]&~taken[i];
						if (left!=0) { witness[f][w] = i*64+Long.numberOfTrailingZeros(left); continue work; }
					}
					return false;
				}
			return true;
		}
		/** The links in the run being rung may be part of what is owed, for one lead only */
		private boolean fits()
		{
			if (links>maxLinks) return false;
			return !prune || (links+splitLeadsNeeded<=maxLinks && links-run+debt<=maxLinks);
		}

		void search() { if (possible && maxLinks>=0) go(startHead); totals.nodes.addAndGet(nodes); }

		private void finished(int h)
		{
			if (left>0 || part[h]==part[startHead]) return;
			int n = 0;
			for (int f : d.split) n+= Integer.bitCount(lacking(f));
			final int miss = n;
			totals.leastMissing.updateAndGet(x -> Math.min(x, miss));
			if (n==0) block();
		}

		private void go(int h)
		{
			nodes++;
			int o = orbit[h];
			if (need[o]!=NOT_NEEDED) goNeeded(h, o); else goLink(h, o);
		}

		private void goNeeded(int h, int o)
		{
			if (rung[o]) return;
			int m = methodAt(o), course = courseOf[o], plainNext = orbit[next[h][m][0]], debtWas = debt, runWas = run;
			boolean begins = !courseBegun[course];
			rung[o] = true; left--; run = 0;
			if (begins) { courseBegun[course] = true; debt-= nearest[course]; }
			if (owed[o]) debt-= linksTo[o];
			int debtHere = debt;
			for (int c = 0; c<3; c++)
			{
				int g = next[h][m][c];
				if (g<0) continue;
				// Calling here means the next lead of the course must be come into some other way
				boolean owes = c>0 && !rung[plainNext] && !owed[plainNext] || c>0 && plainNext==startOrbit && !owed[plainNext];
				debt = debtHere;
				if (owes) { owed[plainNext] = true; debt+= linksTo[plainNext]; }
				path[pathLength++] = m*3+c;
				if (orbit[g]==startOrbit) finished(g); else if (fits() && canReturn(g)) go(g);
				pathLength--;
				if (owes) owed[plainNext] = false;
			}
			debt = debtWas; run = runWas; rung[o] = false; left++;
			if (begins) courseBegun[course] = false;
		}

		private void goLink(int h, int o)
		{
			if (links>=maxLinks) return;
			if (links==SHARE_DEPTH && shareCount++%shares!=share) return;
			long[] before = taken[links], after = taken[links+1];
			links++; run++;
			for (int m = 0; m<7; m++)
			{
				int x = o*7+m;
				if (!trueInItself[x] || get(before, x)) continue;
				int missingWas = missing[m], openWas = open;
				if (isSplit[m]) missing[m]&= ~workOf[x];
				if (helped>=0) open&= ~closes[x];
				boolean changed = missing[m]!=missingWas, closed = open!=openWas;
				if (changed) countSplitLeads(m);
				if (closed) countSplitLeads(helped);
				if (fits())
				{
					for (int i = 0; i<WORDS; i++) after[i] = before[i]|falseTo[x][i];
					for (int z = 0; z<7; z++) set(after, o*7+z);
					if (!prune || splitCanFinish(after))
						for (int c = 0; c<3; c++)
						{
							int g = next[h][m][c];
							if (g<0 || !canReturn(g)) continue;
							path[pathLength++] = m*3+c;
							if (orbit[g]==startOrbit) finished(g); else go(g);
							pathLength--;
						}
				}
				missing[m] = missingWas; open = openWas;
				if (changed) countSplitLeads(m);
				if (closed) countSplitLeads(helped);
			}
			links--; run--;
		}

		/** All the courses are rung and joined up, and the split methods have all their work: now choose the methods of the varied course, and prove the peal */
		private void block()
		{
			StringBuilder one = new StringBuilder();
			for (int i = 0, h = startHead; i<pathLength; i++)
			{
				int m = path[i]/3, c = path[i]%3;
				one.append(need[orbit[h]]==VARIED ? '*' : NAMES.charAt(m));
				if (c>0) one.append(CALLS.charAt(c));
				h = next[h][m][c];
			}
			if (totals.keepBlocks && helped<0) totals.blockStrings.add(Arrays.toString(set)+" "+one);
			Filler filler = null;
			if (!d.varied.isEmpty())
			{
				Set<Integer> rows = new HashSet<>(), work = new HashSet<>();
				for (List<Integer> l : List.of(d.varied, d.whole, d.split))
					for (int m : l) for (int b = 2; b<=8; b++) for (int p = 1; p<8; p++) work.add(m*100+b*10+p);
				for (int p = 0, h = startHead; p<3; p++)
					for (int i = 0; i<pathLength; i++)
					{
						int m = path[i]/3;
						if (need[orbit[h]]!=VARIED) { for (int[] row : lead(heads.get(h), m)) rows.add(key(row)); work.removeAll(workAt(h, m)); }
						h = next[h][m][path[i]%3];
					}
				filler = new Filler(set[0], d.varied);
				if (!filler.fill(rows, work)) { totals.notFilled.incrementAndGet(); return; }
			}
			if (totals.keepBlocks && helped>=0) totals.blockStrings.add(Arrays.toString(set)+" "+one);
			StringBuilder peal = new StringBuilder();
			for (int p = 0, h = startHead; p<3; p++)
			{
				for (int i = 0; i<pathLength; i++)
				{
					int m = path[i]/3, c = path[i]%3;
					peal.append(NAMES.charAt(need[orbit[h]]==VARIED ? filler.methodAt(h) : m));
					if (c>0) peal.append(CALLS.charAt(c));
					h = next[h][m][c];
				}
				peal.append(" | ");
			}
			Proof proof = prove(heads.get(startHead), peal.toString(), d.methods());
			if (!proof.isPeal(d.work())) throw new IllegalStateException("The search and the proof disagree: "+proof+" "+peal);
			if (totals.peals.add(peal.toString()))
			{
				totals.blocks.incrementAndGet();
				totals.blocksByLeads.merge(pathLength, 1, Integer::sum);
				if (totals.peals.size()<=20000) System.out.println("PEAL "+proof.length+" from "+key(heads.get(startHead))+" "+d+": "+peal);
			}
		}
	}

	static Totals run(Design d, List<int[]> sets, int maxLeads, int threads, boolean prune, boolean keepBlocks) throws Exception { return run(d, sets, maxLeads, threads, prune, keepBlocks, true); }
	static Totals run(Design d, List<int[]> sets, int maxLeads, int threads, boolean prune, boolean keepBlocks, boolean demandHelped) throws Exception
	{
		Totals totals = new Totals();
		totals.keepBlocks = keepBlocks;
		totals.demandHelped = demandHelped;
		int shares = maxLeads-7*(d.whole.size()+Math.min(1, d.varied.size()))>14 ? 24 : 1;
		ExecutorService pool = Executors.newFixedThreadPool(threads);
		List<Future<?>> jobs = new ArrayList<>();
		for (int[] set : sets)
			for (int i = 0; i<shares; i++) { int share = i; jobs.add(pool.submit(() -> new Joiner(d, set, maxLeads, share, shares, prune, totals).search())); }
		pool.shutdown();
		for (Future<?> job : jobs) job.get(); // passes on any failure, so that a search which did not finish cannot look like one which found nothing
		return totals;
	}

	static void report(Design d, int maxLeads, int nSets, Totals t, long millis)
	{
		System.out.printf("%s, up to %d leads (%d changes): %d sets, all searched; %d peals %s; %d blocks whose varied course could not be filled; fewest pieces short %s; %.1fM nodes, %.1f s%n",
				d, maxLeads, maxLeads*96, nSets, t.blocks.get(), t.blocksByLeads, t.notFilled.get(), t.leastMissing.get()==FAR ? "-" : t.leastMissing.get(), t.nodes.get()/1e6, millis/1e3);
	}

	public static void main(String[] a) throws Exception
	{
		buildTables();
		if (a[0].equals("sets")) countSets();
		else if (a[0].equals("check")) check(a[1], Integer.parseInt(a[2]));
		else
		{
			Design d = new Design(a[0], a[1], a[2]);
			long t = System.currentTimeMillis();
			List<int[]> sets = courseSets(d, true);
			report(d, Integer.parseInt(a[3]), sets.size(), run(d, sets, Integer.parseInt(a[3]), Integer.parseInt(a[4]), true, false), System.currentTimeMillis()-t);
		}
	}

	static void countSets()
	{
		for (String varied : new String[]{"CSY", "CS", "CY", "SY", "EL"})
			for (int q = 0; q<128; q++)
			{
				String whole = "", split = "";
				for (int m = 0; m<7; m++)
					if (varied.indexOf(NAMES.charAt(m))<0) { if ((q>>m&1)==1) whole+= NAMES.charAt(m); else split+= NAMES.charAt(m); }
					else if ((q>>m&1)==1) whole = null;
				if (whole==null || whole.contains("null") || split.length()>1) continue;
				Design d = new Design(varied, whole, split);
				System.out.println(d+": "+courseSets(d, false).size()+" sets, "+courseSets(d, true).size()+" with one varied course of each kind");
			}
	}

	// ------------------------------------------------------------------ tests

	static String rotated(String block)
	{
		List<String> leads = new ArrayList<>();
		java.util.regex.Matcher m = java.util.regex.Pattern.compile("[A-Z*][-']?").matcher(block);
		while (m.find()) leads.add(m.group());
		String best = null;
		for (int i = 0; i<leads.size(); i++)
		{
			Collections.rotate(leads, 1);
			String s = String.join("", leads);
			if (best==null || s.compareTo(best)<0) best = s;
		}
		return best;
	}

	static void check(String test, int threads) throws Exception
	{
		if (test.equals("1")) checkWilson(threads);
		else if (test.equals("2")) checkCutting(threads);
		else if (test.equals("3")) checkSplitting(threads);
		else checkHelp(threads);
	}

	static void checkWilson(int threads) throws Exception
	{
		// 1. David B Wilson's exact peal without London, with Superlative declared split
		String wilson = "E-Y'E-CCCCCCC-O-BBBBBBB'O-SE-OOOOOOO-EEEEEEE'SSS'SSS-SE-YYYYYYY'BS'E";
		Design d = new Design("-", "BCEYO", "S");
		Map<Integer,Integer> wholeCourse = new HashMap<>();
		java.util.regex.Matcher m = java.util.regex.Pattern.compile("([A-Z])([-']?)").matcher(wilson);
		int h = headIndex.get(12345678), sevens = 0;
		Map<Integer,Map<Integer,Integer>> byMethod = new HashMap<>();
		while (m.find())
		{
			int method = NAMES.indexOf(m.group(1));
			byMethod.computeIfAbsent(method, k -> new HashMap<>()).merge(courseOf[orbit[h]], 1, Integer::sum);
			h = next[h][method][m.group(2).isEmpty() ? 0 : CALLS.indexOf(m.group(2))];
		}
		int[] set = new int[5];
		for (int i = 0; i<5; i++) for (Map.Entry<Integer,Integer> e : byMethod.get(d.whole.get(i)).entrySet()) if (e.getValue()==7) set[i] = e.getKey();
		long t = System.currentTimeMillis();
		Totals totals = run(d, List.of(set), 53, threads, true, true);
		boolean found = false;
		for (String s : totals.blockStrings) found|= rotated(s.substring(s.indexOf(']')+1)).equals(rotated(wilson));
		System.out.printf("Wilson's peal found: %b (%d blocks, %.1f s)%n", found, totals.blockStrings.size(), (System.currentTimeMillis()-t)/1e3);

	}

	static void checkCutting(int threads) throws Exception
	{
		// 2. Cutting branches must lose nothing: the same blocks with and without it
		for (String[] x : new String[][]{{"EL", "BS", "-", "28"}, {"CY", "BE", "-", "27"}, {"SY", "BC", "-", "27"}, {"CSY", "BO", "-", "27"}})
		{
			Design e = new Design(x[0], x[1], x[2]);
			List<int[]> sets = courseSets(e, true);
			Set<String> cut = run(e, sets, Integer.parseInt(x[3]), threads, true, true).blockStrings, uncut = run(e, sets, Integer.parseInt(x[3]), threads, false, true).blockStrings;
			System.out.println(e+", "+x[3]+" leads: "+cut.size()+" blocks, "+uncut.size()+" without cutting, same: "+cut.equals(uncut));
		}

	}

	static void checkSplitting(int threads) throws Exception
	{
		// 3. Blocks with a varied course and whole courses must be found again when one of the whole methods is declared split.
		// Only the sets of courses which the known blocks have are tried, as any others could only find more
		for (String[] x : new String[][]{{"EL", "BSO", "BS", "O", "35"}, {"CY", "BE", "B", "E", "27"}, {"SY", "BC", "B", "C", "27"}, {"EL", "BS", "B", "S", "27"}})
		{
			Design all = new Design(x[0], x[1], "-"), some = new Design(x[0], x[2], x[3]);
			int most = Integer.parseInt(x[4]);
			Set<String> known = new HashSet<>(), again = new HashSet<>(), theirSets = new HashSet<>();
			for (String s : run(all, courseSets(all, true), most, threads, true, true).blockStrings)
			{
				known.add(rotated(s.substring(s.indexOf(']')+1)));
				theirSets.add(s.substring(0, s.lastIndexOf(',', s.indexOf(']')))+"]");
			}
			List<int[]> sets = courseSets(some, true);
			sets.removeIf(set -> !theirSets.contains(Arrays.toString(set)));
			for (String s : run(some, sets, most, threads, true, true).blockStrings) again.add(rotated(s.substring(s.indexOf(']')+1)));
			int missed = 0;
			for (String s : known) if (!again.contains(s)) missed++;
			System.out.println(all+" then "+some+", "+most+" leads: "+known.size()+" known, "+missed+" missed");
		}
	}

	static void checkHelp(int threads) throws Exception
	{
		// 4. A split method rung partly in the varied course. Only the sets of courses with known blocks are used.
		// Every block which joins up is tried the second time, whatever that method lacks
		for (String[] x : new String[][]{{"CY", "BO", "S", "27"}, {"CS", "BO", "Y", "27"}, {"SY", "BO", "C", "27"}})
		{
			Design e = new Design(x[0], x[1], x[2]), all = new Design("CSY", x[1], "-");
			int most = Integer.parseInt(x[3]);
			Set<String> known = run(all, courseSets(all, true), most, threads, true, true).blockStrings;
			List<int[]> sets = courseSets(e, true);
			sets.removeIf(set -> known.stream().noneMatch(s -> s.startsWith(Arrays.toString(set)+" ")));
			Totals cut = run(e, sets, most, threads, true, true), uncut = run(e, sets, most, threads, true, true, false);
			int missed = 0;
			for (String s : known) if (!cut.blockStrings.contains(s)) missed++;
			System.out.println(e+", "+most+" leads: "+cut.blockStrings.size()+" blocks, "+uncut.blockStrings.size()+" trying every block, same: "+cut.blockStrings.equals(uncut.blockStrings)
					+"; "+known.size()+" known with all three varied, "+missed+" missed; could not be filled "+cut.notFilled+" and "+uncut.notFilled);
		}
	}
}
