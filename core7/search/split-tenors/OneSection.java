import net.snowtiger.ringing.Row;
import net.snowtiger.spliced.score.MusicCompLib;

import java.nio.file.*;
import java.util.*;
import java.util.concurrent.atomic.*;

/**
 * Looks for peals of the Core 7 in three parts with one substitution: a section of a few leads, without a call inside it, whose methods differ from part to part.
 * The rest of the block is the same in every part, and has the tenors together. The section may have them split, as in CompLib 149367.
 * The section may be different in all three parts (kinds=3), be the same in two of them (kinds=2), or be the same in all, for an exact three-part (kinds=1).
 *
 * Bells 2, 3 and 4 change places from part to part; any other three would give the same peals with the bells renamed.
 *
 * It anneals, so it can find peals but cannot show that there are none. Each lead outside the section stands for the same lead in all three
 * parts; a change takes a few out and puts in another way between the same two lead heads. Other changes alter the methods of the section.
 * The cost of each is worked out from the leads which change. Poor balance, and more than four leads of a method together, cost a little as
 * well. Every peal is rung and proved on its own from its methods and calls before it is shown.
 *
 * With -Deach=true the section is always seven leads, with Cambridge, Superlative and Yorkshire each in one of the parts at every lead, and the rest
 * of the block only has leads which are true to all of them. That does nearly all the work of the three methods, and searches much faster.
 * Only a whole course of each does all of it, so for a spliced section some of them must be rung outside it.
 *
 * Every place for the section has a short run, then the best quarter have one four times as long, and so on. Once a place has been tried, half of
 * its runs start from its best block.
 *
 * Arguments: threads and seconds, then any of these with the value wanted, such as kinds=2: kinds; cold, hot, again (temperatures; again is for shaking a good block); work, run, balance
 * (the weights of a missing piece of work, a lead after the fourth together of a method, and a lead fewer of a method than wanted; a false pair
 * of leads has 1); each (the leads wanted of each method); least, most (leads in the peal); moves (millions in the first runs); random (seed);
 * split (1 for only sections with the tenors split, 0 for all); from (a file of peals or near misses to start from, as in results/one-substitution-peals.txt). Or: check, which tests the counting.
 */
public class OneSection
{
	static final String NAMES = "BCESYLO", CALLS = "p-'";
	static final String[] NOTATION = {"-58-14.58-58.36.14-14.58-14-18", "-38-14-1258-36-14-58-16-78", "-38-14-56-16-12-58-14-58", "-36-14-58-36-14-58-36-78",
			"-38-14-58-16-12-38-14-78", "38-38.14-12-38.14-14.58.16-16.58", "-56-14-56-38-14-58-14-58"};
	static final String[] LEAD_END = {"18", "12", "12", "12", "12", "12", "18"};
	static final int YORKSHIRE = 4, HEADS = 5040, TOGETHER = 840, LEADS = TOGETHER*7, LONGEST = 64;

	// ------------------------------------------------------------------ ringing

	static final List<List<String>> changes = new ArrayList<>();
	static
	{
		for (String s : NOTATION)
		{
			List<String> half = new ArrayList<>(), all;
			for (String x : s.replace("-", ".x.").split("\\.")) if (!x.isEmpty()) half.add(x.equals("x") ? "" : x);
			all = new ArrayList<>(half);
			for (int i = half.size()-2; i>=0; i--) all.add(half.get(i));
			if (all.size()!=31) throw new IllegalStateException(s);
			changes.add(all);
		}
	}
	static int[] change(int[] row, String places)
	{
		int[] to = row.clone();
		for (int i = 1; i<=8; )
			if (places.indexOf('0'+i)>=0) i++; else { to[i-1] = row[i]; to[i] = row[i-1]; i+= 2; }
		return to;
	}
	static int[][] lead(int[] head, int method)
	{
		int[][] rows = new int[32][];
		rows[0] = head;
		for (int i = 0; i<31; i++) rows[i+1] = change(rows[i], changes.get(method).get(i));
		return rows;
	}
	static int[] nextHead(int[] leadEnd, int method, int call) { return change(leadEnd, call==1 ? "14" : call==2 ? "1234" : LEAD_END[method]); }
	static int key(int[] row) { int k = 0; for (int b : row) k = k*10+b; return k; }

	/** Rings a peal written as methods and calls. Whether it is true, comes round, and has all the work. Uses none of the tables. */
	static boolean isPeal(String marked)
	{
		String peal = marked.replaceAll("[\\[\\]]", "");
		int[] start = {1, 2, 3, 4, 5, 6, 7, 8}, head = start;
		Set<Integer> rows = new HashSet<>(), work = new HashSet<>();
		int length = 0;
		for (int i = 0; i<peal.length(); )
		{
			int m = NAMES.indexOf(peal.charAt(i++)), c = 0;
			if (i<peal.length() && CALLS.indexOf(peal.charAt(i))>0) c = CALLS.indexOf(peal.charAt(i++));
			int[][] rung = lead(head, m);
			for (int[] row : rung) { rows.add(key(row)); length++; }
			for (int p = 1; p<8; p++) work.add(m*100+head[p]*10+p);
			head = nextHead(rung[31], m, c);
		}
		return length>=5000 && rows.size()==length && work.size()==343 && key(head)==12345678;
	}

	// ------------------------------------------------------------------ tables
	// A lead is its head*7+method, with only the 840 heads which have the tenors together. A threesome is a lead in all three parts.

	static final int[][] heads = new int[HEADS][];
	static final Map<Integer, Integer> headIndex = new HashMap<>();
	/** For all 5040 heads, the next by head*21+method*3+call, and the same head a part later */
	static final int[] anyNext = new int[HEADS*21], turned = new int[HEADS];
	/** The heads with the tenors together, and where each of the 5040 is in that list, or -1 */
	static final int[] togetherHead = new int[TOGETHER], togetherIndex = new int[HEADS];
	/** The next of the 840, or -1, by lead*3+call */
	static final int[] next = new int[LEADS*3];
	/** The threesome which a lead is in, or -1 if that is false to itself; and the leads of each */
	static final int[] threesome = new int[LEADS];
	static int[][] leadsOf;
	static int threesomes, words;
	/** The other threesomes which each is false to, as bits */
	static long[][] falseTo;
	/** The pieces of work of each threesome, where bells 2, 3 and 4 count as one: method*35+bell*7+place */
	static int[][] workOf;
	static final int[] methodOf = new int[LEADS];
	static final Map<Integer, List<Integer>> threesomesWith = new HashMap<>();
	/** The leads and calls from each of the 840 heads, as lead*3+call, and the heads before it */
	static final int[][] ways = new int[TOGETHER][], comesFrom = new int[TOGETHER][];
	/** The fewest leads from each of them to each other */
	static final byte[][] apart = new byte[TOGETHER][TOGETHER];
	static final int WORK = 7*35;
	static final MusicCompLib scorer = new MusicCompLib();

	static void addHeads(int[] row, int from)
	{
		if (from==8) { heads[headIndex.size()] = row.clone(); headIndex.put(key(row), headIndex.size()); return; }
		for (int i = from; i<8; i++)
		{
			int[] swapped = row.clone();
			swapped[from] = row[i]; swapped[i] = row[from];
			addHeads(swapped, from+1);
		}
	}
	static int renamed(int head, int... names)
	{
		int[] row = new int[8];
		for (int i = 0; i<8; i++) row[i] = names[heads[head][i]-1];
		return headIndex.get(key(row));
	}
	static boolean together(int[] head)
	{
		int[] coursing = {2, 4, 6, 8, 7, 5, 3};
		int seven = -1, eight = -1;
		for (int i = 0; i<7; i++) { if (head[coursing[i]-1]==7) seven = i; if (head[coursing[i]-1]==8) eight = i; }
		return Math.floorMod(seven-eight, 7)==1;
	}
	static int musicOf(int key) { return scorer.countMusic(new Row(""+key)); }

	static void buildTables()
	{
		addHeads(new int[]{1, 2, 3, 4, 5, 6, 7, 8}, 1);
		int n = 0;
		for (int h = 0; h<HEADS; h++)
		{
			turned[h] = renamed(h, 1, 4, 2, 3, 5, 6, 7, 8);
			togetherIndex[h] = -1;
			if (together(heads[h])) { togetherHead[n] = h; togetherIndex[h] = n++; }
			for (int m = 0; m<7; m++)
			{
				int[] leadEnd = lead(heads[h], m)[31];
				for (int c = 0; c<3; c++) anyNext[h*21+m*3+c] = headIndex.get(key(nextHead(leadEnd, m, c)));
			}
		}
		if (n!=TOGETHER) throw new IllegalStateException("Heads with the tenors together: "+n);
		for (int x = 0; x<LEADS; x++)
			for (int c = 0; c<3; c++) next[x*3+c] = togetherIndex[anyNext[togetherHead[x/7]*21+x%7*3+c]];

		Arrays.fill(threesome, -2);
		List<int[]> leads = new ArrayList<>();
		List<int[]> rows = new ArrayList<>();
		for (int x = 0; x<LEADS; x++)
		{
			if (threesome[x]!=-2) continue;
			int[] three = {x, 0, 0};
			for (int p = 1; p<3; p++) three[p] = togetherIndex[turned[togetherHead[three[p-1]/7]]]*7+x%7;
			Set<Integer> all = new HashSet<>();
			for (int y : three) for (int[] row : lead(heads[togetherHead[y/7]], y%7)) all.add(key(row));
			for (int y : three) threesome[y] = all.size()==96 ? leads.size() : -1;
			if (all.size()<96) continue;
			leads.add(three);
			rows.add(all.stream().mapToInt(Integer::intValue).toArray());
		}
		threesomes = leads.size();
		words = (threesomes+63)/64;
		leadsOf = leads.toArray(new int[0][]);
		for (int t = 0; t<threesomes; t++) for (int k : rows.get(t)) threesomesWith.computeIfAbsent(k, z -> new ArrayList<>()).add(t);
		falseTo = new long[threesomes][words];
		for (List<Integer> same : threesomesWith.values()) for (int t : same) for (int u : same) if (t!=u) falseTo[t][u>>6]|= 1L<<u;
		workOf = new int[threesomes][7];
		for (int t = 0; t<threesomes; t++)
			for (int p = 1; p<8; p++)
			{
				int x = leadsOf[t][0];
				workOf[t][p-1] = x%7*35+Math.max(0, heads[togetherHead[x/7]][p]-4)*7+p-1;
			}
		List<Set<Integer>> from = new ArrayList<>();
		for (int i = 0; i<TOGETHER; i++) from.add(new TreeSet<>());
		for (int x = 0; x<LEADS; x++) methodOf[x] = x%7;
		for (int a = 0; a<TOGETHER; a++)
		{
			int[] w = new int[21];
			int k = 0;
			for (int z = 0; z<21; z++)
			{
				if (threesome[a*7+z/3]<0) continue;
				w[k++] = a*21+z;
				if (next[a*21+z]>=0) from.get(next[a*21+z]).add(a);
			}
			ways[a] = Arrays.copyOf(w, k);
		}
		for (int a = 0; a<TOGETHER; a++) comesFrom[a] = from.get(a).stream().mapToInt(Integer::intValue).toArray();
		for (int a = 0; a<TOGETHER; a++) measure(ways, a, apart[a]);
	}
	/** The fewest leads from a head to each of the others, or 100 */
	static void measure(int[][] ways, int a, byte[] d)
	{
		Arrays.fill(d, (byte)100);
		d[a] = 0;
		int[] queue = new int[TOGETHER];
		int k = 1;
		queue[0] = a;
		for (int i = 0; i<k; i++)
			for (int w : ways[queue[i]]) if (next[w]>=0 && d[next[w]]==100) { d[next[w]] = (byte)(d[queue[i]]+1); queue[k++] = next[w]; }
	}

	// ------------------------------------------------------------------ the section which differs

	static final int END = -2, MOST_IN_ROW = 10;
	/** Whether the section is seven leads, each with Cambridge, Superlative and Yorkshire in one part each */
	static final boolean EACH = Boolean.getBoolean("each");

	/**
	 * Where the section goes: the head it starts from in the first part, and the head after it. Its leads are plain up to the last, which is called
	 * so as to come out. So it keeps to seven heads in each part, with seven methods: a lead of it is part*49+(which of the seven)*7+method.
	 */
	static class Section
	{
		final int start, out;
		final boolean split;
		final int[] nodes = new int[7];
		/** Which of the seven heads follows each lead, and the call which comes out after it, or -1 */
		final int[] plainTo = new int[49], callOut = new int[49];
		/** The leads of the section, in any part, which each threesome is false to, and each other, as bits; and the pieces of work of each */
		long[][] falseToThree, falseToLead;
		final int[][] work = new int[147][7];
		/** The fewest leads from each of the 840 heads to the section in the next part */
		final byte[] toEnd = new byte[TOGETHER];
		final int end;
		boolean possible;
		/** As the tables of the same names, but when the section has one each of C, S and Y at every lead, without the leads which are false to any of them */
		int[][] ways = OneSection.ways;
		byte[][] apart = OneSection.apart;

		Section(int start, int out)
		{
			this.start = start; this.out = out;
			split = togetherIndex[start]<0;
			end = turned[start];
			int h = start;
			for (int i = 0; i<7; i++) { nodes[i] = h; h = anyNext[h*21+YORKSHIRE*3]; }
			for (int i = 0; i<7; i++)
				for (int m = 0; m<7; m++)
				{
					int to = anyNext[nodes[i]*21+m*3];
					callOut[i*7+m] = -1;
					for (int j = 0; j<7; j++) if (nodes[j]==to) plainTo[i*7+m] = j;
					for (int c = 0; c<3; c++) if (anyNext[nodes[i]*21+m*3+c]==out) { callOut[i*7+m] = c; possible = true; }
				}
			Arrays.fill(toEnd, (byte)100);
			int[] queue = new int[TOGETHER];
			int n = 0;
			for (int a = 0; a<TOGETHER; a++)
				for (int w : ways[a]) if (anyNext[togetherHead[a]*21+w%21]==end) { toEnd[a] = 1; queue[n++] = a; break; }
			for (int i = 0; i<n; i++)
				for (int a : comesFrom[queue[i]]) if (toEnd[a]==100) { toEnd[a] = (byte)(toEnd[queue[i]]+1); queue[n++] = a; }
			possible&= n>0;
		}
		/** The tables, which are only made when a section is first used */
		synchronized Section ready()
		{
			if (falseToLead!=null) return this;
			falseToThree = new long[threesomes][3];
			long[][] between = new long[147][3];
			List<Set<Integer>> rows = new ArrayList<>();
			for (int p = 0; p<3; p++)
				for (int i = 0; i<49; i++)
				{
					int h = nodes[i/7], x = p*49+i;
					for (int j = 0; j<p; j++) h = turned[h];
					Set<Integer> own = new HashSet<>();
					for (int[] row : lead(heads[h], i%7)) { own.add(key(row)); for (int t : threesomesWith.getOrDefault(key(row), List.of())) falseToThree[t][x>>6]|= 1L<<x; }
					rows.add(own);
					for (int q = 1; q<8; q++) work[x][q-1] = i%7*49+(heads[h][q]-2)*7+q-1;
				}
			for (int x = 0; x<147; x++)
				for (int y = 0; y<x; y++)
					if (!Collections.disjoint(rows.get(x), rows.get(y))) { between[x][y>>6]|= 1L<<y; between[y][x>>6]|= 1L<<x; }
			falseToLead = between;
			if (EACH) onlyTrue();
			return this;
		}
		/** Whether seven leads of Yorkshire get from its start to the head after it */
		boolean whole() { int at = 0; for (int i = 0; i<6; i++) at = plainTo[at*7+YORKSHIRE]; return callOut[at*7+YORKSHIRE]>=0; }
		private void onlyTrue()
		{
			long[] any = new long[3];
			for (int x = 0; x<147; x++) if (x%49%7==1 || x%49%7==3 || x%49%7==4) any[x>>6]|= 1L<<x;
			ways = new int[TOGETHER][];
			for (int a = 0; a<TOGETHER; a++)
				ways[a] = Arrays.stream(OneSection.ways[a]).filter(w -> { long[] f = falseToThree[threesome[w/3]]; return (f[0]&any[0])==0 && (f[1]&any[1])==0 && (f[2]&any[2])==0; }).toArray();
			apart = new byte[TOGETHER][TOGETHER];
			Arrays.fill(toEnd, (byte)100);
			for (int a = 0; a<TOGETHER; a++)
			{
				measure(ways, a, apart[a]);
				for (int w : ways[a]) if (anyNext[togetherHead[a]*21+w%21]==end) toEnd[a] = 1;
			}
			int[] near = new int[TOGETHER];
			int n = 0;
			for (int a = 0; a<TOGETHER; a++) if (toEnd[a]==1) near[n++] = a;
			for (int a = 0; a<TOGETHER; a++) for (int i = 0; i<n; i++) toEnd[a] = (byte)Math.min(toEnd[a], apart[a][near[i]]+1);
			possible = toEnd[togetherIndex[out]]<100;
		}
		public String toString() { return (split ? "split " : "together ")+string(heads[start])+" to "+string(heads[out]); }
	}
	static String string(int[] row) { StringBuilder s = new StringBuilder(); for (int b : row) s.append(b); return s.toString(); }

	/** Every section, leaving out those which are others with the bells renamed */
	static List<Section> sections(boolean splitOnly)
	{
		boolean[] reached = new boolean[HEADS];
		for (int a = 0; a<TOGETHER; a++) for (int w : ways[a]) reached[anyNext[togetherHead[a]*21+w%21]] = true;
		List<Section> all = new ArrayList<>();
		for (int h = 0; h<HEADS; h++)
		{
			if (!reached[h] || splitOnly && togetherIndex[h]>=0) continue;
			Set<Integer> outs = new TreeSet<>();
			for (int g = h, i = 0; i<7; i++, g = anyNext[g*21+YORKSHIRE*3])
				for (int z = 0; z<21; z++) if (togetherIndex[anyNext[g*21+z]]>=0 && (togetherIndex[h]<0 || z%3>0)) outs.add(anyNext[g*21+z]);
			for (int out : outs)
			{
				long me = h*10000L+out;
				boolean least = true;
				int a = h, b = out;
				for (int i = 0; i<6; i++)
				{
					if (i==3) { a = renamed(a, 1, 2, 3, 4, 6, 5, 7, 8); b = renamed(b, 1, 2, 3, 4, 6, 5, 7, 8); }
					a = turned[a]; b = turned[b];
					least&= a*10000L+b>=me;
				}
				if (!least) continue;
				Section s = new Section(h, out);
				if (EACH && (!s.whole() || !s.ready().possible)) continue;
				if (s.possible) all.add(s);
			}
		}
		return all;
	}

	// ------------------------------------------------------------------ a block, and its annealing

	/** What a block costs: a false pair of leads has 1 */
	record Weights(double work, double run, double balance, int each, int least, int most) {}

	static final class Chain
	{
		/** A piece of work of bells 5 to 8 in a threesome counts 20, and of bells 2, 3 and 4, which a threesome does all at once, 9 for each */
		static final int ONE = 20, TURNING = 9;
		final Section section;
		final SplittableRandom random;
		final Weights weights;
		/** How many of the three parts have a section of their own: 3, 2 (the first two parts have the same) or 1 (an exact three-part) */
		final int kinds;
		/** The methods of the section in each part */
		final int[][] row = new int[3][MOST_IN_ROW];
		final int[] rowSize = new int[3];
		/** The leads from the end of the section to its start in the next part, their calls and the heads they start from */
		int size;
		final int[] lead = new int[LONGEST+10], call = new int[LONGEST+10], head = new int[LONGEST+11];
		final long[] present = new long[words], saved = new long[words];
		/** The leads of the section, as bits; how often the leads outside it do each piece of work; and what it costs if they do not */
		final long[] inSection = new long[3];
		final int[] done = new int[WORK], need = new int[WORK], pieces = new int[WORK];
		final int[] leadsIn = new int[7];
		int falsePairs, sectionPairs, missing, missingPieces, longRuns;
		double cost;
		long tried, taken;
		private final int[] newLead = new int[16], newCall = new int[16], newHead = new int[17], wasNeed = new int[WORK], wasPieces = new int[WORK];
		private final int[] trial = new int[MOST_IN_ROW+4];
		private final boolean[] did = new boolean[343];
		private static final int[] CSY = {1, 3, 4};

		Chain(Section section, int kinds, long seed, Weights weights)
		{
			this.section = section.ready(); this.kinds = kinds; this.weights = weights;
			random = new SplittableRandom(seed);
			head[0] = togetherIndex[section.out];
		}
		/** Starts with any leads which join up, none of them twice outside the section */
		void scatter()
		{
			if (EACH) for (int i = 0, turn = random.nextInt(3); i<7; i++) for (int p = 0; p<3; p++) { row[p][i] = CSY[(p+turn)%3]; rowSize[p] = 7; }
			else for (int p = 0; p<3; p++)
			{
				if (p>=kinds || kinds==2 && p==1) { System.arraycopy(row[0], 0, row[p], 0, MOST_IN_ROW); rowSize[p] = rowSize[0]; if (kinds==1 || p==1) continue; }
				do
				{
					rowSize[p] = 1+random.nextInt(7);
					for (int i = 0; i<rowSize[p]; i++) row[p][i] = random.nextInt(7);
				}
				while (!joins(row[p], rowSize[p]));
			}
			int length = (weights.least+weights.most)/2-rowSize[0]-rowSize[1]-rowSize[2];
			for (int attempt = 0; attempt<100000; attempt++)
			{
				size = 0;
				int a = head[0], wanted = length/3+random.nextInt(3)-1;
				Arrays.fill(present, 0);
				while (size<wanted)
				{
					int w = pick(a, END, wanted-size-1);
					if (w<0) break;
					int t = threesome[w/3];
					if ((present[t>>6]>>>t&1)!=0) break;
					present[t>>6]|= 1L<<t;
					lead[size] = w/3; call[size] = w%3; head[size++] = a;
					a = size==wanted ? END : next[w];
				}
				if (size==wanted) { head[size] = END; recount(); return; }
			}
			throw new IllegalStateException("No start for "+section);
		}
		/** The same block as another */
		void copy(Chain from)
		{
			for (int p = 0; p<3; p++) { System.arraycopy(from.row[p], 0, row[p], 0, MOST_IN_ROW); rowSize[p] = from.rowSize[p]; }
			size = from.size;
			System.arraycopy(from.lead, 0, lead, 0, size);
			System.arraycopy(from.call, 0, call, 0, size);
			System.arraycopy(from.head, 0, head, 0, size+1);
			recount();
		}
		/** Whether these methods get from the start of the section to the head after it, with no lead twice */
		private boolean joins(int[] methods, int n)
		{
			long used = 0;
			int at = 0;
			for (int i = 0; i<n; i++)
			{
				int x = at*7+methods[i];
				if ((used>>>x&1)!=0) return false;
				used|= 1L<<x;
				if (i==n-1) return section.callOut[x]>=0;
				at = section.plainTo[x];
			}
			return false;
		}
		/** Any lead and call from a which can still get to b in so many more leads, or -1 */
		private int pick(int a, int b, int more)
		{
			int chosen = -1, n = 0;
			for (int w : section.ways[a])
			{
				int g = next[w];
				if (b==END ? (more==0 ? anyNext[togetherHead[a]*21+w%21]!=section.end : g<0 || section.toEnd[g]>more) : g<0 || section.apart[g][b]>more) continue;
				if (++n==1 || random.nextInt(n)==0) chosen = w;
			}
			return chosen;
		}
		int length() { return size*3+rowSize[0]+rowSize[1]+rowSize[2]; }
		private double costOf(int falsePairs, int missing, int length, double balance, int longRuns)
		{
			return falsePairs+weights.work*missing/ONE+weights.run*longRuns+balance+(length<weights.least ? .25*(weights.least-length) : length>weights.most ? .25*(length-weights.most) : 0);
		}
		private double balance()
		{
			int n = 0;
			for (int x : leadsIn) n+= Math.max(0, weights.each-x);
			return weights.balance*n;
		}
		/** The leads after the fourth together of one method, all round the peal */
		private int longRuns()
		{
			int n = 0, run = 0, was = -1;
			for (int pass = 0; pass<2; pass++)
			{
				if (pass==1 && run>0) n = 0;
				for (int p = 0; p<3; p++)
				{
					for (int i = 0; i<rowSize[p]; i++) { int m = row[p][i]; run = m==was ? run+1 : 1; was = m; if (run>4) n++; }
					for (int i = 0; i<size; i++) { int m = methodOf[lead[i]]; run = m==was ? run+1 : 1; was = m; if (run>4) n++; }
				}
				if (pass==0 && row[0][0]!=was) return n;
			}
			return n;
		}
		/** Fills in the leads of the section, the work left for the rest, and how many pairs of its leads are false */
		private int countSection()
		{
			Arrays.fill(inSection, 0);
			Arrays.fill(did, false);
			int pairs = 0;
			for (int p = 0; p<3; p++)
				for (int i = 0, at = 0; i<rowSize[p]; i++)
				{
					int x = p*49+at*7+row[p][i];
					long[] f = section.falseToLead[x];
					pairs+= Long.bitCount(f[0]&inSection[0])+Long.bitCount(f[1]&inSection[1])+Long.bitCount(f[2]&inSection[2]);
					inSection[x>>6]|= 1L<<x;
					for (int w : section.work[x]) did[w] = true;
					at = section.plainTo[at*7+row[p][i]];
				}
			for (int m = 0, w = 0; m<7; m++)
			{
				for (int q = 0; q<7; q++, w++)
				{
					int n = 0;
					for (int b = 0; b<3; b++) if (!did[m*49+b*7+q]) n++;
					pieces[w] = n; need[w] = n*TURNING;
				}
				for (int b = 3; b<7; b++) for (int q = 0; q<7; q++, w++) { pieces[w] = did[m*49+b*7+q] ? 0 : 1; need[w] = pieces[w]*ONE; }
			}
			return pairs;
		}
		private int falseWithSection(int t)
		{
			long[] f = section.falseToThree[t];
			return Long.bitCount(f[0]&inSection[0])+Long.bitCount(f[1]&inSection[1])+Long.bitCount(f[2]&inSection[2]);
		}
		private int falseWith(int t)
		{
			long[] f = falseTo[t];
			int n = falseWithSection(t);
			for (int i = 0; i<words; i++) n+= Long.bitCount(f[i]&present[i]);
			return n;
		}
		void recount()
		{
			Arrays.fill(present, 0); Arrays.fill(done, 0); Arrays.fill(leadsIn, 0);
			falsePairs = sectionPairs = countSection();
			for (int p = 0; p<3; p++) for (int i = 0; i<rowSize[p]; i++) leadsIn[row[p][i]]++;
			for (int i = 0; i<size; i++)
			{
				int t = threesome[lead[i]];
				falsePairs+= falseWith(t);
				present[t>>6]|= 1L<<t;
				for (int w : workOf[t]) done[w]++;
				leadsIn[methodOf[lead[i]]]+= 3;
			}
			missing = missingPieces = 0;
			for (int w = 0; w<WORK; w++) if (done[w]==0) { missing+= need[w]; missingPieces+= pieces[w]; }
			longRuns = longRuns();
			cost = costOf(falsePairs, missing, length(), balance(), longRuns);
		}
		boolean step(double temperature)
		{
			tried++;
			double limit = cost-temperature*Math.log(1-random.nextDouble());
			return random.nextInt(EACH ? 12 : 6)==0 ? EACH ? exchange(limit) : stepInside(limit) : stepOutside(limit);
		}
		/** Exchanges the methods of two parts for a few leads of the section */
		private boolean exchange(double limit)
		{
			int p = random.nextInt(3), q = (p+1+random.nextInt(2))%3, i = random.nextInt(7), n = 1+random.nextInt(3);
			exchange(p, q, i, n);
			long s0 = inSection[0], s1 = inSection[1], s2 = inSection[2];
			System.arraycopy(need, 0, wasNeed, 0, WORK); System.arraycopy(pieces, 0, wasPieces, 0, WORK);
			// the leads outside are true to the section, whatever the order
			int before = sectionPairs, f = falsePairs-before, m = 0, mp = 0;
			sectionPairs = countSection();
			f+= sectionPairs;
			for (int w = 0; w<WORK; w++) if (done[w]==0) { m+= need[w]; mp+= pieces[w]; }
			int runs = longRuns();
			double c = costOf(f, m, length(), balance(), runs);
			if (c>limit)
			{
				exchange(p, q, i, n);
				sectionPairs = before;
				inSection[0] = s0; inSection[1] = s1; inSection[2] = s2;
				System.arraycopy(wasNeed, 0, need, 0, WORK); System.arraycopy(wasPieces, 0, pieces, 0, WORK);
				return false;
			}
			falsePairs = f; missing = m; missingPieces = mp; longRuns = runs; cost = c;
			taken++;
			return true;
		}
		private void exchange(int p, int q, int i, int n)
		{
			for (int j = i; j<Math.min(7, i+n); j++) { int x = row[p][j]; row[p][j] = row[q][j]; row[q][j] = x; }
		}
		/** Changes the methods of the section in one part, or in those which are to be the same */
		private boolean stepInside(double limit)
		{
			int p = kinds==3 ? random.nextInt(3) : kinds==2 ? 2*random.nextInt(2) : 0, n = rowSize[p];
			System.arraycopy(row[p], 0, trial, 0, n);
			int kind = random.nextInt(4);
			if (kind==0 && n>=2) { int i = random.nextInt(n), j = random.nextInt(n), x = trial[i]; trial[i] = trial[j]; trial[j] = x; }
			else if (kind==1)
			{
				// one more or one fewer, and another changed
				if (random.nextBoolean()) { if (n>=MOST_IN_ROW) return false; int i = random.nextInt(n+1); System.arraycopy(trial, i, trial, i+1, n-i); trial[i] = random.nextInt(7); n++; }
				else { if (n<2) return false; int i = random.nextInt(n); System.arraycopy(trial, i+1, trial, i, n-i-1); n--; }
				if (random.nextBoolean()) trial[random.nextInt(n)] = random.nextInt(7);
			}
			else { trial[random.nextInt(n)] = random.nextInt(7); if (kind==3) trial[random.nextInt(n)] = random.nextInt(7); }
			if (n==rowSize[p] && Arrays.equals(trial, 0, n, row[p], 0, n) || !joins(trial, n)) return false;

			int[] was = Arrays.copyOf(row[p], rowSize[p]);
			long s0 = inSection[0], s1 = inSection[1], s2 = inSection[2];
			System.arraycopy(need, 0, wasNeed, 0, WORK); System.arraycopy(pieces, 0, wasPieces, 0, WORK);
			put(p, trial, n);
			int f = countSection(), inside = 0, m = 0, mp = 0;
			for (int i = 0; i<size; i++) f+= falseWithSection(threesome[lead[i]]);
			for (int i = 0; i<size; i++) inside+= outsideOnly(threesome[lead[i]]);
			f+= inside/2;
			for (int w = 0; w<WORK; w++) if (done[w]==0) { m+= need[w]; mp+= pieces[w]; }
			int runs = longRuns();
			double c = costOf(f, m, length(), balance(), runs);
			if (c>limit)
			{
				put(p, was, was.length);
				inSection[0] = s0; inSection[1] = s1; inSection[2] = s2;
				System.arraycopy(wasNeed, 0, need, 0, WORK); System.arraycopy(wasPieces, 0, pieces, 0, WORK);
				return false;
			}
			falsePairs = f; missing = m; missingPieces = mp; longRuns = runs; cost = c;
			taken++;
			return true;
		}
		private int outsideOnly(int t)
		{
			long[] f = falseTo[t];
			int n = 0;
			for (int i = 0; i<words; i++) n+= Long.bitCount(f[i]&present[i]);
			return n;
		}
		private void put(int p, int[] methods, int n)
		{
			for (int q = p; q<(kinds==3 || p==2 ? p+1 : kinds==2 ? 2 : 3); q++)
			{
				for (int i = 0; i<rowSize[q]; i++) leadsIn[row[q][i]]--;
				System.arraycopy(methods, 0, row[q], 0, n);
				rowSize[q] = n;
				for (int i = 0; i<n; i++) leadsIn[methods[i]]++;
			}
		}
		/** Changes a few leads outside the section */
		private boolean stepOutside(double limit)
		{
			int from = random.nextInt(size), out = 1+random.nextInt(Math.min(7, size-from)), in = out+random.nextInt(5)-2;
			if (in<1 || size-out+in>LONGEST) return false;
			int b = head[from+out], g = head[from];
			for (int i = 0; i<in; i++)
			{
				int w = pick(g, b, in-i-1);
				if (w<0) return false;
				newLead[i] = w/3; newCall[i] = w%3; newHead[i] = g;
				g = next[w];
			}
			// what is the same at either end need not change
			int front = 0, back = 0;
			while (front<in && front<out && newLead[front]==lead[from+front] && newCall[front]==call[from+front]) front++;
			while (back<in-front && back<out-front && newLead[in-1-back]==lead[from+out-1-back] && newCall[in-1-back]==call[from+out-1-back]) back++;
			if (front==in && front==out) return false;
			int first = from+front, last = from+out-back;
			System.arraycopy(present, 0, saved, 0, words);
			int f = falsePairs, m = missing, mp = missingPieces, n = size-out+in, length = length()+3*(in-out);
			for (int i = first; i<last; i++) { int t = threesome[lead[i]]; present[t>>6]&= ~(1L<<t); f-= falseWith(t); }
			boolean good = true;
			for (int i = front; i<in-back; i++)
			{
				int t = threesome[newLead[i]];
				if ((present[t>>6]>>>t&1)!=0) { good = false; break; }
				f+= falseWith(t);
				present[t>>6]|= 1L<<t;
			}
			// this is the least it could cost
			if (!good || costOf(f, 0, length, 0, 0)>limit) { System.arraycopy(saved, 0, present, 0, words); return false; }
			for (int i = first; i<last; i++)
			{
				for (int w : workOf[threesome[lead[i]]]) if (--done[w]==0) { m+= need[w]; mp+= pieces[w]; }
				leadsIn[methodOf[lead[i]]]-= 3;
			}
			for (int i = front; i<in-back; i++)
			{
				for (int w : workOf[threesome[newLead[i]]]) if (done[w]++==0) { m-= need[w]; mp-= pieces[w]; }
				leadsIn[methodOf[newLead[i]]]+= 3;
			}
			double even = balance();
			boolean keep = costOf(f, m, length, even, 0)<=limit;
			if (keep)
			{
				int[] oldLead = Arrays.copyOfRange(lead, from, from+out), oldCall = Arrays.copyOfRange(call, from, from+out), oldHead = Arrays.copyOfRange(head, from, from+out);
				replace(from, out, in, newLead, newCall, newHead);
				int runs = longRuns();
				double c = costOf(f, m, length, even, runs);
				if (c<=limit)
				{
					falsePairs = f; missing = m; missingPieces = mp; longRuns = runs; cost = c;
					taken++;
					return true;
				}
				replace(from, in, out, oldLead, oldCall, oldHead);
			}
			for (int i = front; i<in-back; i++) { for (int w : workOf[threesome[newLead[i]]]) done[w]--; leadsIn[methodOf[newLead[i]]]-= 3; }
			for (int i = first; i<last; i++) { for (int w : workOf[threesome[lead[i]]]) done[w]++; leadsIn[methodOf[lead[i]]]+= 3; }
			System.arraycopy(saved, 0, present, 0, words);
			return false;
		}
		private void replace(int from, int out, int in, int[] leads, int[] calls, int[] headsOf)
		{
			if (in!=out)
			{
				System.arraycopy(lead, from+out, lead, from+in, size-from-out);
				System.arraycopy(call, from+out, call, from+in, size-from-out);
				System.arraycopy(head, from+out, head, from+in, size-from-out+1);
			}
			System.arraycopy(leads, 0, lead, from, in);
			System.arraycopy(calls, 0, call, from, in);
			System.arraycopy(headsOf, 0, head, from, in);
			size+= in-out;
		}
		boolean isPeal() { return falsePairs==0 && missingPieces==0 && length()>=weights.least && length()<=weights.most; }
		/** One part's leads as full heads, from the start of its section */
		private void part(int p, List<int[]> to)
		{
			for (int i = 0, at = 0; i<rowSize[p]; i++)
			{
				int h = section.nodes[at], x = at*7+row[p][i];
				for (int j = 0; j<p; j++) h = turned[h];
				to.add(new int[]{h, row[p][i], i==rowSize[p]-1 ? section.callOut[x] : 0, i==0 ? 1 : 0, i==rowSize[p]-1 ? 1 : 0});
				at = section.plainTo[x];
			}
			for (int i = 0; i<size; i++)
			{
				int h = togetherHead[head[i]];
				for (int j = 0; j<p; j++) h = turned[h];
				to.add(new int[]{h, methodOf[lead[i]], call[i], 0, 0});
			}
		}
		/**
		 * The peal as methods and calls, with the section in brackets, from every lead which has the tenors at home. Renaming the other bells makes
		 * it start from rounds. They are renamed differently from each, so the music is not the same.
		 */
		List<String> texts()
		{
			List<int[]> all = new ArrayList<>();
			for (int p = 0; p<3; p++) part(p, all);
			int n = all.size();
			List<String> texts = new ArrayList<>();
			for (int at = 0; at<n; at++)
			{
				int[] home = heads[all.get(at)[0]];
				if (home[6]!=7 || home[7]!=8) continue;
				StringBuilder s = new StringBuilder();
				for (int i = 0; i<n; i++)
				{
					int[] x = all.get((at+i)%n);
					if (x[3]>0) s.append('[');
					s.append(NAMES.charAt(x[1]));
					if (x[4]>0) s.append(']');
					if (x[2]>0) s.append(CALLS.charAt(x[2]));
				}
				texts.add(s.toString());
			}
			return texts;
		}
		String summary() { return falsePairs+" false, "+missingPieces+" missing, "+longRuns+" over four, "+length()*32+" changes, leads "+Arrays.toString(leadsIn); }
	}

	/** Reads a peal or near miss of this plan from rounds, with the section of each part in brackets */
	static Chain read(String line, Weights weights)
	{
		String text = line.substring(line.indexOf(": ")+1).replace('{', '[').replace('}', ']').replaceAll("[^A-Z\\[\\]\\-']", "");
		List<int[]> all = new ArrayList<>();
		int[] h = {1, 2, 3, 4, 5, 6, 7, 8};
		boolean in = false;
		for (int i = 0; i<text.length(); )
		{
			boolean first = text.charAt(i)=='[';
			if (first) { in = true; i++; }
			int m = NAMES.indexOf(text.charAt(i++)), c = 0;
			boolean last = i<text.length() && text.charAt(i)==']';
			if (last) i++;
			if (i<text.length() && CALLS.indexOf(text.charAt(i))>0) c = CALLS.indexOf(text.charAt(i++));
			all.add(new int[]{headIndex.get(key(h)), m, c, in ? 1 : 0, first ? 1 : 0});
			if (last) in = false;
			h = nextHead(lead(h, m)[31], m, c);
		}
		int n = all.size(), at = 0;
		while (all.get(at)[4]==0) at++;
		Collections.rotate(all, -at);
		int second = 1;
		while (all.get(second)[4]==0) second++;
		// name the three bells which change places 2, 4 and 3, in the order in which they do
		int[] one = heads[all.get(0)[0]], two = heads[all.get(second)[0]], to = new int[9], names = new int[8];
		for (int i = 0; i<8; i++) to[one[i]] = two[i];
		int a = 2, other = 5;
		while (to[a]==a) a++;
		names[0] = 1; names[6] = 7; names[7] = 8;
		names[a-1] = 2; names[to[a]-1] = 4; names[to[to[a]]-1] = 3;
		for (int b = 2; b<7; b++) if (to[b]==b) names[b-1] = other++;
		if (to[to[to[a]]]!=a || to[7]!=7 || to[8]!=8 || other!=7) throw new IllegalArgumentException("Not three parts with the tenors fixed");
		Section section = null;
		Chain chain = null;
		int part = -1;
		for (int i = 0; i<n; i++)
		{
			int[] x = all.get(i);
			if (x[4]>0) part++;
			if (x[3]>0)
			{
				if (section==null)
				{
					int j = 0;
					while (all.get(j)[3]>0) j++;
					section = new Section(renamed(x[0], names), renamed(all.get(j)[0], names));
					chain = new Chain(section, 3, 1, weights);
				}
				chain.row[part][chain.rowSize[part]++] = x[1];
			}
			else if (part==0)
			{
				int g = togetherIndex[renamed(x[0], names)];
				chain.head[chain.size] = g; chain.lead[chain.size] = g*7+x[1]; chain.call[chain.size++] = x[2];
			}
		}
		chain.head[chain.size] = END;
		chain.recount();
		if (chain.length()!=n) throw new IllegalArgumentException("The parts are not the same outside the section");
		return chain;
	}

	// ------------------------------------------------------------------ what a peal is like

	record Peal(String text, int length, int music, int longest, int com, int split, int calls, int[] leads)
	{
		int fewest() { return Arrays.stream(leads).min().getAsInt(); }
		/** Balance first, up to 16 leads of each method, then no long runs, then music */
		int worth() { return music+12*Math.min(16, fewest())-15*Math.max(0, longest-4); }
		public String toString()
		{
			StringBuilder parts = new StringBuilder();
			// a new line at the same place in each part, which is the start of the section
			for (int i = 0; i<text.length(); i++) { if (text.charAt(i)=='[') parts.append("\n    "); parts.append(text.charAt(i)); }
			return String.format("music %d, %d changes, com %d round the peal, longest run of a method %d, leads of %s %s, tenors split for %d, %d calls: %s", music, length, com,
					longest, NAMES, Arrays.toString(leads), split, calls, parts);
		}
	}
	static Peal describe(String marked)
	{
		String text = marked.replaceAll("[\\[\\]]", "");
		int[] h = {1, 2, 3, 4, 5, 6, 7, 8}, leads = new int[7];
		List<Integer> methods = new ArrayList<>();
		int score = 0, split = 0, com = 0, longest = 0, run = 0, calls = 0;
		for (int i = 0; i<text.length(); )
		{
			int m = NAMES.indexOf(text.charAt(i++)), c = 0;
			if (i<text.length() && CALLS.indexOf(text.charAt(i))>0) { c = CALLS.indexOf(text.charAt(i++)); calls++; }
			int[][] rows = lead(h, m);
			for (int[] row : rows) score+= musicOf(key(row));
			if (!together(h)) split++;
			methods.add(m);
			leads[m]++;
			h = nextHead(rows[31], m, c);
		}
		int n = methods.size();
		for (int i = 0; i<2*n; i++)
		{
			boolean same = methods.get(i%n).equals(methods.get((i+n-1)%n));
			run = same ? run+1 : 1;
			longest = Math.max(longest, run);
			if (i<n && !same) com++;
		}
		return new Peal(marked, n*32, score, longest, com, split, calls, leads);
	}

	// ------------------------------------------------------------------ the search

	static final Map<String, Peal> found = new HashMap<>();
	static int best = Integer.MIN_VALUE;
	static synchronized void keep(Chain c, long seconds)
	{
		List<String> texts = c.texts();
		// one without the tenors at home at any lead cannot start from rounds
		if (texts.isEmpty() || found.containsKey(texts.get(0)) || found.size()>=20000) return;
		if (!isPeal(texts.get(0))) throw new IllegalStateException("The search and the proof disagree: "+c.summary()+": "+texts.get(0));
		Peal p = texts.stream().map(OneSection::describe).max(Comparator.comparingInt(Peal::music)).get();
		if (!isPeal(p.text)) throw new IllegalStateException("Not a peal from another start: "+p.text);
		found.put(texts.get(0), p);
		if (p.worth()<=best) return;
		best = p.worth();
		System.out.println("PEAL after "+seconds+" s, "+c.section+": "+p);
	}
	/** One section, with how near it has come */
	static class Tried { Section section; Chain start, best; double cost = 1e9; int nearest = 999, runs; String text = ""; }

	public static void main(String[] args) throws Exception
	{
		buildTables();
		if (args.length==1 && args[0].equals("check")) { check(); return; }
		if (args.length<2) throw new IllegalArgumentException("Give threads and seconds; or check");
		Map<String, Double> o = new HashMap<>(Map.of("cold", .16, "hot", .7, "work", .9, "run", .25, "balance", .1, "each", 14., "least", 157., "most", 162., "moves", .5, "random", 1.));
		String from = null;
		o.put("kinds", 3.); o.put("split", 1.); o.put("again", .4);
		for (int i = 2; i<args.length; i++)
		{
			String[] x = args[i].split("=");
			if (x.length==2 && x[0].equals("from")) { from = x[1]; continue; }
			if (x.length!=2 || !o.containsKey(x[0])) throw new IllegalArgumentException("Not understood: "+args[i]);
			o.put(x[0], Double.parseDouble(x[1]));
		}
		if (o.get("least")*32<5000) throw new IllegalArgumentException("A peal needs 5000 changes");
		int kinds = o.get("kinds").intValue();
		if (kinds<1 || kinds>3) throw new IllegalArgumentException("kinds is 1, 2 or 3");
		if (EACH && kinds!=3) throw new IllegalArgumentException("-Deach=true needs kinds=3");
		Weights weights = new Weights(o.get("work"), o.get("run"), o.get("balance"), o.get("each").intValue(), o.get("least").intValue(), o.get("most").intValue());
		double cold = o.get("cold"), hot = o.get("hot"), again = o.get("again");
		List<Tried> all = new ArrayList<>();
		if (from==null) for (Section s : sections(o.get("split")>0)) { Tried t = new Tried(); t.section = s; all.add(t); }
		else
		{
			if (kinds!=3) throw new IllegalArgumentException("A start from a file needs kinds=3");
			List<String> lines = Files.readAllLines(Path.of(from));
			for (int i = 0; i<Math.max(12, lines.size()); i++)
			{
				Tried t = new Tried();
				t.start = read(lines.get(i%lines.size()), weights);
				t.section = t.start.section;
				if (i<lines.size()) System.out.println("Start: "+t.start.summary());
				all.add(t);
			}
		}
		System.out.println(all.size()+" places for the section, "+(kinds==3 ? "different in every part" : kinds==2 ? "the same in two parts" : "the same in every part"));
		long began = System.nanoTime(), end = began+(long)(Double.parseDouble(args[1])*1e9);
		AtomicLong tried = new AtomicLong(), taken = new AtomicLong(), checks = new AtomicLong(), met = new AtomicLong();
		AtomicReference<Throwable> failure = new AtomicReference<>();
		SplittableRandom random = new SplittableRandom(o.get("random").longValue());
		// short runs for every place, then four times as long for the best quarter, and so on; then all again
		List<Tried> now = new ArrayList<>(all);
		long moves = (long)(o.get("moves")*1e6);
		int round = 0;
		while (System.nanoTime()<end && failure.get()==null)
		{
			round++;
			Collections.shuffle(now, new Random(random.nextLong()));
			List<Tried> these = now;
			double[] costs = new double[these.size()];
			Arrays.fill(costs, 1e9);
			AtomicInteger turn = new AtomicInteger();
			long length = moves, seed = random.nextLong();
			List<Thread> threads = new ArrayList<>();
			for (int i = 0; i<Integer.parseInt(args[0]); i++)
			{
				Thread thread = new Thread(() ->
				{
					try
					{
						for (int k; (k = turn.getAndIncrement())<these.size() && System.nanoTime()<end && failure.get()==null; )
						{
							Tried place = these.get(k);
							SplittableRandom own = new SplittableRandom(seed+k);
							Chain chain = new Chain(place.section, kinds, own.nextLong(), weights);
							// half of the runs shake the best block yet for the place
							boolean shake = place.best!=null && own.nextBoolean();
							if (shake) chain.copy(place.best); else if (place.start==null) chain.scatter(); else chain.copy(place.start);
							double top = (shake || place.start!=null ? again : hot)*(.6+.8*own.nextDouble()), t = top;
							for (long step = 0; step<length; step++)
							{
								if ((step&1023)==0)
								{
									t = top*Math.pow(cold/top, (double)step/length);
									if (System.nanoTime()>end) break;
								}
								if (!chain.step(t)) continue;
								if (chain.cost<costs[k] && chain.length()>=weights.least && chain.length()<=weights.most)
								{
									costs[k] = chain.cost;
									if (chain.cost<place.cost)
									{
										place.cost = chain.cost;
										if (place.best==null) place.best = new Chain(place.section, kinds, 0, weights);
										place.best.copy(chain);
										place.nearest = chain.falsePairs+chain.missingPieces;
										List<String> texts = chain.texts();
										place.text = chain.summary()+": "+(texts.isEmpty() ? "" : texts.get(0));
									}
								}
								if (chain.isPeal()) { met.incrementAndGet(); keep(chain, (System.nanoTime()-began)/1000000000); }
							}
							place.runs++;
							String was = chain.summary();
							double cost = chain.cost;
							chain.recount();
							if (!was.equals(chain.summary()) || Math.abs(cost-chain.cost)>1e-6) throw new IllegalStateException("The counts are wrong: "+was+"; "+chain.summary());
							checks.incrementAndGet();
							tried.addAndGet(chain.tried); taken.addAndGet(chain.taken);
						}
					}
					catch (Throwable e) { failure.compareAndSet(null, e); }
				});
				threads.add(thread);
				thread.start();
			}
			for (Thread thread : threads) thread.join();
			double[] sorted = costs.clone();
			Arrays.sort(sorted);
			System.out.printf("%d s, round %d: %d places, %.1fM changes each: least cost %.2f, middle %.2f%n", (System.nanoTime()-began)/1000000000, round, these.size(), length/1e6, sorted[0],
					sorted[sorted.length/2]);
			if (these.size()<=8) { now = new ArrayList<>(all); moves = (long)(o.get("moves")*1e6); continue; }
			List<Integer> order = new ArrayList<>();
			for (int i = 0; i<these.size(); i++) order.add(i);
			order.sort(Comparator.comparingDouble(i -> costs[i]));
			now = new ArrayList<>();
			for (int i : order.subList(0, Math.max(4, these.size()/4))) now.add(these.get(i));
			moves*= 4;
		}
		if (failure.get()!=null) throw new IllegalStateException(failure.get());
		double seconds = (System.nanoTime()-began)/1e9;
		System.out.printf("%.0fM changes tried (%.2fM a second), %.0fM made; %d runs, recounts all agreed; a peal met %d times, %d different%n",
				tried.get()/1e6, tried.get()/1e6/seconds, taken.get()/1e6, checks.get(), met.get(), found.size());
		all.sort(Comparator.comparingDouble(t -> t.cost));
		for (Tried t : all.subList(0, Math.min(6, all.size()))) System.out.printf("cost %.2f, %s, %d runs: %s%n", t.cost, t.section, t.runs, t.text);
		found.values().stream().sorted(Comparator.comparingInt(p -> -p.worth())).limit(12).forEach(System.out::println);
	}

	// ------------------------------------------------------------------ tests

	static void check()
	{
		List<Section> split = sections(true), all = sections(false);
		System.out.println(all.size()+" places, "+split.size()+" of them with the tenors split");
		SplittableRandom random = new SplittableRandom(5);
		for (int kinds = EACH ? 3 : 1; kinds<4; kinds++)
		{
			int recounts = 0, rung = 0, nowFalse = 0;
			for (int i = 0; i<30; i++)
			{
				Chain chain = new Chain((i%3==0 ? all : split).get(random.nextInt((i%3==0 ? all : split).size())), kinds, i, new Weights(.9, .25, .1, 14, 157, 162));
				chain.scatter();
				for (int j = 0; j<150000; j++)
				{
					if (!chain.step(.2*Math.pow(6, random.nextDouble())) || j%50>0) continue;
					String was = chain.summary()+" "+chain.missing;
					double cost = chain.cost;
					chain.recount();
					if (!was.equals(chain.summary()+" "+chain.missing) || Math.abs(cost-chain.cost)>1e-6) throw new IllegalStateException("The counts are wrong: "+was+"; "+chain.summary());
					recounts++;
					if (j%500==0 && ring(chain)) { rung++; if (chain.falsePairs>0) nowFalse++; }
				}
			}
			System.out.println("kinds "+kinds+": "+recounts+" recounts agreed, and "+rung+" blocks rung row by row ("+nowFalse+" of them false) had the same length, truth, work, long runs and leads of each method");
		}
	}
	/** Rings a block from its text, which uses none of the tables, and compares */
	static boolean ring(Chain chain)
	{
		List<String> texts = chain.texts();
		if (texts.isEmpty()) return false;
		String text = texts.get(0).replaceAll("[\\[\\]]", "");
		int[] head = {1, 2, 3, 4, 5, 6, 7, 8}, leads = new int[7];
		Set<Integer> rows = new HashSet<>();
		Set<String> places = new HashSet<>();
		int length = 0;
		for (int i = 0; i<text.length(); )
		{
			int m = NAMES.indexOf(text.charAt(i++)), c = 0;
			if (i<text.length() && CALLS.indexOf(text.charAt(i))>0) c = CALLS.indexOf(text.charAt(i++));
			int[][] leadRows = lead(head, m);
			for (int[] row : leadRows) { rows.add(key(row)); length++; }
			for (int p = 1; p<8; p++) places.add(""+m+head[p]+p);
			leads[m]++;
			head = nextHead(leadRows[31], m, c);
		}
		String methods = text.replaceAll("[^A-Z]", "");
		int over = 0, n = methods.length();
		for (int i = 0; i<n; i++)
		{
			boolean same = true;
			for (int j = 1; j<5; j++) same&= methods.charAt(i)==methods.charAt((i+n-j)%n);
			if (same) over++;
		}
		if (key(head)!=12345678 || length!=chain.length()*32 || (rows.size()==length)!=(chain.falsePairs==0) || 343-places.size()!=chain.missingPieces
				|| over!=chain.longRuns || !Arrays.equals(leads, chain.leadsIn))
			throw new IllegalStateException("Rung: ends "+key(head)+", "+length+" changes, "+(length-rows.size())+" rows repeated, "+(343-places.size())+" missing, "+over+" over four, leads "
					+Arrays.toString(leads)+"; but counted as "+chain.summary());
		return true;
	}
}
