import net.snowtiger.ringing.Row;
import net.snowtiger.spliced.score.MusicCompLib;

import java.util.*;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.*;

/**
 * Looks for musical peals of the Core 7 on the plan of peal AB (ATW18): a three-part block, with one course which differs by part, and one
 * whole course put in in one part only.
 *
 * It anneals, so it can find peals but cannot show that there are none. Each thread runs a ladder of chains, from cold to hot, which
 * change places now and then so that a stuck chain can get free. A change to the peal is costed from the leads which it changes, before it
 * is made. Every peal found is rung and proved on its own before it is shown.
 *
 * Arguments: the peal to start from (AB, AA, X1, X2 or T), threads and seconds, then any of these with the value wanted, such as hot=1.1:
 * cold, hot (temperatures), chains (in each thread), music, work, run (the weights of a point of music, a missing piece of work, and a lead
 * after the fourth together of one method; a false pair of leads has 1), most (leads in the peal), least (leads of a method), random (seed).
 * Or: check, which tests the counting. MusicCompLib and the Scala library must be on the class path.
 */
public class MusicSearch
{
	static final String NAMES = "BCESYLO", CALLS = "p-'";
	static final String[] NOTATION = {"-58-14.58-58.36.14-14.58-14-18", "-38-14-1258-36-14-58-16-78", "-38-14-56-16-12-58-14-58", "-36-14-58-36-14-58-36-78",
			"-38-14-58-16-12-38-14-78", "38-38.14-12-38.14-14.58.16-16.58", "-56-14-56-38-14-58-14-58"};
	static final String[] LEAD_END = {"18", "12", "12", "12", "12", "12", "18"};
	static final int HEADS = 840, LEADS = HEADS*7, WORK = 343, FEWEST_LEADS = 157, MOST_IN_BLOCK = 80;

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

	/** Rings a peal written as methods and calls, from rounds. Whether it is true, comes round and has all the work. */
	static boolean isPeal(String peal)
	{
		int[] head = {1, 2, 3, 4, 5, 6, 7, 8};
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
		return rows.size()==length && work.size()==WORK && key(head)==12345678;
	}

	// ------------------------------------------------------------------ tables. A lead is its head*7+method

	static final int[][] heads = new int[HEADS][];
	static final Map<Integer, Integer> headIndex = new HashMap<>();
	/** The next head, or -1 if the tenors would part, by head*21+method*3+call; and the heads which can come next, as bits */
	static final int[] next = new int[HEADS*21];
	static final long[][] canFollow = new long[HEADS][14];
	/** The same head in each of the three parts. This depends on the part end, so on the peal started from. */
	static final int[][] turned = new int[3][HEADS];
	static final int[][] falseTo = new int[LEADS][], workOf = new int[LEADS][7];
	/** The same as falseTo, as bits */
	static final long[][] falseBits = new long[LEADS][(LEADS+63)/64];
	static final int[] music = new int[LEADS], backs = new int[LEADS];
	/** How many of the second lead's three turned leads are false to the first */
	static final byte[][] falseInParts = new byte[LEADS][LEADS];
	static int rounds;

	static void addHeads(int[] row, int from)
	{
		if (from==6)
		{
			int[] head = row.clone();
			for (int i = 0; i<7; i++)
			{
				heads[headIndex.size()] = head;
				headIndex.put(key(head), headIndex.size());
				head = nextHead(lead(head, 4)[31], 4, 0);
			}
			return;
		}
		for (int i = from; i<6; i++)
		{
			int[] swapped = row.clone();
			swapped[from] = row[i]; swapped[i] = row[from];
			addHeads(swapped, from+1);
		}
	}
	static void buildTables()
	{
		addHeads(new int[]{1, 2, 3, 4, 5, 6, 7, 8}, 1);
		rounds = headIndex.get(12345678);
		MusicCompLib scorer = new MusicCompLib();
		Map<Integer, Integer> musicOf = new HashMap<>();
		Map<Integer, List<Integer>> leadsWith = new HashMap<>();
		for (int h = 0; h<HEADS; h++)
			for (int m = 0; m<7; m++)
			{
				int x = h*7+m;
				int[][] rows = lead(heads[h], m);
				for (int c = 0; c<3; c++)
				{
					int to = headIndex.getOrDefault(key(nextHead(rows[31], m, c)), -1);
					next[h*21+m*3+c] = to;
					if (to>=0) canFollow[h][to>>6]|= 1L<<to;
				}
				for (int[] row : rows)
				{
					int k = key(row);
					leadsWith.computeIfAbsent(k, z -> new ArrayList<>()).add(x);
					music[x]+= musicOf.computeIfAbsent(k, z -> scorer.countMusic(new Row(""+z)));
					if (k%10000==5678) backs[x]++;
				}
				for (int p = 1; p<8; p++) workOf[x][p-1] = m*49+(heads[h][p]-2)*7+p-1;
			}
		List<Set<Integer>> sets = new ArrayList<>();
		for (int x = 0; x<LEADS; x++) sets.add(new HashSet<>());
		for (List<Integer> same : leadsWith.values()) for (int x : same) sets.get(x).addAll(same);
		for (int x = 0; x<LEADS; x++)
		{
			falseTo[x] = sets.get(x).stream().mapToInt(Integer::intValue).toArray();
			for (int y : falseTo[x]) falseBits[x][y>>6]|= 1L<<y;
		}
	}
	/** For parts which end at the given head when the first part starts from rounds */
	static void setPartEnd(int end)
	{
		for (int h = 0; h<HEADS; h++)
		{
			int[] row = new int[8];
			for (int i = 0; i<8; i++) row[i] = heads[end][heads[h][i]-1];
			turned[0][h] = h;
			turned[1][h] = headIndex.get(key(row));
		}
		for (int h = 0; h<HEADS; h++) turned[2][h] = turned[1][turned[1][h]];
		for (byte[] of : falseInParts) Arrays.fill(of, (byte)0);
		for (int x = 0; x<LEADS; x++) for (int y : falseTo[x]) for (int p = 0; p<3; p++) falseInParts[x][turned[(3-p)%3][y/7]*7+y%7]++;
	}
	static boolean isFalse(int x, int y) { return (falseBits[x][y>>6]>>>y&1)!=0; }

	// ------------------------------------------------------------------ a peal on the plan

	static class Plan
	{
		/** The block: its leads' methods, calls and heads in the first part. The course which differs by part is one place, with method -1. */
		int size;
		int[] method = new int[MOST_IN_BLOCK], call = new int[MOST_IN_BLOCK], head = new int[MOST_IN_BLOCK+1];
		/** The methods of the course which differs, in each part. Its last lead has the call of its place in the block. */
		int[][] differing = new int[3][];
		/** The course put in: after which lead of the block, in which part, the calls before and after it, and its methods */
		int after, inPart, callIn, callOut;
		int[] putIn;

		Plan copy()
		{
			Plan p = new Plan();
			p.size = size;
			p.method = method.clone(); p.call = call.clone(); p.head = head.clone();
			for (int i = 0; i<3; i++) p.differing[i] = differing[i].clone();
			p.after = after; p.inPart = inPart; p.callIn = callIn; p.callOut = callOut; p.putIn = putIn.clone();
			return p;
		}
		int differs() { for (int i = 0; i<size; i++) if (method[i]<0) return i; return -1; }

		/** Starts the block at another of its leads */
		void rotate(int by)
		{
			if (by==0) return;
			int[] m = new int[MOST_IN_BLOCK], c = new int[MOST_IN_BLOCK], h = new int[MOST_IN_BLOCK+1];
			for (int i = 0; i<size; i++)
			{
				int from = (i+by)%size;
				m[i] = method[from]; c[i] = call[from]; h[i] = i+by<size ? head[from] : turned[1][head[from]];
			}
			h[size] = turned[1][h[0]];
			if (differs()<by) differing = new int[][]{differing[1], differing[2], differing[0]};
			if (after<by) inPart = (inPart+2)%3;
			after = (after-by+size)%size;
			method = m; call = c; head = h;
		}
		/** All the leads in the order rung, or null if anything fails to join */
		int[] leads()
		{
			int[] all = new int[400];
			int n = 0;
			for (int p = 0; p<3; p++)
				for (int i = 0; i<size; i++)
				{
					int from = turned[p][head[i]], to = turned[p][head[i+1]];
					if (method[i]<0)
					{
						if (follow(from, differing[p], call[i], all, n)!=to) return null;
						n+= differing[p].length;
						continue;
					}
					all[n++] = from*7+method[i];
					if (next[from*21+method[i]*3+call[i]]!=to) return null;
					if (after==i && inPart==p)
					{
						int start = next[from*21+method[i]*3+callIn];
						if (start<0 || follow(start, putIn, callOut, all, n)!=to) return null;
						n+= putIn.length;
					}
				}
			return Arrays.copyOf(all, n);
		}
		/** The same peal from rounds, or null if it has no lead from rounds in the block */
		Plan fromRounds()
		{
			for (int i = 0; i<size; i++)
				for (int p = 0; p<3; p++)
					if (method[i]>=0 && turned[p][head[i]]==rounds)
					{
						Plan to = copy();
						to.rotate(i);
						for (int j = 0; j<=size; j++) to.head[j] = turned[p][to.head[j]];
						to.differing = new int[][]{to.differing[p], to.differing[(p+1)%3], to.differing[(p+2)%3]};
						to.inPart = (to.inPart+3-p)%3;
						return to;
					}
			return null;
		}
		/** The same for any two peals whose blocks have the same calls, wherever they start */
		String calling()
		{
			List<String> gaps = new ArrayList<>();
			int calls = 0, gap = 0;
			for (int i = 0; i<2*size; i++)
			{
				gap++;
				if (call[i%size]==0) continue;
				gaps.add(gap+CALLS.substring(call[i%size], call[i%size]+1));
				gap = 0;
				if (i<size) calls++;
			}
			String least = null;
			for (int i = 1; i<=calls; i++)
			{
				String s = String.join("", gaps.subList(i, i+calls));
				if (least==null || s.compareTo(least)<0) least = s;
			}
			return least;
		}
		/** Each part, with the course which differs in braces and the course put in in square brackets */
		public String toString()
		{
			StringBuilder s = new StringBuilder();
			for (int p = 0; p<3; p++)
			{
				if (p>0) s.append(" | ");
				for (int i = 0; i<size; i++)
				{
					if (method[i]<0) s.append('{').append(named(differing[p])).append('}'); else s.append(NAMES.charAt(method[i]));
					if (after==i && inPart==p) s.append(CALLS.charAt(callIn)).append('[').append(named(putIn)).append(']').append(CALLS.charAt(callOut));
					else if (call[i]>0) s.append(CALLS.charAt(call[i]));
				}
			}
			return s.toString();
		}
	}
	static String named(int[] methods) { StringBuilder s = new StringBuilder(); for (int m : methods) s.append(NAMES.charAt(m)); return s.toString(); }
	static int[] methods(String names) { return names.chars().map(NAMES::indexOf).toArray(); }

	/** Rings plain leads of these methods, the last with this call. Gives the head reached, or -1, and can list the leads. */
	static int follow(int head, int[] methods, int lastCall, int[] list, int at)
	{
		for (int i = 0; i<methods.length; i++)
		{
			if (list!=null) list[at+i] = head*7+methods[i];
			head = next[head*21+methods[i]*3+(i+1==methods.length ? lastCall : 0)];
			if (head<0) return -1;
		}
		return head;
	}
	/** How many leads come after the fourth in a run of one method. The peal is taken as a circle. */
	static int longRuns(int[] leads, int n)
	{
		int over = 0, run = 1;
		for (int i = 1; i<n+4; i++)
		{
			if (leads[i>=n ? i-n : i]%7==leads[i-1>=n ? i-1-n : i-1]%7) run++; else run = 1;
			if (run>4 && i>=4) over++;
		}
		return over;
	}

	// ------------------------------------------------------------------ the peals to start from

	/** The block with ? for the course which differs, that course in each part, then the part (from 0) and the course put in with its calls */
	static final Map<String, String[]> STARTS = Map.of(
			"AB", new String[]{"B'O-OC-EEEEO-SCCYC-YO-OO-B-O'LYSO-L'L-ELS-BBBBBB-B-E-EOOS-BE'?'O'", "YSYLS", "CYSCSYC", "CSCYYCY", "1", "'LELLLEL'"},
			// the rest are other peals cut back to this plan, so they are false or short of work
			"AA", new String[]{"OBBBBO-E-CYYO-BE-OOB-EE'?'O'B'O-OLOE-OEOO-ESE-L-E-EES-BBBOB-BB-", "YSCCYCY", "SCYYSCS", "CYSCCYC", "1", "'LLLELLL'"},
			"X1", new String[]{"O'BOBOB'EOBBE-EYE-SESYEC-L-ELS-BBBOB-BB-OY-EOOS-BO'?'O'B'", "CSSSSCC", "CYCCCCS", "YCYCYYY", "1", "'LLLELEL'"},
			"X2", new String[]{"O'BOBOB'EOBBE-EYE-SESYEC-L-ELS-BBBOB-BB-OY-EOOS-BO'?'O'B'", "CSSSSCC", "CYCCCCS", "YCYCYYY", "2", "'LELELLE'"},
			"T", new String[]{"B'O'BBLEOB'OOBO-SSYSE-BO'BS-E'EES'LO-BOB-B'OBOBO-LOB-BO'?'O'", "CCYYSYS", "CYCCCCC", "YSCCYYY", "1", "'ELLEELE'"});

	/** Reads one of those peals, and puts its whole course in where that does least harm */
	static Plan start(String name)
	{
		String[] s = STARTS.get(name);
		if (s==null) throw new IllegalArgumentException("No such peal to start from: "+name);
		Plan p = new Plan();
		for (int i = 0; i<s[0].length(); p.size++)
		{
			p.method[p.size] = NAMES.indexOf(s[0].charAt(i++));
			if (i<s[0].length() && CALLS.indexOf(s[0].charAt(i))>0) p.call[p.size] = CALLS.indexOf(s[0].charAt(i++));
		}
		for (int i = 0; i<3; i++) p.differing[i] = methods(s[1+i]);
		int h = rounds;
		for (int i = 0; i<p.size; i++)
		{
			p.head[i] = h;
			h = follow(h, p.method[i]<0 ? p.differing[0] : new int[]{p.method[i]}, p.call[i], null, 0);
		}
		p.head[p.size] = h;
		setPartEnd(h);
		p.inPart = Integer.parseInt(s[4]);
		p.callIn = CALLS.indexOf(s[5].charAt(0)); p.callOut = CALLS.indexOf(s[5].charAt(s[5].length()-1));
		p.putIn = methods(s[5].substring(1, s[5].length()-1));
		Plan best = null;
		int fewest = Integer.MAX_VALUE;
		for (p.after = 0; p.after<p.size; p.after++)
		{
			if (p.method[p.after]<0 || p.leads()==null) continue;
			Chain c = new Chain(p, 1, new Weights(0, 0, 0, 0, 0));
			if (c.falsePairs+c.missing<fewest) { fewest = c.falsePairs+c.missing; best = p.copy(); }
		}
		if (best==null) throw new IllegalStateException(name+" does not join up");
		return best;
	}

	// ------------------------------------------------------------------ annealing

	record Weights(double music, double work, double run, int most, int least) {}

	static class Chain
	{
		Plan plan;
		final SplittableRandom random;
		final Weights weights;
		/** How many leads rung are false to each lead, itself included; how often each piece of work is done; the leads of each method */
		final int[] falseCount = new int[LEADS], done = new int[WORK], leadsOf = new int[7];
		int falsePairs, missing = WORK, points, length, fromRounds, longRuns;
		double cost;
		long tried, taken;

		/** The change being costed: the leads it takes out and puts in */
		final int[] out = new int[200], in = new int[200];
		int nOut, nIn;
		/** What it does to the plan: a stretch of the block, one or two leads, a differing course, the course put in, or the whole plan */
		int stretch, oldSize, newSize, one, other, oneMethod, otherMethod, differingPart;
		int[] newDiffering, newPutIn;
		Plan newPlan;
		final int[] m = new int[8], c = new int[8], h = new int[8], order = new int[400];
		final int[] was = new int[LEADS], is = new int[LEADS];
		int stamp;

		Chain(Plan p, long seed, Weights weights) { random = new SplittableRandom(seed); this.weights = weights; count(p); }

		/** Counts everything afresh */
		private void count(Plan p)
		{
			plan = p.copy();
			int[] leads = plan.leads();
			for (int x : leads)
			{
				falsePairs+= falseCount[x];
				for (int y : falseTo[x]) falseCount[y]++;
				for (int w : workOf[x]) if (done[w]++==0) missing--;
				points+= music[x]; length++; leadsOf[x%7]++;
				if (x/7==rounds) fromRounds++;
			}
			longRuns = longRuns(leads, leads.length);
			cost = falsePairs-weights.music*points+weights.work*missing+shape()+weights.run*longRuns;
		}
		/** The cost of a bad length, of a method with few leads, and of never ringing rounds at a lead head */
		private double shape()
		{
			return .6*(Math.max(0, FEWEST_LEADS-length)+Math.max(0, length-weights.most))+.4*Math.max(0, weights.least-fewestLeads())+(fromRounds>0 ? 0 : 1);
		}
		int fewestLeads() { int n = leadsOf[0]; for (int k : leadsOf) n = Math.min(n, k); return n; }
		boolean isPeal() { return falsePairs==0 && missing==0 && fromRounds>0 && length>=FEWEST_LEADS && length<=weights.most; }

		/** Tries one change. Returns whether it was made. */
		boolean step(double temperature)
		{
			nOut = nIn = 0;
			stretch = one = other = differingPart = -1;
			newDiffering = newPutIn = null;
			newPlan = null;
			int w = random.nextInt(1000);
			return w<620 ? changeStretch(temperature) : w<740 ? swap(temperature) : w<880 ? changeDiffering(temperature) : w<960 ? changePutIn(temperature)
					: w<996 ? movePutIn(temperature) : moveDiffering(temperature);
		}

		/** Costs the change, and makes it to the counts if it is taken. inAllParts says that the leads come in threes, turned. */
		private boolean take(double temperature, boolean inAllParts)
		{
			tried++;
			double limit = cost-temperature*Math.log(random.nextDouble()+1e-300);
			int moreFalse = 0, morePoints = 0;
			for (int i = 0; i<nOut; i++) { moreFalse-= falseCount[out[i]]-1; morePoints-= music[out[i]]; }
			for (int i = 0; i<nIn; i++) { moreFalse+= falseCount[in[i]]; morePoints+= music[in[i]]; }
			moreFalse+= inAllParts ? betweenThrees() : betweenLeads();
			double newCost = falsePairs+moreFalse-weights.music*(points+morePoints);
			if (newCost>limit) return false;

			int missingWas = missing, fromRoundsWas = fromRounds;
			for (int i = 0; i<nOut; i++)
			{
				for (int w : workOf[out[i]]) if (--done[w]==0) missing++;
				leadsOf[out[i]%7]--;
				if (out[i]/7==rounds) fromRounds--;
			}
			for (int i = 0; i<nIn; i++)
			{
				for (int w : workOf[in[i]]) if (done[w]++==0) missing--;
				leadsOf[in[i]%7]++;
				if (in[i]/7==rounds) fromRounds++;
			}
			length+= nIn-nOut;
			newCost+= weights.work*missing+shape();
			int newLongRuns = 0;
			if (newCost<=limit) { newLongRuns = newLongRuns(); newCost+= weights.run*newLongRuns; }
			if (newCost>limit)
			{
				for (int i = 0; i<nOut; i++) { for (int w : workOf[out[i]]) done[w]++; leadsOf[out[i]%7]++; }
				for (int i = 0; i<nIn; i++) { for (int w : workOf[in[i]]) done[w]--; leadsOf[in[i]%7]--; }
				length-= nIn-nOut;
				missing = missingWas; fromRounds = fromRoundsWas;
				return false;
			}
			for (int i = 0; i<nOut; i++) for (int y : falseTo[out[i]]) falseCount[y]--;
			for (int i = 0; i<nIn; i++) for (int y : falseTo[in[i]]) falseCount[y]++;
			falsePairs+= moreFalse; points+= morePoints; longRuns = newLongRuns; cost = newCost;
			taken++;
			return true;
		}
		/** The pairs among the changed leads, which the counts of false leads get wrong */
		private int betweenLeads()
		{
			int n = 0;
			for (int i = 0; i<nOut; i++) for (int j = 0; j<i; j++) if (isFalse(out[i], out[j])) n++;
			for (int i = 0; i<nIn; i++)
			{
				for (int j = 0; j<nOut; j++) if (isFalse(in[i], out[j])) n--;
				for (int j = 0; j<i; j++) if (isFalse(in[i], in[j])) n++;
			}
			return n;
		}
		private int betweenThrees()
		{
			int same = 0, mixed = 0;
			for (int i = 0; i<nOut; i+= 3)
			{
				byte[] with = falseInParts[out[i]];
				for (int j = 0; j<nOut; j+= 3) same+= with[out[j]];
				same--;
			}
			for (int i = 0; i<nIn; i+= 3)
			{
				byte[] with = falseInParts[in[i]];
				for (int j = 0; j<nOut; j+= 3) mixed+= with[out[j]];
				for (int j = 0; j<nIn; j+= 3) same+= with[in[j]];
				same--;
			}
			return 3*same/2-3*mixed;
		}
		private int newLongRuns()
		{
			if (newPlan!=null) { int[] leads = newPlan.leads(); return longRuns(leads, leads.length); }
			int n = 0;
			for (int p = 0; p<3; p++)
				for (int i = 0; i<plan.size; i++)
				{
					if (i==stretch)
					{
						for (int j = 0; j<newSize; j++) order[n++] = m[j];
						i+= oldSize-1;
					}
					else if (plan.method[i]<0)
						for (int x : p==differingPart ? newDiffering : plan.differing[p]) order[n++] = x;
					else
					{
						order[n++] = i==one ? oneMethod : i==other ? otherMethod : plan.method[i];
						if (i==plan.after && p==plan.inPart) for (int x : newPutIn!=null ? newPutIn : plan.putIn) order[n++] = x;
					}
				}
			return MusicSearch.longRuns(order, n);
		}
		private void three(int[] to, int at, int head, int method) { for (int p = 0; p<3; p++) to[at+p] = turned[p][head]*7+method; }

		/** Rings up to five leads of the block another way, between the same two lead heads */
		private boolean changeStretch(double temperature)
		{
			if (random.nextInt(64)==0) plan.rotate(random.nextInt(plan.size));
			int old = 1+random.nextInt(5), now = old+(random.nextInt(3)==0 ? random.nextInt(3)-1 : 0);
			if (now<1 || plan.size+now-old>=MOST_IN_BLOCK-1) return false;
			int from = random.nextInt(plan.size-old+1);
			for (int i = from; i<from+old; i++) if (plan.method[i]<0 || i==plan.after) return false;
			int g = plan.head[from], to = plan.head[from+old];
			boolean same = old==now;
			for (int i = 0; i<now; i++)
			{
				h[i] = g;
				int pick = -1, choices = 0;
				if (i<now-2) pick = random.nextInt(7)*3+(random.nextInt(3)>0 ? 0 : 1+random.nextInt(2));
				else
					for (int x = 0; x<21; x++)
					{
						int y = next[g*21+x];
						if ((i==now-1 ? y==to : y>=0 && (canFollow[y][to>>6]>>>to&1)!=0) && random.nextInt(++choices)==0) pick = x;
					}
				if (pick<0) return false;
				m[i] = pick/3; c[i] = pick%3;
				g = next[g*21+pick];
				if (g<0) return false;
				if (same && (m[i]!=plan.method[from+i] || c[i]!=plan.call[from+i])) same = false;
			}
			// the course which differs must have a call before it
			if (same || c[now-1]==0 && plan.method[(from+old)%plan.size]<0) return false;
			for (int i = 0; i<old; i++, nOut+= 3) three(out, nOut, plan.head[from+i], plan.method[from+i]);
			for (int i = 0; i<now; i++, nIn+= 3) three(in, nIn, h[i], m[i]);
			stretch = from; oldSize = old; newSize = now;
			if (!take(temperature, true)) return false;
			if (now!=old)
			{
				System.arraycopy(plan.method, from+old, plan.method, from+now, plan.size-from-old);
				System.arraycopy(plan.call, from+old, plan.call, from+now, plan.size-from-old);
				System.arraycopy(plan.head, from+old, plan.head, from+now, plan.size+1-from-old);
				plan.size+= now-old;
				if (plan.after>=from+old) plan.after+= now-old;
			}
			System.arraycopy(m, 0, plan.method, from, now);
			System.arraycopy(c, 0, plan.call, from, now);
			System.arraycopy(h, 0, plan.head, from, now);
			return true;
		}
		private boolean fits(int i, int method)
		{
			int g = plan.head[i]*21;
			return next[g+method*3+plan.call[i]]==plan.head[i+1]
					&& (i!=plan.after || next[g+method*3+plan.callIn]==next[g+plan.method[i]*3+plan.callIn]);
		}
		/** Gives a lead of the block the method of another, and perhaps the other way about */
		private boolean swap(double temperature)
		{
			int i = random.nextInt(plan.size), j = random.nextInt(plan.size), a = plan.method[i], b = plan.method[j];
			if (a<0 || b<0 || a==b) return false;
			boolean both = random.nextInt(3)>0;
			if (!fits(i, b) || both && !fits(j, a)) return false;
			three(out, 0, plan.head[i], a); three(in, 0, plan.head[i], b);
			nOut = nIn = 3; one = i; oneMethod = b;
			if (both)
			{
				three(out, 3, plan.head[j], b); three(in, 3, plan.head[j], a);
				nOut = nIn = 6; other = j; otherMethod = a;
			}
			if (!take(temperature, true)) return false;
			plan.method[i] = b;
			if (both) plan.method[j] = a;
			return true;
		}
		/** Changes up to three methods of a course, trying a few times for one which still joins up, or returns null */
		private int[] vary(int[] methods, int size, int head, int call, int to, int times)
		{
			for (int t = 0; t<times; t++)
			{
				int[] with = Arrays.copyOf(methods, size);
				for (int i = methods.length; i<size; i++) with[i] = random.nextInt(7);
				for (int i = random.nextInt(3); i>=0; i--) with[random.nextInt(size)] = random.nextInt(7);
				if (follow(head, with, call, null, 0)==to && !Arrays.equals(with, methods)) return with;
			}
			return null;
		}
		private boolean changeDiffering(double temperature)
		{
			int p = random.nextInt(3), i = plan.differs(), head = turned[p][plan.head[i]];
			int[] old = plan.differing[p];
			int size = random.nextInt(5)==0 ? 3+random.nextInt(5) : old.length;
			int[] now = vary(old, size, head, plan.call[i], turned[p][plan.head[i+1]], 12);
			if (now==null) return false;
			follow(head, old, plan.call[i], out, 0); nOut = old.length;
			follow(head, now, plan.call[i], in, 0); nIn = now.length;
			differingPart = p; newDiffering = now;
			if (!take(temperature, false)) return false;
			plan.differing[p] = now;
			return true;
		}
		private boolean changePutIn(double temperature)
		{
			int head = next[turned[plan.inPart][plan.head[plan.after]]*21+plan.method[plan.after]*3+plan.callIn];
			int[] now = vary(plan.putIn, plan.putIn.length, head, plan.callOut, turned[plan.inPart][plan.head[plan.after+1]], 8);
			if (now==null) return false;
			follow(head, plan.putIn, plan.callOut, out, 0);
			follow(head, now, plan.callOut, in, 0);
			nOut = nIn = now.length;
			newPutIn = now;
			if (!take(temperature, false)) return false;
			plan.putIn = now;
			return true;
		}
		/** Puts the course in somewhere else */
		private boolean movePutIn(double temperature)
		{
			int i = random.nextInt(plan.size), p = random.nextInt(3);
			if (plan.method[i]<0) return false;
			int from = turned[p][plan.head[i]]*21+plan.method[i]*3, to = turned[p][plan.head[i+1]];
			for (int t = 0; t<20; t++)
			{
				int callIn = 1+random.nextInt(2), callOut = 1+random.nextInt(2), head = next[from+callIn];
				if (head<0) continue;
				int[] now = plan.putIn.clone();
				if (t>0) for (int j = random.nextInt(4); j>=0; j--) now[random.nextInt(now.length)] = random.nextInt(7);
				if (follow(head, now, callOut, null, 0)!=to) continue;
				Plan with = plan.copy();
				with.after = i; with.inPart = p; with.callIn = callIn; with.callOut = callOut; with.putIn = now;
				return takeWhole(with, temperature);
			}
			return false;
		}
		/** Makes the differing course the same in every part, and lets another course of the block differ instead */
		private boolean moveDiffering(double temperature)
		{
			Plan with = plan.copy();
			int i = with.differs();
			int[] course = with.differing[random.nextInt(3)];
			int more = course.length-1, call = with.call[i], g = with.head[i];
			if (with.size+more>=MOST_IN_BLOCK-1) return false;
			System.arraycopy(with.method, i+1, with.method, i+1+more, with.size-i-1);
			System.arraycopy(with.call, i+1, with.call, i+1+more, with.size-i-1);
			System.arraycopy(with.head, i+1, with.head, i+1+more, with.size-i);
			with.size+= more;
			if (with.after>i) with.after+= more;
			for (int j = 0; j<course.length; j++)
			{
				with.method[i+j] = course[j]; with.call[i+j] = j+1==course.length ? call : 0; with.head[i+j] = g;
				g = next[g*21+course[j]*3+with.call[i+j]];
				if (g<0) return false;
			}
			for (int t = 0; t<30; t++)
			{
				int from = 1+random.nextInt(with.size-8);
				if (with.call[from-1]==0) continue;
				int n = 1;
				while (from+n-1<with.size && with.call[from+n-1]==0) n++;
				if (from+n>with.size || n<3 || n>7 || with.after>=from && with.after<from+n) continue;
				int[] methods = Arrays.copyOfRange(with.method, from, from+n);
				with.method[from] = -1; with.call[from] = with.call[from+n-1];
				System.arraycopy(with.method, from+n, with.method, from+1, with.size-from-n);
				System.arraycopy(with.call, from+n, with.call, from+1, with.size-from-n);
				System.arraycopy(with.head, from+n, with.head, from+1, with.size+1-from-n);
				with.size-= n-1;
				if (with.after>=from+n) with.after-= n-1;
				with.differing = new int[][]{methods, methods.clone(), methods.clone()};
				return takeWhole(with, temperature);
			}
			return false;
		}
		/** For a change which alters the plan itself: finds which leads are different */
		private boolean takeWhole(Plan with, double temperature)
		{
			int[] now = with.leads();
			if (now==null) return false;
			int[] old = plan.leads();
			stamp++;
			for (int x : old) was[x] = stamp;
			for (int x : now)
			{
				if (is[x]==stamp) return false;
				is[x] = stamp;
				if (was[x]==stamp) continue;
				if (nIn==in.length) return false;
				in[nIn++] = x;
			}
			// a lead which was rung twice must go once
			for (int x : old)
				if (is[x]==stamp) is[x] = -1;
				else
				{
					if (nOut==out.length) return false;
					out[nOut++] = x;
				}
			if (nIn+nOut==0) return false;
			newPlan = with;
			if (!take(temperature, false)) return false;
			plan = with;
			return true;
		}
		/** Counts everything afresh and compares */
		void check()
		{
			if (plan.leads()==null) throw new IllegalStateException("It does not join up: "+plan);
			Chain again = new Chain(plan, 1, weights);
			if (!summary().equals(again.summary()) || Math.abs(cost-again.cost)>1e-6 || !Arrays.equals(falseCount, again.falseCount) || !Arrays.equals(done, again.done))
				throw new IllegalStateException("The counts are wrong: "+summary()+" but should be "+again.summary());
		}
		String summary() { return falsePairs+" false, "+missing+" missing, music "+points+", "+longRuns+" over four, "+length+" leads, "+fromRounds+" from rounds"; }
	}

	// ------------------------------------------------------------------ the search

	record Found(int music, int longRuns, String text) { int worth() { return music-4*longRuns; } }

	/** The best peal of each calling */
	static final Map<String, Found> found = new HashMap<>();
	static final AtomicLong met = new AtomicLong();

	static synchronized void keep(Chain chain, long seconds)
	{
		String calling = chain.plan.calling();
		Found was = found.get(calling);
		if (was!=null && was.worth()>=chain.points-4*chain.longRuns) return;
		Plan p = chain.plan.fromRounds();
		if (p==null) return;
		if (!isPeal(p.toString().replaceAll("[^A-Z\\-']", ""))) throw new IllegalStateException("The search and the proof disagree: "+p);
		int[] leads = p.leads();
		int com = 0, back = 0;
		for (int i = 0; i<leads.length; i++) { back+= backs[leads[i]]; if (i>0 && leads[i]%7!=leads[i-1]%7) com++; }
		Found now = new Found(chain.points, chain.longRuns, String.format("music %d, %d changes, com %d, 5678s at the back %d, leads over four together %d, leads of each method %s: %s",
				chain.points, leads.length*32, com, back, chain.longRuns, Arrays.toString(chain.leadsOf), p));
		found.put(calling, now);
		System.out.println(seconds+" s: "+now.text);
	}

	public static void main(String[] args) throws Exception
	{
		buildTables();
		if (args.length>0 && args[0].equals("check")) { check(); return; }
		if (args.length<3) throw new IllegalArgumentException("Give the peal to start from, threads and seconds; or check");
		Map<String, Double> o = new HashMap<>(Map.of("cold", .3, "hot", 1.1, "chains", 10.0, "music", .006, "work", 1.3, "run", .4, "most", 161.0, "least", 11.0, "random", 1.0));
		for (int i = 3; i<args.length; i++)
		{
			String[] x = args[i].split("=");
			if (x.length!=2 || !o.containsKey(x[0])) throw new IllegalArgumentException("Not understood: "+args[i]);
			o.put(x[0], Double.parseDouble(x[1]));
		}
		Plan start = start(args[0]);
		Weights weights = new Weights(o.get("music"), o.get("work"), o.get("run"), o.get("most").intValue(), o.get("least").intValue());
		System.out.println("From "+args[0]+": "+new Chain(start, 1, weights).summary());
		int threads = Integer.parseInt(args[1]), chains = o.get("chains").intValue();
		if (chains<2) throw new IllegalArgumentException("A ladder needs two chains or more");
		long began = System.nanoTime(), end = began+(long)(Double.parseDouble(args[2])*1e9);
		double[] temperature = new double[chains];
		for (int i = 0; i<chains; i++) temperature[i] = o.get("cold")*Math.pow(o.get("hot")/o.get("cold"), i/(chains-1.0));
		AtomicLong tried = new AtomicLong(), taken = new AtomicLong(), checks = new AtomicLong();
		AtomicInteger nearest = new AtomicInteger(Integer.MAX_VALUE);
		AtomicReference<Throwable> failure = new AtomicReference<>();
		List<Thread> running = new ArrayList<>();
		for (int t = 0; t<threads; t++)
		{
			long seed = o.get("random").longValue()*1000+t*100L;
			Thread thread = new Thread(() ->
			{
				try
				{
					Chain[] ladder = new Chain[chains];
					for (int i = 0; i<chains; i++) ladder[i] = new Chain(start, seed+i, weights);
					SplittableRandom random = new SplittableRandom(-seed-1);
					for (long round = 1; failure.get()==null && System.nanoTime()<end; round++)
					{
						for (int i = 0; i<chains; i++)
						{
							Chain chain = ladder[i];
							for (int j = 0; j<2000; j++)
								if (chain.step(temperature[i]) && chain.isPeal())
								{
									met.incrementAndGet();
									if (chain.fewestLeads()>=weights.least) keep(chain, (System.nanoTime()-began)/1000000000);
								}
							nearest.accumulateAndGet(chain.falsePairs+chain.missing, Math::min);
						}
						for (int i = 0; i+1<chains; i++)
							if (Math.log(random.nextDouble()+1e-300)<(ladder[i].cost-ladder[i+1].cost)*(1/temperature[i]-1/temperature[i+1]))
							{
								Chain x = ladder[i];
								ladder[i] = ladder[i+1]; ladder[i+1] = x;
							}
						if (round%50==0) { ladder[(int)(round/50%chains)].check(); checks.incrementAndGet(); }
					}
					for (Chain chain : ladder) { tried.addAndGet(chain.tried); taken.addAndGet(chain.taken); }
				}
				catch (Throwable e) { failure.compareAndSet(null, e); }
			});
			running.add(thread);
			thread.start();
		}
		for (Thread thread : running) thread.join();
		if (failure.get()!=null) throw new IllegalStateException(failure.get());
		System.out.printf("%.0fM changes costed, %.1fM made; %d recounts agreed; a peal met %d times; fewest false and missing %d%n",
				tried.get()/1e6, taken.get()/1e6, checks.get(), met.get(), nearest.get());
		System.out.println("The best, one for each calling:");
		found.values().stream().sorted(Comparator.comparingInt(f -> -f.worth())).limit(20).forEach(f -> System.out.println(f.text));
	}

	// ------------------------------------------------------------------ tests

	static void check()
	{
		// 1. Peal AB must be a peal, and altering it must not leave one
		Plan ab = start("AB");
		String rung = ab.toString().replaceAll("[^A-Z\\-']", "");
		boolean good = isPeal(rung) && !isPeal(rung.replaceFirst("E", "S")) && new Chain(ab, 1, new Weights(0, 0, 0, 161, 11)).isPeal();
		System.out.println("Peal AB is proved, and is not when altered: "+good);
		if (!good) throw new IllegalStateException("The proof is wrong");
		// 2. Hot chains, where leads are often rung twice, are counted afresh after every few steps
		for (String name : new TreeSet<>(STARTS.keySet()))
		{
			Plan p = start(name);
			Chain chain = new Chain(p, 7, new Weights(.008, 1.3, .3, 161, 11));
			String first = chain.summary();
			int recounts = 0;
			for (int i = 0; i<1000000; i++)
			{
				chain.step(.5*Math.pow(8, i%100000/1e5));
				if (i%20==0) { chain.check(); recounts++; }
			}
			System.out.println(name+" ("+first+"): "+recounts+" recounts agreed, after "+chain.taken+" changes");
		}
	}
}
