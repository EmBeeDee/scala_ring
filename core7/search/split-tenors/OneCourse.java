import net.snowtiger.ringing.Row;
import net.snowtiger.spliced.score.MusicCompLib;

import java.nio.file.*;
import java.util.*;
import java.util.concurrent.atomic.*;

/**
 * Looks for a peal of the Core 7 in three parts with only one substitution: a whole course of Yorkshire in one part, Superlative in another and
 * Cambridge in the third, at the same place in each. That does all the work of those three methods, so the rest of the block, which is the same
 * in every part, need only do that of Bristol, Lessness, London and Cornwall. The course may have the tenors split, as in CompLib 149367. The
 * rest has them together.
 *
 * Bells 2, 3 and 4 change places from part to part (any other three would give the same peals with the bells renamed). That leaves 288 courses
 * to try: they are listed by: courses.
 *
 * It anneals, so it can find peals but cannot show that there are none. Each lead stands for the same lead in all three parts. Leads which are
 * false to the course, or to themselves from part to part, are never used. A change takes a few leads out of the block and puts in another way
 * between the same two lead heads; its cost is worked out from the leads which change. Every peal is rung and proved on its own from its methods
 * and calls before it is shown.
 *
 * Arguments: threads and seconds, then any of these with the value wanted, such as hot=.8: cold, hot (temperatures), work, music (the weights of
 * a missing piece of work and a point of music; a false pair of leads has 1), least, most (leads in each part: 53 is 5088 changes), moves
 * (millions in each run), random (seed), course (to try one only). Or: check, which tests the counting; or: courses.
 */
public class OneCourse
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
	static boolean isPeal(String peal)
	{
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
	static int[] music;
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
		Map<Integer, List<Integer>> with = new HashMap<>();
		Map<Integer, Integer> musical = new HashMap<>();
		music = new int[threesomes];
		for (int t = 0; t<threesomes; t++)
			for (int k : rows.get(t))
			{
				with.computeIfAbsent(k, z -> new ArrayList<>()).add(t);
				music[t]+= musical.computeIfAbsent(k, OneCourse::musicOf);
			}
		falseTo = new long[threesomes][words];
		for (List<Integer> same : with.values()) for (int t : same) for (int u : same) if (t!=u) falseTo[t][u>>6]|= 1L<<u;
		workOf = new int[threesomes][7];
		for (int t = 0; t<threesomes; t++)
			for (int p = 1; p<8; p++)
			{
				int x = leadsOf[t][0];
				workOf[t][p-1] = x%7*35+Math.max(0, heads[togetherHead[x/7]][p]-4)*7+p-1;
			}
	}

	// ------------------------------------------------------------------ the course which differs

	/** A whole course, with a different method in each part, called at its end. It starts at the given head in the first part. */
	static class Course
	{
		final int start, call, out, music;
		final int[] methods;
		/** The threesomes which are true to it */
		final boolean[] usable = new boolean[threesomes];
		int uses;
		final boolean split;
		/** The leads which can come before it, in the last part, as lead*3+call */
		final List<Integer> before = new ArrayList<>();
		/** The fewest leads from each of the 840 heads to each other, by usable leads, and (as the last) to the start of the next part's course */
		final byte[][] apart = new byte[TOGETHER][TOGETHER+1];
		/** The usable leads and calls from each head, as lead*3+call, and the head which each leads to (TOGETHER for the next part's course) */
		final int[][] ways = new int[TOGETHER][], to = new int[TOGETHER][];
		boolean possible;

		Course(int start, int call, int... methods)
		{
			this.start = start; this.call = call; this.methods = methods;
			split = togetherIndex[start]<0;
			int h = start;
			for (int i = 0; i<6; i++) h = anyNext[h*21+methods[0]*3];
			out = togetherIndex[anyNext[h*21+methods[0]*3+call]];
			Set<Integer> rows = new HashSet<>();
			int score = 0;
			for (int p = 0, from = start; p<3; p++, from = turned[from])
			{
				h = from;
				for (int i = 0; i<7; i++)
				{
					for (int[] row : lead(heads[h], methods[p])) if (rows.add(key(row))) score+= musicOf(key(row));
					h = anyNext[h*21+methods[p]*3];
				}
			}
			music = score;
			if (rows.size()<3*7*32 || out<0) return;
			for (int t = 0; t<threesomes; t++)
			{
				usable[t] = true;
				// the course has different methods in the three parts, so all three leads must be true to it
				for (int x : leadsOf[t]) for (int[] row : lead(heads[togetherHead[x/7]], x%7)) if (rows.contains(key(row))) usable[t] = false;
				if (usable[t]) uses++;
			}
			int end = turned[start];
			for (int a = 0; a<TOGETHER; a++)
			{
				int[] w = new int[21], g = new int[21];
				int n = 0;
				for (int z = 0; z<21; z++)
				{
					int x = a*7+z/3;
					if (threesome[x]<0 || !usable[threesome[x]]) continue;
					boolean last = anyNext[togetherHead[a]*21+z]==end;
					if (last) { w[n] = x*3+z%3; g[n++] = TOGETHER; before.add(x*3+z%3); }
					if (next[x*3+z%3]>=0) { w[n] = x*3+z%3; g[n++] = next[x*3+z%3]; }
					if (n>=20) break;
				}
				ways[a] = Arrays.copyOf(w, n); to[a] = Arrays.copyOf(g, n);
			}
			for (int a = 0; a<TOGETHER; a++)
			{
				byte[] d = apart[a];
				Arrays.fill(d, (byte)100);
				d[a] = 0;
				int[] queue = new int[TOGETHER+1];
				int n = 1;
				queue[0] = a;
				for (int i = 0; i<n; i++)
				{
					if (queue[i]==TOGETHER) continue;
					for (int g : to[queue[i]]) if (d[g]==100) { d[g] = (byte)(d[queue[i]]+1); queue[n++] = g; }
				}
			}
			possible = apart[out][TOGETHER]<100;
		}
		public String toString()
		{
			return String.format("%s%s %s by a %s, %d usable leads, music %d", split ? "split " : "together ", string(heads[start]),
					"YSC".equals(letters()) ? "YSC" : "YCS", call==1 ? "bob" : "single", uses, music);
		}
		String letters() { String s = ""; for (int m : methods) s+= NAMES.charAt(m); return s; }
	}
	static String string(int[] row) { StringBuilder s = new StringBuilder(); for (int b : row) s.append(b); return s.toString(); }

	/** Every course, leaving out those which are others with the bells renamed */
	static List<Course> courses()
	{
		boolean[] reached = new boolean[HEADS];
		for (int h : togetherHead) for (int z = 0; z<21; z++) reached[anyNext[h*21+z]] = true;
		List<Course> all = new ArrayList<>();
		for (int h = 0; h<HEADS; h++)
		{
			int k = renamed(h, 1, 2, 3, 4, 6, 5, 7, 8);
			if (!reached[h] || h>turned[h] || h>turned[turned[h]] || h>k || h>turned[k] || h>turned[turned[k]]) continue;
			for (int call = 1; call<3; call++)
				for (int[] methods : new int[][]{{4, 3, 1}, {4, 1, 3}})
				{
					Course c = new Course(h, call, methods);
					if (!c.possible) continue;
					boolean[] can = new boolean[WORK];
					for (int t = 0; t<threesomes; t++) if (c.usable[t]) for (int w : workOf[t]) can[w] = true;
					boolean all35 = true;
					for (int w = 0; w<WORK; w++) all35&= can[w] || needless(w);
					if (all35) all.add(c);
				}
		}
		return all;
	}
	/** Whether the course does a piece of work, which is so for all of Cambridge, Superlative and Yorkshire */
	static boolean needless(int work) { int m = work/35; return m==1 || m==3 || m==4; }

	// ------------------------------------------------------------------ a block, and its annealing

	static final class Chain
	{
		final Course course;
		final SplittableRandom random;
		final double workWeight, musicWeight;
		final int least, most;
		/** The leads from the end of the course to its start in the next part, their calls and the heads they start from */
		int size;
		final int[] lead = new int[LONGEST+10], call = new int[LONGEST+10], head = new int[LONGEST+11];
		final long[] present = new long[words], saved = new long[words];
		final int[] done = new int[WORK];
		int falsePairs, missing, points;
		double cost;
		long tried, taken;
		private final int[] newLead = new int[16], newCall = new int[16], newHead = new int[17];

		Chain(Course course, long seed, double workWeight, double musicWeight, int least, int most)
		{
			this.course = course; random = new SplittableRandom(seed); this.workWeight = workWeight; this.musicWeight = musicWeight; this.least = least; this.most = most;
			head[0] = course.out;
		}
		/** Starts with any leads which join up, none of them twice */
		void scatter()
		{
			for (int attempt = 0; attempt<100000; attempt++)
			{
				size = 0;
				int a = course.out, length = least-7+random.nextInt(most-least+1);
				Arrays.fill(present, 0);
				while (size<length)
				{
					int w = pick(a, TOGETHER, length-size-1);
					if (w<0) break;
					int x = course.ways[a][w]/3, t = threesome[x];
					if ((present[t>>6]>>>t&1)!=0) break;
					present[t>>6]|= 1L<<t;
					lead[size] = x; call[size] = course.ways[a][w]%3; head[size++] = a;
					a = course.to[a][w];
				}
				if (size==length && a==TOGETHER) { head[size] = a; recount(); return; }
			}
			throw new IllegalStateException("No start for "+course);
		}
		/** Any way on from a which can still get to b in so many more leads, or -1 */
		private int pick(int a, int b, int more)
		{
			int[] to = course.to[a];
			int chosen = -1, n = 0;
			for (int i = 0; i<to.length; i++)
			{
				int g = to[i];
				if (g==TOGETHER ? b!=TOGETHER || more!=0 : course.apart[g][b]>more || more==0 && g!=b) continue;
				if (++n==1 || random.nextInt(n)==0) chosen = i;
			}
			return chosen;
		}
		double costOf(int falsePairs, int missing, int points, int size)
		{
			int length = size+7;
			return falsePairs+workWeight*missing-musicWeight*points+(length<least ? .7*(least-length) : length>most ? .7*(length-most) : 0);
		}
		void recount()
		{
			Arrays.fill(present, 0); Arrays.fill(done, 0);
			falsePairs = points = 0;
			for (int i = 0; i<size; i++)
			{
				int t = threesome[lead[i]];
				falsePairs+= falseWith(t);
				present[t>>6]|= 1L<<t;
				for (int w : workOf[t]) done[w]++;
				points+= music[t];
			}
			missing = 0;
			for (int w = 0; w<WORK; w++) if (done[w]==0 && !needless(w)) missing++;
			cost = costOf(falsePairs, missing, points, size);
		}
		private int falseWith(int t)
		{
			long[] f = falseTo[t];
			int n = 0;
			for (int i = 0; i<words; i++) n+= Long.bitCount(f[i]&present[i]);
			return n;
		}
		/** Tries one change, and whether it was made */
		boolean step(double temperature)
		{
			tried++;
			int from = random.nextInt(size), out = 1+random.nextInt(Math.min(7, size-from)), in = out+random.nextInt(5)-2;
			if (in<1 || size-out+in>LONGEST) return false;
			int a = head[from], b = head[from+out], g = a;
			if (a==b && in==0) return false;
			for (int i = 0; i<in; i++)
			{
				int w = pick(g, b, in-i-1);
				if (w<0) return false;
				newLead[i] = course.ways[g][w]/3; newCall[i] = course.ways[g][w]%3; newHead[i] = g;
				g = course.to[g][w];
			}
			// what is the same at either end need not change
			int front = 0, back = 0;
			while (front<in && front<out && newLead[front]==lead[from+front] && newCall[front]==call[from+front]) front++;
			while (back<in-front && back<out-front && newLead[in-1-back]==lead[from+out-1-back] && newCall[in-1-back]==call[from+out-1-back]) back++;
			if (front==in && front==out) return false;
			int first = from+front, last = from+out-back;
			System.arraycopy(present, 0, saved, 0, words);
			int f = falsePairs, m = missing, p = points, put = front, n = size-out+in;
			double limit = cost-temperature*Math.log(1-random.nextDouble());
			for (int i = first; i<last; i++)
			{
				int t = threesome[lead[i]];
				present[t>>6]&= ~(1L<<t);
				f-= falseWith(t);
				p-= music[t];
			}
			boolean good = true;
			for (; put<in-back; put++)
			{
				int t = threesome[newLead[put]];
				if ((present[t>>6]>>>t&1)!=0) { good = false; break; }
				f+= falseWith(t);
				p+= music[t];
				present[t>>6]|= 1L<<t;
			}
			// without the missing work this is the least it could cost
			if (!good || musicWeight==0 && costOf(f, 0, p, n)>limit) { System.arraycopy(saved, 0, present, 0, words); return false; }
			for (int i = first; i<last; i++) for (int w : workOf[threesome[lead[i]]]) if (--done[w]==0 && !needless(w)) m++;
			for (int i = front; i<in-back; i++) for (int w : workOf[threesome[newLead[i]]]) if (done[w]++==0 && !needless(w)) m--;
			double c = costOf(f, m, p, n);
			if (c>limit)
			{
				for (int i = front; i<in-back; i++) for (int w : workOf[threesome[newLead[i]]]) done[w]--;
				for (int i = first; i<last; i++) for (int w : workOf[threesome[lead[i]]]) done[w]++;
				System.arraycopy(saved, 0, present, 0, words);
				return false;
			}
			if (in!=out)
			{
				System.arraycopy(lead, from+out, lead, from+in, size-from-out);
				System.arraycopy(call, from+out, call, from+in, size-from-out);
				System.arraycopy(head, from+out, head, from+in, size-from-out+1);
			}
			System.arraycopy(newLead, 0, lead, from, in);
			System.arraycopy(newCall, 0, call, from, in);
			System.arraycopy(newHead, 0, head, from, in);
			size = n; falsePairs = f; missing = m; points = p; cost = c;
			taken++;
			return true;
		}
		boolean isPeal() { return falsePairs==0 && missing==0 && size+7>=least && size+7<=most; }
		/** One part's leads as full heads, from the start of its course */
		private void part(int p, List<int[]> to)
		{
			int h = course.start;
			for (int i = 0; i<p; i++) h = turned[h];
			for (int i = 0; i<7; i++) { to.add(new int[]{h, course.methods[p], i==6 ? course.call : 0}); h = anyNext[h*21+course.methods[p]*3]; }
			for (int i = 0; i<size; i++)
			{
				h = togetherHead[head[i]];
				for (int j = 0; j<p; j++) h = turned[h];
				to.add(new int[]{h, lead[i]%7, call[i]});
			}
		}
		/** The peal as methods and calls, from the first lead which has the tenors at home. Renaming the other bells makes it start from rounds. */
		String text() { return texts().get(0); }
		/** The same from every such lead. The bells are renamed differently from each, so the music is not the same. */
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
					s.append(NAMES.charAt(x[1]));
					if (x[2]>0) s.append(CALLS.charAt(x[2]));
				}
				texts.add(s.toString());
			}
			if (texts.isEmpty()) texts.add("");
			return texts;
		}
		String summary() { return falsePairs+" false, "+missing+" missing, "+(size+7)*96+" changes"; }
	}

	// ------------------------------------------------------------------ what a peal is like

	record Peal(String text, int length, int music, int longest, int com, int split)
	{
		public String toString()
		{
			String parts = "";
			int leads = length/32, n = 0;
			for (int i = 0; i<text.length(); i++)
			{
				if (Character.isLetter(text.charAt(i)) && n++%(leads/3)==0) parts+= "\n    ";
				parts+= text.charAt(i);
			}
			return String.format("music %d, %d changes, com %d round the peal, longest run of a method %d, leads with the tenors split %d%s", music, length, com, longest, split, parts);
		}
	}
	static Peal describe(String text)
	{
		int[] h = {1, 2, 3, 4, 5, 6, 7, 8};
		List<Integer> methods = new ArrayList<>();
		int score = 0, split = 0, com = 0, longest = 0, run = 0;
		for (int i = 0; i<text.length(); )
		{
			int m = NAMES.indexOf(text.charAt(i++)), c = 0;
			if (i<text.length() && CALLS.indexOf(text.charAt(i))>0) c = CALLS.indexOf(text.charAt(i++));
			int[][] rows = lead(h, m);
			for (int[] row : rows) score+= musicOf(key(row));
			if (!together(h)) split++;
			methods.add(m);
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
		return new Peal(text, n*32, score, longest, com, split);
	}

	// ------------------------------------------------------------------ the search

	static final Map<String, Peal> found = new HashMap<>();
	static int bestMusic = -1;
	static synchronized void keep(Chain c, long seconds)
	{
		List<String> texts = c.texts();
		String text = texts.get(0);
		// one without the tenors at home at any lead cannot start from rounds
		if (text.isEmpty() || found.containsKey(text) || found.size()>=20000) return;
		if (!isPeal(text)) throw new IllegalStateException("The search and the proof disagree: "+c.summary()+": "+text);
		Peal p = texts.stream().map(OneCourse::describe).max(Comparator.comparingInt(Peal::music)).get();
		if (!isPeal(p.text)) throw new IllegalStateException("Not a peal from another start: "+p.text);
		found.put(text, p);
		if (p.music<=bestMusic) return;
		bestMusic = p.music;
		System.out.println("PEAL after "+seconds+" s: "+p);
	}

	public static void main(String[] args) throws Exception
	{
		buildTables();
		if (args.length==1 && args[0].equals("check")) { check(); return; }
		List<Course> courses = courses();
		if (args.length==1 && args[0].equals("courses")) { for (int i = 0; i<courses.size(); i++) System.out.println(i+" "+courses.get(i)); return; }
		if (args.length<2) throw new IllegalArgumentException("Give threads and seconds; or check; or courses");
		Map<String, Double> o = new HashMap<>(Map.of("cold", .18, "hot", .7, "work", .9, "music", 0., "least", 53., "most", 54., "moves", 3., "random", 1., "course", -1.));
		for (int i = 2; i<args.length; i++)
		{
			String[] x = args[i].split("=");
			if (x.length!=2 || !o.containsKey(x[0])) throw new IllegalArgumentException("Not understood: "+args[i]);
			o.put(x[0], Double.parseDouble(x[1]));
		}
		if (o.get("least")*96<5000) throw new IllegalArgumentException("A peal needs 5000 changes");
		if (o.get("course")>=0) courses = List.of(courses.get(o.get("course").intValue()));
		List<Course> all = courses;
		double cold = o.get("cold"), hot = o.get("hot");
		long moves = (long)(o.get("moves")*1e6);
		System.out.println(all.size()+" courses");
		long began = System.nanoTime(), end = began+(long)(Double.parseDouble(args[1])*1e9);
		int[] nearest = new int[all.size()], runs = new int[all.size()];
		Arrays.fill(nearest, 999);
		String[] best = new String[all.size()];
		AtomicLong tried = new AtomicLong(), taken = new AtomicLong(), checks = new AtomicLong(), met = new AtomicLong();
		AtomicInteger turn = new AtomicInteger();
		AtomicReference<Throwable> failure = new AtomicReference<>();
		List<Thread> threads = new ArrayList<>();
		for (int i = 0; i<Integer.parseInt(args[0]); i++)
		{
			long seed = o.get("random").longValue()*1000+i;
			Thread thread = new Thread(() ->
			{
				try
				{
					SplittableRandom random = new SplittableRandom(seed);
					while (System.nanoTime()<end && failure.get()==null)
					{
						// once all have been tried, half of the runs are on those which came nearest
						int k = turn.getAndIncrement(), which = k%all.size();
						if (k>=all.size() && random.nextBoolean())
							synchronized (nearest)
							{
								for (int j = 0; j<12; j++) { int other = random.nextInt(all.size()); if (nearest[other]<nearest[which]) which = other; }
							}
						Chain chain = new Chain(all.get(which), random.nextLong(), o.get("work"), o.get("music"), o.get("least").intValue(), o.get("most").intValue());
						chain.scatter();
						int near = 999;
						String text = "";
						double top = hot*(.7+.6*random.nextDouble()), t = top;
						for (long step = 0; step<moves; step++)
						{
							if ((step&1023)==0)
							{
								t = top*Math.pow(cold/top, (double)step/moves);
								if (System.nanoTime()>end) break;
							}
							if (!chain.step(t)) continue;
							int short_ = chain.falsePairs+chain.missing;
							if (short_<near && chain.size+7>=chain.least && chain.size+7<=chain.most) { near = short_; text = chain.summary()+": "+chain.text(); }
							if (chain.isPeal()) { met.incrementAndGet(); keep(chain, (System.nanoTime()-began)/1000000000); }
						}
						String was = chain.summary();
						double cost = chain.cost;
						chain.recount();
						if (!was.equals(chain.summary()) || Math.abs(cost-chain.cost)>1e-6) throw new IllegalStateException("The counts are wrong: "+was+", "+chain.summary());
						checks.incrementAndGet();
						tried.addAndGet(chain.tried); taken.addAndGet(chain.taken);
						synchronized (nearest) { runs[which]++; if (near<nearest[which]) { nearest[which] = near; best[which] = text; } }
					}
				}
				catch (Throwable e) { failure.compareAndSet(null, e); }
			});
			threads.add(thread);
			thread.start();
		}
		for (Thread thread : threads) thread.join();
		if (failure.get()!=null) throw new IllegalStateException(failure.get());
		double seconds = (System.nanoTime()-began)/1e9;
		System.out.printf("%.0fM changes tried (%.2fM a second), %.0fM made; %d runs, recounts all agreed; a peal met %d times, %d different%n",
				tried.get()/1e6, tried.get()/1e6/seconds, taken.get()/1e6, checks.get(), met.get(), found.size());
		Map<Integer, Integer> spread = new TreeMap<>();
		for (int x : nearest) spread.merge(x, 1, Integer::sum);
		System.out.println("Courses by how near they came (false pairs and missing pieces, each in all three parts): "+spread);
		List<Integer> order = new ArrayList<>();
		for (int i = 0; i<all.size(); i++) order.add(i);
		order.sort(Comparator.comparingInt(i -> nearest[i]));
		for (int i : order.subList(0, Math.min(8, order.size()))) System.out.println(i+" ("+all.get(i)+"), "+runs[i]+" runs: "+best[i]);
		found.values().stream().sorted(Comparator.comparingInt(p -> -p.music)).limit(20).forEach(System.out::println);
	}

	// ------------------------------------------------------------------ tests

	static void check()
	{
		// 1. Hot chains are counted afresh, and rung row by row from their text, which uses none of the tables
		List<Course> all = courses();
		SplittableRandom random = new SplittableRandom(5);
		int recounts = 0, rung = 0;
		for (int i = 0; i<40; i++)
		{
			Course course = all.get(random.nextInt(all.size()));
			Chain chain = new Chain(course, i, .9, i%2*.01, 53, 54);
			chain.scatter();
			for (int j = 0; j<100000; j++)
			{
				boolean moved = chain.step(.2*Math.pow(6, random.nextDouble()));
				if (!moved || j%50>0) continue;
				String was = chain.summary()+" "+chain.points;
				double cost = chain.cost;
				chain.recount();
				if (!was.equals(chain.summary()+" "+chain.points) || Math.abs(cost-chain.cost)>1e-6) throw new IllegalStateException("The counts are wrong: "+was+", "+chain.summary());
				recounts++;
				if (j%1000>0) continue;
				ring(chain);
				rung++;
			}
		}
		System.out.println(recounts+" recounts agreed, and "+rung+" blocks rung row by row had the same length, truth and work");
	}
	/** Rings a block from its text, and compares its length, whether it is true, and its work */
	static void ring(Chain chain)
	{
		String text = chain.text();
		if (text.isEmpty()) return;
		int[] head = {1, 2, 3, 4, 5, 6, 7, 8};
		Map<Integer, Integer> rows = new HashMap<>();
		Map<String, Integer> places = new HashMap<>();
		int length = 0;
		for (int i = 0; i<text.length(); )
		{
			int m = NAMES.indexOf(text.charAt(i++)), c = 0;
			if (i<text.length() && CALLS.indexOf(text.charAt(i))>0) c = CALLS.indexOf(text.charAt(i++));
			int[][] leadRows = lead(head, m);
			for (int[] row : leadRows) { rows.merge(key(row), 1, Integer::sum); length++; }
			for (int p = 1; p<8; p++) places.merge(""+m+head[p]+p, 1, Integer::sum);
			head = nextHead(leadRows[31], m, c);
		}
		// a missing piece of work of one of the three bells which change places is missing for all three
		int absent = 343-places.size(), least = chain.missing, most = 3*chain.missing;
		if (key(head)!=12345678) throw new IllegalStateException("It does not come round: "+text);
		if (length!=(chain.size+7)*96) throw new IllegalStateException("The length is wrong: "+text);
		if ((rows.size()==length)!=(chain.falsePairs==0)) throw new IllegalStateException("The truth is wrong: "+chain.summary()+", "+(length-rows.size())+" rows repeated");
		if (absent<least || absent>most) throw new IllegalStateException("The work is wrong: "+chain.summary()+" but "+absent+" absent");
	}
}
