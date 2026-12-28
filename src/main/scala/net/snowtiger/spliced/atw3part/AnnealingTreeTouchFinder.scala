package net.snowtiger.spliced.atw3part

import net.snowtiger.ringing.{Perm, Row}
import net.snowtiger.spliced.atw3part.Constants._

import scala.collection.BitSet
import scala.util.Random

/**
 * @author mark
 */

object AnnealingTreeTouchFinder
{
	val partEnd = Perm("13425678")
	val lengthTarget = 4416
	//val methods = List(lessness, london, yorkshire, cambridge, superlative, bristol, cornwall)
	val methods = List(lessness, cambridge, superlative, bristol, cornwall)
	val tables = new Tables(lengthTarget, methods, partEnd, 1, false, None, true, false)

	val SINGLE_PERM = Perm("13245678")
	val START_CO = "52436"
	val treeNodes: Map[String,Map[Char,Vector[TreeNode]]] = buildTreeNodeMap()

	def main(args: Array[String]): Unit = {
		val start = TreeNode(new Row3(Row(NBELLS), partEnd), Nil, Map('H'->START_CO), BitSet(), BitSet(), BitSet(), 0)
		val best = search(new TreeTouch(start, None), 1000000000)
		println("Best = "+printTouch(best))
	}

	def search(comp: TreeTouch, kMax: Int) =
	{
		def temperature(k: Int) = 40*(kMax - k).toDouble/kMax
		//def temperature(k: Int) = 1*(kMax - k).toDouble/kMax

		var k = 0
		var state = comp
		var e = energy(state)
		var best = comp
		var bestE = e
		while (k < kMax)
		{
			val t = temperature(k)
			val newState = randomMove(state)
			if (newState.leads.size!=newState.length) {
				println("Oops")
			}
			val newE = energy(newState)
			if (acceptMove(e, newE, t))
			{
				state = newState
				e = newE
				if (true && k%1000000==0)
					println("New state at k="+k+": "+printTouch(state))
				if (newE < bestE)
				{
					println("New best: "+printTouch(state))
					best = newState
					bestE = newE
				}
				//keepBest(newState)
			}
			k+= 1
		}
		best
	}

	def randomMove(comp: TreeTouch): TreeTouch = {
		val d = comp.depth
		var newState: Option[TreeTouch] = None
		while (newState.isEmpty) {
			val i = Random.nextInt(d)
			newState = randomMove(List(comp), i)
		}
		newState.get
	}

	val NODE_RETRY = 30

	def randomMove(chain: List[TreeTouch], depth: Int): Option[TreeTouch] = {
		val (used, unused) = chain.head.usedAndUnusedLinks
		if (used.isEmpty || depth==0) {
			if (used.isEmpty) {
				if (unused.isEmpty) None
				else addLink(chain, unused(Random.nextInt(unused.size)))
			} else if (unused.isEmpty) removeLink(chain, used)
			else {
				val i = Random.nextInt(unused.size+1)
				if (i==unused.size) removeLink(chain, used)
				else addLink(chain, unused(i))
			}
		} else {
			randomMove(chain.head.links(used(Random.nextInt(used.size)))::chain, depth-1)
		}
	}

	def removeLink(chain: List[TreeTouch], used: Vector[Char]): Option[TreeTouch] = {
		Some(chain.head.removeLink(used(Random.nextInt(used.size)), chain.tail))
	}

	def addLink(chain: List[TreeTouch], call: Char): Option[TreeTouch] = {
		val linkedCO = chain.head.node.linksTo(call)
		val available = treeNodes(linkedCO)(call)
		val n = available.size
		var node: Option[TreeNode] = None
		var c = NODE_RETRY
		if (n>NODE_RETRY*10) {
			while (c>0 && node.isEmpty) {
				val candidate = available(Random.nextInt(n))
				if (candidate.falseLeads.intersect(chain.last.leads).isEmpty) node = Some(candidate)
				else c-= 1
			}
		} else {
			var indexes = (0 until n).toVector
			while (c>0 && node.isEmpty) {
				val i = Random.nextInt(indexes.size)
				val candidate = available(i)
				if (candidate.falseLeads.intersect(chain.last.leads).isEmpty) node = Some(candidate)
				else {
					c-= 1
					indexes = indexes.filter(_!=i)
				}
			}
		}
		node.map(n=> chain.head.addLink(call, n, chain.tail))
	}

	def energy(comp: TreeTouch) = -comp.atw.size

	def acceptMove(e: Int, eNew: Int, t: Double) =
	{
		if (eNew<e)
			true
		else
		{
			val p = math.exp( (e-eNew).toDouble/t )
			p > Random.nextDouble()
		}
	}

	def buildTreeNodeMap(): Map[String,Map[Char,Vector[TreeNode]]] = {
		print("Building tree nodes...")
		val calls = Set('M','W','H')
		val byCO: Map[String,Vector[TreeNode]] = tables.nodeMap.values.flatten.
				flatMap(toTreeNode).
				toSet.
				groupBy((n:TreeNode) => n.co).
				view.mapValues(_.toVector).toMap
		val byCOandCall = byCO.view.mapValues(nx=> calls.map(c=> c->nx.filter(_.has(c))).toMap).toMap
		val starters = startNodes()
		println()
		byCOandCall + (START_CO->(byCOandCall(START_CO)+('H'->starters)))
	}

	/** Slightly painful getting the plain courses, because the Tables generator deliberately refuses to generate
	 * courses from the Home where that would just rotate the working bells. */
	def startNodes(): Vector[TreeNode] = {
		val fromW = new Row3(new Row("13527486"), partEnd)
		val fromM = new Row3(new Row("14263857"), partEnd)
		val fromRounds = (tables.nodeMap(fromW)++tables.nodeMap(fromM)).filter(_.hasRounds)
		val startNodes = fromRounds.toVector.flatMap(toTreeNode)
		startNodes
	}

	def toTreeNode(node: Node): Option[TreeNode] = {
		var linksTo = Map[Char,String]()
		node.nb.revLeads.foreach(lead => {
			if (lead.method.leadheadPN.isPlace(2))
				lead.bobsTo.foreach(bobsTo=> {
					val tenorPos = bobsTo.pick.placeOf(NBELLS)
					if (tenorPos>=NBELLS-2) {
						val callPos = CALLING_POSITION_NAMES(tenorPos)(0)
						val singlesTo = Row3(bobsTo.three.map(_.apply(SINGLE_PERM)))
						val co = singlesTo.coursingOrder
						linksTo+= callPos->co
					}
				})
		})
		if (linksTo.isEmpty) None
		else Some(TreeNode(node.start, node.methods, linksTo, node.atw, node.leads, node.falseLeads, node.music))
	}

	def printTouch(touch: TreeTouch): String = {
		// Can't actually print the root touch with the empty node
		touch.links.get('H') match {
			case None => "0 -"
			case Some(t) => t.length+" "+tables.atwString(t.atw)+" "+t
		}

	}
}