package net.snowtiger.spliced.atw3part

import scala.collection.BitSet

/**
 * @author mark
 */

case class TreeTouch(node: TreeNode, parentLink: Option[Char], links: Map[Char,TreeTouch], atw: BitSet, leads: BitSet)
{
	def this(node: TreeNode, parentCall: Option[Char]) = this(node, parentCall, Map(), node.atw, node.leads)

	val potentialLinks = {
		// Ignore anything taking us back to the plain course
		val links = node.linksTo./*filter(_._2!="52436").*/keySet
		parentLink match {
			// Also mustn't go back to our parent
			case Some(c) => links - c
			case None => links
		}
	}

	def length: Int = node.length + links.values.map(_.length).sum
	def depth: Int = 1 + (if (links.isEmpty) 0 else links.values.map(_.depth).max)

	def usedAndUnusedLinks: (Vector[Char],Vector[Char]) = {
		val used = links.keySet
		(used.toVector, potentialLinks.diff(used).toVector)
	}

	/** Returns the updated root touch */
	def addLink(link: Char, node: TreeNode, revParents: List[TreeTouch]): TreeTouch = {
		val newTouch = new TreeTouch(node, Some(link))
		added(node.atw, node.leads, link -> newTouch, revParents)
	}

	def added(extraAtw: BitSet, extraLeads: BitSet, link: (Char,TreeTouch), revParents: List[TreeTouch]): TreeTouch = {
		val newTouch = TreeTouch(node, parentLink, links+link, atw++extraAtw, leads++extraLeads)
		revParents match {
			case p::rest => p.added(extraAtw, extraLeads, parentLink.get->newTouch, rest)
			case Nil => newTouch
		}
	}

	def removeLink(link: Char, revParents: List[TreeTouch]): TreeTouch = {
		val newTouch = recalculated(links-link)
		revParents match {
			case p::rest => p.updated(parentLink.get->newTouch, rest)
			case Nil => newTouch
		}
	}

	def updated(link: (Char,TreeTouch), revParents: List[TreeTouch]): TreeTouch = {
		val newTouch = recalculated(links+link)
		revParents match {
			case p::rest => p.updated(parentLink.get->newTouch, rest)
			case Nil => newTouch
		}
	}

	def recalculated(newLinks: Map[Char,TreeTouch]): TreeTouch = {
		val newAtw = newLinks.values.map(_.atw).fold(node.atw)((a,b)=> a++b)
		val newLeads = newLinks.values.map(_.leads).fold(node.leads)((a,b)=> a++b)
		val newTouch = TreeTouch(node, parentLink, newLinks, newAtw, newLeads)
	  newTouch
	}

	def allNodes: Vector[TreeNode] = links.values.flatMap(_.allNodes).toVector:+node

	def checkTruth: Boolean = {
		val all = allNodes
		val allLeads = all.map(_.leads).fold(BitSet())((a,b)=>a++b)
		allNodes.forall(n=> n.falseLeads.intersect(allLeads.diff(n.leads)).isEmpty)
	}

	override def toString: String = node.toString(parentLink.getOrElse('H')) + links.map(p=> "s"+p._1+"("+p._2+")").mkString(" "," ","")
}
