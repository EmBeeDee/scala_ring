package net.snowtiger.spliced.atw3part

import net.snowtiger.ringing.NamedMethod
import net.snowtiger.spliced.atw3part.Constants._

import scala.collection.BitSet

/**
 * @author mark
 */
case class TreeNode(start: Row3, methods: List[NamedMethod], linksTo: Map[Char,String],
										atw: BitSet, leads: BitSet, falseLeads: BitSet, music: Int)
{
	val co: String = start.coursingOrder

	def length = methods.size

	def has(call: Char) = linksTo.contains(call)

	override def equals(obj: Any): Boolean = obj match {
		case other: TreeNode => co==other.co && leads==other.leads
		case _ => false
	}

	override def hashCode(): Int = leads.hashCode()

	override def toString: String = co+" "+methods.map(_.abbrev).mkString

	def toString(fromCall: Char): String = {
		var i = 0
		var lh = start.pick
		val n = methods.head.nbells
		var mx = methods
		while (CALLING_POSITION_NAMES(lh.placeOf(n))!=""+fromCall) {
			i+= 1
			lh = lh.apply(mx.head.plainPerm)
			mx = mx.tail
		}
		co+" "+(methods.drop(i)++methods.take(i)).map(_.abbrev).mkString
	}
}
