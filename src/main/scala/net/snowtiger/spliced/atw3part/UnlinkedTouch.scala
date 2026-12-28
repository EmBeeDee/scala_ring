package net.snowtiger.spliced.atw3part

/**
 * @author mark
 */

case class UnlinkedTouch(nodes: Vector[Node], falseCounts: Vector[Int], length: Int, music: Int, tables: Tables)
{
	lazy val atw = nodes.map(_.atw).reduce((a,b)=> a++b)
	lazy val atwCount = atw.size
	lazy val falseCount = falseCounts.sum

	def completeAtw = atw.size==tables.CURRENT_ATW_TARGET

	def replace(i: Int, newNode: Node): UnlinkedTouch = {
		val oldNode = nodes(i)
		var fc = 0
		for (j <- 0 until nodes.size) {
			if (i!=j)
				fc+= nodes(j).leads.intersect(newNode.falseLeads).size
		}
		val newNodes = (nodes.take(i):+newNode)++nodes.drop(i+1)
		val newFalse = (falseCounts.take(i):+fc)++falseCounts.drop(i+1)
		val newLength = length+newNode.length-oldNode.length
		val newMusic = music+newNode.music-oldNode.music
		UnlinkedTouch(newNodes, newFalse, newLength, newMusic, tables)
	}

	override def toString: String = {
		length+" "+music+" "+falseCount+" "+atwString+" "+nodes.flatMap(nodeToStr).mkString(", ")
	}

	def nodeToStr(node: Node) = if (node.length==0) None else Some(node.toString)

	def atwString: String = tables.atwString(atw)
}