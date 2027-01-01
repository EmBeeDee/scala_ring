import T._
import java.util.SplittableRandom
import java.util.concurrent._

/** Every pair of varied courses, each the same in two parts and with the opposite methods in the third, that leaves a main block able to supply the rest of the work */
object Pairs { import V.{hs,sets,setOf,WD,lm,link}
	val home=orb(lhIx((1 to 8).toList))
	/** g: the two methods; v: which leads have the second one; j: the part that differs */
	class It(val g:Array[Int],val set:Int,val j:Int,val v:Int){ def m(p:Int,i:Int)=g(((if(p==j) 127^v else v)>>i)&1)
		val ls=(for(p<-0 until 3;i<-0 until 7) yield hs(sets(set)(p))(i)*NM+m(p,i)).toArray; val got={ val s=new java.util.BitSet(343); for(l<-ls;q<-1 until 8) s.set((l%NM)*49+(lh(l/NM)(q)-2)*7+q-1); s }; val work=got.cardinality; val music=ls.map(lm(_)).sum; var ban:Array[Long]=null }
	val keyOf=Array.tabulate(N*NM)(l=>rows(l/NM,five(l%NM).abbrev))
	val by=new Array[List[Int]](1<<24); for(l<-0 until NL;k<-leadKeys(l)) by(k)=l::(if(by(k)==null) Nil else by(k))
	val lban=new Array[Array[Long]](N*NM); def banOf(l:Int)={ if(lban(l)==null){ val w=new Array[Long](WD); for(k<-keyOf(l) if by(k)!=null;x<-by(k)) w(x>>6)|=1L<<(x&63); lban(l)=w }; lban(l) }
	def items(g:Array[Int],least:Int)=(for(s<-0 until 40;j<-0 until 3;v<-0 until 128) yield new It(g,s,j,v)).filter(it=>it.work>=least&&it.ls.map(keyOf(_)).flatten.toSet.size==21*32).map{it=>it.ban=new Array[Long](WD); for(l<-it.ls){ val b=banOf(l); for(i<-0 until WD) it.ban(i)|=b(i) }; it}.toArray
	/** leads giving each piece of work: for each method and fixed bell and place, and for the rotating bells together */
	val giving:Array[Array[Long]]={ val a=Array.ofDim[Long](NA,WD); for(l<-0 until NL;w<-atw(l)) a(w)(l>>6)|=1L<<(l&63); a }
	/** work the main block must supply, as items of the main block */
	def lacks(a:It,b:It)=(0 until NA).filter{x=>val m=x/35; val r=x%35; if(r<28) !(a.got.get(m*49+(r/7+3)*7+r%7)||b.got.get(m*49+(r/7+3)*7+r%7)) else !(0 until 3).forall(k=>a.got.get(m*49+k*7+r-28)||b.got.get(m*49+k*7+r-28))}.toArray
	class Pair(val a:It,val b:It,val need:Array[Int],val free:Int,val ban:Array[Long])
	def clashes(a:It,b:It)={ val s=a.ls.flatMap(keyOf(_)).toSet; b.ls.exists(keyOf(_).exists(s)) }
	def ok(b:Array[Long],l:Int)=((b(l>>6)>>>(l&63))&1)==0
	val nh=(l:Int)=>home*NM+l
	/** whole courses: one course of g(k(p)) in part p */
	class Whole(g:Array[Int],set:Int,val k:Array[Int]) extends It(g,set,0,0){ override def m(p:Int,i:Int)=g(k(p)) }
	def whole(g:Array[Int],ks:Seq[Array[Int]])=(for(s<-0 until 40;k<-ks) yield new Whole(g,s,k)).filter(it=>it.ls.map(keyOf(_)).flatten.toSet.size==21*32).map{it=>it.ban=new Array[Long](WD); for(l<-it.ls){ val b=banOf(l); for(i<-0 until WD) it.ban(i)|=b(i) }; it}.toArray
	def pairs(second:String,least:Int):Array[Pair]={ val as=whole("EL".map(c=>names.indexOf(c)).toArray,for(o<-0 until 3;f<-0 until 2) yield Array.tabulate(3)(p=>if(p==o) 1-f else f)); val bs=whole("CSY".map(c=>names.indexOf(c)).toArray,(0 to 2).permutations.map(_.toArray).toSeq)
		val ks=as.map(_.ls.flatMap(keyOf(_))); val mark=new Array[Int](1<<24); val out=scala.collection.mutable.ArrayBuffer[Pair](); var tr=0; val kb=bs.map(_.ls.flatMap(keyOf(_)))
		for(i<-as.indices){ ks(i).foreach(k=>mark(k)=i+1); for(j<-bs.indices){ val k=kb(j); var x=0; while(x<k.length&&mark(k(x))!=i+1) x+=1; if(x==k.length){ tr+=1; val ban=Array.tabulate(WD)(w=>as(i).ban(w)|bs(j).ban(w)); val nd=lacks(as(i),bs(j))
			val can=nd.forall(w=>(0 until WD).exists(y=>(giving(w)(y)& ~ban(y))!=0)); val hm=(0 until NM).exists(m=>ok(ban,nh(m)))
			def lk(s:Int)=(0 until NL).exists(l=>ok(ban,l)&&seconds(l%NM)&&(0 until 3).exists{p=>val y=next(lhOf(l/NM)(p))(l%NM*3); link(s)(orb(y))&&(0 until NM).exists(m=>ok(ban,orb(y)*NM+m))})
			if(can&&hm&&lk(as(i).set)&&lk(bs(j).set)) out+=new Pair(as(i),bs(j),nd,NL-ban.map(java.lang.Long.bitCount(_)).sum,ban) } } }
		println(s"EL and whole courses: ${as.length} and ${bs.length} courses, true pairs $tr, possible ${out.size}"+(if(out.nonEmpty) s", leads left ${out.map(_.free).min}-${out.map(_.free).max}, work to supply ${out.map(_.need.length).min}-${out.map(_.need.length).max}" else "")); System.out.flush(); out.toArray }
	def main(a:Array[String]):Unit={ val z=System.nanoTime; for(l<-Seq(98,97,96)) { pairs(a(0),l); println(s"[${(System.nanoTime-z)/1000000000}s]") } }
}
