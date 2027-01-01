import T._
import java.util.SplittableRandom
import Trio.{Sol,M}

/** Reads near misses written by the main search and tries to finish each with one changed stretch in the third part */
object MendMain { def main(a:Array[String]):Unit={ val z=System.nanoTime; val g=a.map(_.split("=")).filter(_.length==2).map(x=>x(0)->x(1)).toMap; def dd(k:String,v:Double)=g.get(k).map(_.toDouble).getOrElse(v); def secs=(System.nanoTime-z)/1000000000; val rnd=new SplittableRandom(dd("seed",1).toLong)
	val in=g("files").split(",").flatMap(f=>scala.io.Source.fromFile(f).getLines()).filter(l=>l.startsWith("  ")&&l.count(_=='|')==3).map(_.trim).distinct.map(l=>(l,PolMain.read(l))).filter(_._2._2>0); println(s"${in.length} near misses"); val left=new Array[Int](12); var got=0; val met=scala.collection.mutable.HashSet[String](); val low=Array.fill(in.length)(99); var tries=0
	while(secs<dd("limit",40)){ val i=rnd.nextInt(in.length); Mend.grow=if(in(i)._2._1.n<53) 1 else 0; val (tx,(s,turn))=in(i); val f=new Mend.Fin(s,rnd.nextLong(),turn,0.03,0.02,0.05,s.h(0)); tries+=1; f.mend(dd("moves",60000).toInt,dd("t0",0.25)*(0.5+rnd.nextDouble()),0.06); val u=f.pairs+f.miss; low(i)=math.min(low(i),u); left(math.min(u,11))+=1; if(u==0&&f.leads*32>=5000&&f.leads<=168&&met.add(f.text)){ got+=1; f.extra; if(got<=dd("say",20)){ println(s"MENDED ${i} [${secs}s] length ${f.leads*32} varied ${f.varied} in ${f.parts} changed ${f.dl} for ${f.dh.length}"); println("  "+f.text); System.out.flush() } } }
	println(s"[${secs}s] tries $tries left ${left.mkString(" ")} lowest ${low.mkString(" ")} true $got") }
}
