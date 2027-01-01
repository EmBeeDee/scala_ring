import T._
import Core._
/** Times each stage of judging a block, and compares judging settings on the same blocks */
object Time { def main(a:Array[String]):Unit={ val k=a(0).toInt; val rnd=new java.util.SplittableRandom(5); val ls=scala.io.Source.fromFile(a(1)).getLines().toArray; val bs=scala.collection.mutable.ArrayBuffer[(Int,Array[Int],Array[Int])](); val c=new Chain(9,50,57,6,1,0.1); c.t=1; var i=0
	while(bs.length<400){ val s=Sect.parse(ls(i%ls.length)); c.load(s.n,s.h,s.z); var tk=0; while(tk<3||(c.pairs>0&&tk<30)) if(c.move()) tk+=1; if(c.pairs==0&&c.ncall<=20&&c.square()) bs+=((c.n,c.h.clone,c.z.clone)); i+=1 }
	var base:Array[Int]=null; for((need,long,bw)<-Seq((1,7,30),(1,7,30),(1,7,20),(2,7,30),(2,7,20),(3,7,20))){ val f=new Filler(k,long,need,30000,bw); var tl=0L; var td=0L; var tb=0L; var nf=0L; val v=bs.toArray.map{b=>val t0=System.nanoTime; f.load(b._1,b._2,b._3); val t1=System.nanoTime; f.list(); val t2=System.nanoTime; val r=f.beam(rnd); val t3=System.nanoTime; tl+=t1-t0; td+=t2-t1; tb+=t3-t2; nf+=f.nf; r}
		if(base==null) base=v; println(f"need $need long $long beam $bw: load ${tl/400000}us list ${td/400000}us beam ${tb/400000}us fills ${nf/400} mean left ${v.sum/400.0}%.2f lowest ${v.min} same or better than first ${v.indices.count(i=>v(i)<=base(i))}") }
	val t0=System.nanoTime; val m=300000; c.load(bs(0)._1,bs(0)._2,bs(0)._3); for(i<-0 until m) c.move(); println(f"moves ${m*1e6/(System.nanoTime-t0)}%.0fk/s") } }
