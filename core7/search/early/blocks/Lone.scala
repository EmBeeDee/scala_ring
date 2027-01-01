import T._
import Core._
/** Counts, for each method and place of the tenor, how many of the leads that supply it are true to a block, to show which work a family can never supply */
object Lone { def main(a:Array[String]):Unit={ val ls=a.flatMap(f=>scala.io.Source.fromFile(f).getLines()).filter(_.count(_=='@')==2).distinct; val f=new Filler(4,7,2,60000,30); val tot=Array.ofDim[Int](NM,9); val miss=Array.ofDim[Int](NM,9); var nb=0
	for(l<-ls.take(80)){ val s=Sect.parse(l); val c=new Chain(1,50,57,6,1,0.1); c.load(s.n,s.h,s.z); if(c.square()&&c.ncall<=20){ nb+=1; f.load(c.n,c.h,c.z); f.list(); for(m<-0 until NM;p<-2 to 8;i<-m*49+5*7+0 until m*49+5*7+7 if i%7+2==p) if(f.A(i)==0){ miss(m)(p)+=1; tot(m)(p)+=(0 until f.nf).count(x=>(f.fills(x).gain>>>f.bit(i)&1)!=0) } } }
	println(s"$nb blocks; for each method, by place of the 7: blocks which leave it out, and mean number of substitutions which supply it"); for(m<-0 until NM) println(names(m)+"  "+(2 to 8).map(p=>f"$p:${miss(m)(p)}%3d/${if(miss(m)(p)==0) 0.0 else tot(m)(p).toDouble/miss(m)(p)}%5.0f").mkString("  ")) } }
