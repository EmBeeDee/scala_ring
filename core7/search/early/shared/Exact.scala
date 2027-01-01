import T._

/** For the main block of each known peal, finds the fewest faults in work when its two varied courses are the same in two parts. Each course alone must supply the work of its own methods which the main block lacks. */
object Exact { def main(a:Array[String]):Unit={ val z=System.nanoTime; val lines=scala.io.Source.fromFile(a(0)).getLines().map(_.trim).filter(_.nonEmpty).toArray; val keys=R.keys; val work=R.workR; val mark=new Array[Boolean](1<<24)
	for(i<-lines.indices if i%a(2).toInt==a(1).toInt){ val s=new Polish.St(lines(i),1,0,0,0,0,0); val main=(for(p<-0 until 3;j<-0 until s.n) yield s.img(s.mh(j),p)*NM+s.mq(j)/3).toArray; java.util.Arrays.fill(mark,false); var mf=0; for(r<-main;k<-keys(r)){ if(mark(k)) mf+=1; mark(k)=true }; val have=new Array[Boolean](343); main.foreach(r=>work(r).foreach(have(_)=true)); val sb=new StringBuilder
		for(b<-s.bi.indices){ val el=s.bm(b)(0)(0)>=5; val g=if(el) Array(5,6) else Array(1,3,4); val need=(0 until 343).filter(u=>g.contains(u/49)&& !have(u)); val at=need.zipWithIndex.toMap; val hd=Array.tabulate(3){p=>var y=s.blockHead(b,p); Array.tabulate(7){_=>val r=y; y=next(y)(g(0)*3); r}}
			def mask(r:Int)={ val m=new Array[Long](3); for(u<-work(r);q<-at.get(u)) m(q>>6)|=1L<<(q&63); m }
			for(odd<-0 until 3){ val L=Array.tabulate(7,3,g.length)((k,p,m)=>hd(p)(k)*NM+g(m)); val fine=L.map(_.map(_.map(r=>keys(r).forall(k=> !mark(k))))); val ms=L.map(_.map(_.map(mask(_)))); val all=L.flatten.flatten; val ks=all.map(r=>r->keys(r).toSet).toMap; def id(k:Int,p:Int,m:Int)=(k*3+p)*g.length+m; val cl=Array.tabulate(63)(_=>0L); for(k<-0 until 7;p<-0 until 3;m<-g.indices;k2<-0 until 7;p2<-0 until 3;m2<-g.indices if (k,p)!=(k2,p2)&&ks(L(k)(p)(m)).exists(ks(L(k2)(p2)(m2)))) cl(id(k,p,m))|=1L<<id(k2,p2,m2)
				/** the most needed work that places k onwards could give, whatever the methods */
				val rest=Array.fill(8,3)(0L); for(k<-6 to 0 by -1;x<-0 until 3) rest(k)(x)=rest(k+1)(x)|(for(p<-0 until 3;m<-g.indices) yield ms(k)(p)(m)(x)).reduce(_|_)
				var best=999; var ways=0L; var tr=0L; var how=""; val vs=new Array[Int](7); val ws=new Array[Int](7)
				def go(k:Int,used:Long,x:Long,y:Long,w:Long):Unit=if(k==7){ tr+=1; val m=need.length-java.lang.Long.bitCount(x)-java.lang.Long.bitCount(y)-java.lang.Long.bitCount(w); if(m<best){ best=m; ways=0; how=vs.map(q=>five(g(q)).abbrev).mkString+"/"+ws.map(q=>five(g(q)).abbrev).mkString }; if(m==best) ways+=1 }
					else if(need.length-java.lang.Long.bitCount(x|rest(k)(0))-java.lang.Long.bitCount(y|rest(k)(1))-java.lang.Long.bitCount(w|rest(k)(2))<=best) for(v<-g.indices;o<-g.indices){ var ok=true; var u=used; var x1=x; var y1=y; var w1=w; var p=0; while(ok&&p<3){ val m=if(p==odd) o else v; val d=id(k,p,m); if(!fine(k)(p)(m)||(cl(d)&u)!=0) ok=false else { u|=1L<<d; val q=ms(k)(p)(m); x1|=q(0); y1|=q(1); w1|=q(2) }; p+=1 }; if(ok){ vs(k)=v; ws(k)=o; go(k+1,u,x1,y1,w1) } }
				go(0,0L,0L,0L,0L); sb.append(s" ${if(el) "EL" else "CSY"} odd ${odd+1}: needs ${need.length} least short $best (${ways}) $how;") } }
		println(s"$i main ${s.n} false $mf$sb [${(System.nanoTime-z)/1000000000}s]"); System.out.flush() } }
}
