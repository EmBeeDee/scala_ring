import T._
import java.util.SplittableRandom
import java.util.concurrent._

/** Improves a true peal made of an exact three part, courses of varied methods singled into each part, and at most one changed stretch in one part, keeping that structure */
object Polish {
	val NW=Repair.NW; val K=8; val M=80; val rounds=lhIx((1 to 8).toList); import Deviate.ways
	def digits(k:Int,high:Boolean)=Array.tabulate(8)(i=>((k>>>(3*(if(high) 7-i else i)))&7)+1)
	val high={ val k=rows(rounds,"B")(0); if(digits(k,true).toList==(1 to 8).toList) true else { require(digits(k,false).toList==(1 to 8).toList,"row order"); false } }
	def run(a:Int,b:Int,c:Int,d:Int)=(b-a==1&&c-b==1&&d-c==1)||(a-b==1&&b-c==1&&c-d==1)
	/** runs of four front and back, 65s and Queens in a lead, by lead head*7+method */
	val mus:Array[Int]=Array.tabulate(NW)(l=>rows(l/NM,five(l%NM).abbrev).map{k=>val r=digits(k,high); (if(run(r(0),r(1),r(2),r(3))) 1 else 0)+(if(run(r(4),r(5),r(6),r(7))) 1 else 0)+(if(r(4)==6&&r(5)==5&&r(6)==7&&r(7)==8) 1 else 0)+(if(r(5)==4&&r(6)==6&&r(7)==8&&(r(4)==2||r(4)==3)) 1 else 0)}.sum)
	class St(txt:String,seed:Long,wD:Double,wC:Double,wM:Double,wB:Double,wR:Double){ val rnd=new SplittableRandom(seed); val F=new Array[Int](NW); val A=new Array[Int](343); val cnt=new Array[Int](NM); var pairs=0; var miss=343; var music=0
		var n=0; var mq=new Array[Int](M); var mh=new Array[Int](M); var pe=Array(0,0,0); var bi=Array[Int](); var bm=Array[Array[Array[Int]]](); var dp=0; var df=0; var dl=0; var dh=Array[Int](); var dq=Array[Int]()
		def img(x:Int,p:Int)=if(p==0) x else mulP(pe(p))(x/7)*7+x%7
		def on(l:Int)={ pairs+=F(l); val v=Repair.nbr(l); var i=0; while(i<v.length){ F(v(i))+=1; i+=1 }; val u=Repair.work(l); i=0; while(i<7){ if(A(u(i))==0) miss-=1; A(u(i))+=1; i+=1 }; cnt(l%NM)+=1; music+=mus(l) }
		def off(l:Int)={ val v=Repair.nbr(l); var i=0; while(i<v.length){ F(v(i))-=1; i+=1 }; pairs-=F(l); val u=Repair.work(l); i=0; while(i<7){ A(u(i))-=1; if(A(u(i))==0) miss+=1; i+=1 }; cnt(l%NM)-=1; music-=mus(l) }
		def triple(x:Int,z:Int,s:Int)={ var p=0; while(p<3){ val l=img(x,p)*NM+z/3; if(s>0) on(l) else off(l); p+=1 } }
		def blockHead(b:Int,p:Int)=swap34(next(img(mh(bi(b)),p))(mq(bi(b))))
		def block(b:Int,s:Int)=for(p<-0 until 3){ var y=blockHead(b,p); for(j<-0 until 7){ val l=y*NM+bm(b)(p)(j); if(s>0) on(l) else off(l); y=next(y)(bm(b)(p)(j)*3) } }
		def devOn()={ var i=0; while(i<dl){ off(img(mh(df+i),dp)*NM+mq(df+i)/3); i+=1 }; i=0; while(i<dh.length){ on(dh(i)*NM+dq(i)/3); i+=1 } }
		def devOff()={ var i=0; while(i<dh.length){ off(dh(i)*NM+dq(i)/3); i+=1 }; i=0; while(i<dl){ on(img(mh(df+i),dp)*NM+mq(df+i)/3); i+=1 } }
		def rebuild()={ java.util.Arrays.fill(F,0); java.util.Arrays.fill(A,0); java.util.Arrays.fill(cnt,0); pairs=0; miss=343; music=0; for(i<-0 until n) triple(mh(i),mq(i),1); for(b<-bi.indices) block(b,1); devOn() }
		read()
		/** finds the part which is repeated, the varied courses and the changed stretch, and the most musical lead to start from */
		def read()={ val t=txt.replaceAll("[ |]",""); val base=Repair.parse(t.replaceAll("[{}]","")); val inDev=new Array[Boolean](base.length); var i=0; var c= -1; var dv=false; var at= -1; while(i<t.length){ t(i) match { case '{'=>{ dv=true; at=c+1 }; case '}'=>dv=false; case ch if ch.isUpper=>{ c+=1; inDev(c)=dv }; case _=> }; i+=1 }
			val keep=base.indices.filter(i=> !base(i)._3).toArray; val m=keep.count(i=> !inDev(i)); val devLen=inDev.count(x=>x); val cut=keep.count(_<at)
			def link(i:Int)=i+1<base.length&&base(i+1)._3
			def entry(i:Int)=if(link(i)) base(i)._2/3*3+(if(base(i)._2%3==2) 0 else 9) else base(i)._2
			val fits=for(k<-0 to 9 if (m+k)%3==0&&(devLen>0||k==0)) yield { val nn=(m+k)/3; val slot=Array.fill(3*nn)(-1); var a=0; for(i<-keep if !inDev(i)){ if(devLen>0&&a==cut) a+=k; if(a<3*nn) slot(a)=i; a+=1 }; val ok=(0 until nn).forall{r=>val s=(0 until 3).map(p=>slot(r+p*nn)).filter(_>=0).map(i=>(entry(i),link(i))); s.nonEmpty&&s.distinct.size==1}; (ok,nn,k,slot) }
			val (_,nn,k,slot)=fits.find(_._1).getOrElse(sys.error("no exact part")); n=nn
			val q0=Array.tabulate(nn)(r=>entry((0 until 3).map(p=>slot(r+p*nn)).find(_>=0).get)); val hs=new Array[Int](3*nn+1); hs(0)=rounds; for(a<-0 until 3*nn) hs(a+1)=next(hs(a))(q0(a%nn)); require(hs(3*nn)==rounds,"part does not repeat")
			val lks=(0 until nn).filter(r=>(0 until 3).map(p=>slot(r+p*nn)).find(_>=0).exists(link)); require(lks.forall(r=>(0 until 3).forall(p=>slot(r+p*nn)>=0)),"stretch meets a course")
			val dStart=cut; val all=base.map(b=>b._1*NM+b._2/3)
			val starts=(0 until 3*nn).filter(a=>hs(a)%7==0&& !(k>0&&(0 until k).exists(j=>(dStart+j-a+3*nn)%(3*nn)%nn==nn-1&&j<k-1)))
			def tune(a:Int)=all.map(l=>mus((mulP(inv(hs(a)/7))(l/NM/7)*7+l/NM%7)*NM+l%NM)).sum
			val s=starts.maxBy(tune); val iv=inv(hs(s)/7); def re(x:Int)=mulP(iv)(x/7)*7+x%7
			for(i<-0 until nn){ mq(i)=q0((s+i)%nn); mh(i)=re(hs((s+i)%(3*nn))) }; val e=re(hs((s+nn)%(3*nn)))/7; pe=Array(0,e,mulP(e)(e))
			bi=lks.map(r=>(r-s%nn+nn)%nn).sorted.toArray; bm=bi.map(b=>Array.tabulate(3){p=>val i=slot((s+b+p*nn)%(3*nn)); Array.tabulate(7)(j=>base(i+1+j)._2/3)})
			if(k>0||devLen>0){ val a=(dStart-s+3*nn)%(3*nn); dp=a/nn; df=a%nn; dl=k; val ds=base.indices.filter(inDev(_)).toArray; dh=ds.map(i=>re(base(i)._1)); dq=ds.map(i=>base(i)._2) }; rebuild() }
		def seq(f:(Int,Int)=>Unit)={ var p=0; while(p<3){ var i=0; while(i<n){ if(dl>0&&p==dp&&i==df){ var j=0; while(j<dq.length){ f(dq(j)/3,0); j+=1 }; i+=dl } else { f(mq(i)/3,0); var b=0; while(b<bi.length){ if(bi(b)==i){ var j=0; while(j<7){ f(bm(b)(p)(j),1); j+=1 } }; b+=1 }; i+=1 } }; p+=1 } }
		var com=0; var over=0
		def scan()={ com=0; over=0; var last= -1; var len=0; seq((m,_)=>{ if(m==last){ len+=1; if(len>4) over+=1 } else { if(last>=0) com+=1; last=m; len=1 } }) }
		def leads=3*n+21*bi.length-dl+dh.length
		def energy={ scan(); val mx=cnt.max; val mn=cnt.min; val k=leads; pairs+miss+wD*math.max(dl,dh.length)-wC*com-wM*music+wR*over+wB*math.max(0.0,0.75*mx-mn)+(if(k<157) (157-k)*0.5 else if(k>165) (k-165)*0.5 else 0.0) }
		val wt=new Array[Double](NM*3); val gd=Array(1.0,0.7,0.5)
		def weigh(x:Int,left:Int,y:Int,t:Double)={ var s=0.0; var m=0; val nx=next(x); val x1=img(x,1); val x2=img(x,2); while(m<NM){ val l=x*NM+m; val l1=x1*NM+m; val l2=x2*NM+m; val u=Repair.work(l); val u1=Repair.work(l1); val u2=Repair.work(l2); var c=0; var g=0; while(g<7){ if(A(u(g))==0) c+=1; if(u1(g)!=u(g)){ if(A(u1(g))==0) c+=1; if(A(u2(g))==0) c+=1 }; g+=1 }
				val v=math.exp((c-F(l)-F(l1)-F(l2)+wM*(mus(l)+mus(l1)+mus(l2)))/t); var z=m*3; while(z<m*3+3){ val w=nx(z); val r=if(w<0) 0.0 else ways(left-1,w,y); wt(z)=if(r>0) v*r*gd(z%3) else 0.0; s+=wt(z); z+=1 }; m+=1 }; s }
		class Copy(val n:Int,val mq:Array[Int],val mh:Array[Int],val bi:Array[Int],val bm:Array[Array[Array[Int]]],val d:(Int,Int,Int),val dh:Array[Int],val dq:Array[Int])
		def copy=new Copy(n,mq.clone,mh.clone,bi.clone,bm.map(_.map(_.clone)),(dp,df,dl),dh.clone,dq.clone)
		def load(c:Copy)={ n=c.n; mq=c.mq.clone; mh=c.mh.clone; bi=c.bi.clone; bm=c.bm.map(_.map(_.clone)); dp=c.d._1; df=c.d._2; dl=c.d._3; dh=c.dh.clone; dq=c.dq.clone; rebuild() }
		var best:Copy=copy; var bestE=if(pairs+miss==0) energy else 1e9; val acc=new Array[Int](4)
		def pick(s:Double)={ var r=rnd.nextDouble()*s; var c= -1; var z=0; while(z<NM*3&&r>=0){ if(wt(z)>0){ c=z; r-=wt(z) }; z+=1 }; c }
		def anneal(moves:Long,t0:Double,t1:Double)={ var e=energy; var mv=0L; while(mv<moves){ val t=t0*math.pow(t1/t0,mv.toDouble/moves); mv+=1; val e0=e
				rnd.nextInt(8) match {
					case 0|1|2|3=>{ val i=rnd.nextInt(n); val k=1+rnd.nextInt(K); val k2=k+(rnd.nextInt(8) match { case 0=> -1; case 1=>1; case 2=> -2; case 3=>2; case _=>0 })
						if(k2>=1&&k2<=K&&i+k<=n&&n-k+k2<M-1&& !bi.exists(b=>b>=i&&b<i+k)&& !(dl>0&&df<i+k&&i<df+dl)){ val x0=mh(i); val y=if(i+k<n) mh(i+k) else pe(1)*7
							if(ways(k2,x0,y)>0){ val oh=mh.slice(i,i+k); val oq=mq.slice(i,i+k); var j=0; while(j<k){ triple(oh(j),oq(j),-1); j+=1 }
								var lr=0.0; j=0; while(j<k){ val s=weigh(oh(j),k-j,y,t); lr+=math.log(wt(oq(j))/s); triple(oh(j),oq(j),1); j+=1 }; j=0; while(j<k){ triple(oh(j),oq(j),-1); j+=1 }
								val nh=new Array[Int](k2); val nq=new Array[Int](k2); var x=x0; j=0; while(j<k2){ val s=weigh(x,k2-j,y,t); val z=pick(s); lr-=math.log(wt(z)/s); nh(j)=x; nq(j)=z; triple(x,z,1); x=next(x)(z); j+=1 }
								val h0=mh; val q0=mq; val n0=n; val b0=bi; val f0=df; if(k!=k2){ mh=mh.clone; mq=mq.clone; System.arraycopy(h0,i+k,mh,i+k2,n-i-k); System.arraycopy(q0,i+k,mq,i+k2,n-i-k); n=n-k+k2; bi=bi.map(b=>if(b>=i+k) b+k2-k else b); if(df>=i+k) df+=k2-k }
								j=0; while(j<k2){ mh(i+j)=nh(j); mq(i+j)=nq(j); j+=1 }; val ne=energy
								if(math.log(rnd.nextDouble())<(e-ne)/t+lr){ e=ne; if(nq.toList!=oq.toList) acc(0)+=1 } else { j=0; while(j<k2){ triple(nh(j),nq(j),-1); j+=1 }; if(k!=k2){ mh=h0; mq=q0; n=n0; bi=b0; df=f0 } else { j=0; while(j<k){ mh(i+j)=oh(j); mq(i+j)=oq(j); j+=1 } }; j=0; while(j<k){ triple(oh(j),oq(j),1); j+=1 } } } } }
					case 4|5|6=>{ val c=1+rnd.nextInt(3); val ch=Array.fill(c){ val b=rnd.nextInt(bi.length); val p=rnd.nextInt(3); val j=rnd.nextInt(7); (b,p,j) }.distinct; val ls=ch.map{case (b,p,j)=>var y=blockHead(b,p); var a=0; while(a<j){ y=next(y)(bm(b)(p)(a)*3); a+=1 }; y*NM}; val old=ch.map{case (b,p,j)=>bm(b)(p)(j)}
						for(a<-ch.indices) off(ls(a)+old(a)); for(a<-ch.indices){ val (b,p,j)=ch(a); val m=if(old(a)>=5) 5+rnd.nextInt(2) else Array(1,3,4)(rnd.nextInt(3)); bm(b)(p)(j)=m; on(ls(a)+m) }
						val ne=energy; if(ne<=e||rnd.nextDouble()<math.exp((e-ne)/t)){ e=ne; acc(1)+=1 } else { for(a<-ch.indices){ val (b,p,j)=ch(a); off(ls(a)+bm(b)(p)(j)) }; for(a<-ch.indices){ val (b,p,j)=ch(a); bm(b)(p)(j)=old(a); on(ls(a)+old(a)) } } }
					case _=>if(rnd.nextInt(12)==0){ val b=rnd.nextInt(bi.length); val i=rnd.nextInt(n); if(mq(i)%3==0&&seconds(mq(i)/3)&& !bi.contains(i)&&swap34(next(mh(i))(mq(i)))>=0&& !(dl>0&&i>=df&&i<df+dl)){ val o=bi(b); block(b,-1); bi(b)=i; block(b,1); val ne=energy; if(ne<=e||rnd.nextDouble()<math.exp((e-ne)/t)){ e=ne; acc(3)+=1 } else { block(b,-1); bi(b)=o; block(b,1) } } }
						else { val o=(dp,df,dl); val oh=dh; val oq=dq; devOff(); dl=0; dh=Array(); dq=Array(); var ok=true
							if(rnd.nextInt(15)>0){ val near=o._3>0&&rnd.nextInt(3)>0; val p=if(near) o._1 else rnd.nextInt(3); val from=if(near) o._2+rnd.nextInt(3)-1 else rnd.nextInt(n); val len=if(near) o._3+rnd.nextInt(3)-1 else 1+rnd.nextInt(K); val m=len+(rnd.nextInt(6) match { case 0=> -1; case 1=>1; case _=>0 })
								if(from<0||len<1||len>K||from+len>n||m<1||m>K||bi.exists(b=>b>=from&&b<from+len)) ok=false else { val y=if(from+len<n) img(mh(from+len),p) else if(p==2) rounds else pe(p+1)*7; val x0=img(mh(from),p); if(ways(m,x0,y)==0) ok=false else { var i=0; while(i<len){ off(img(mh(from+i),p)*NM+mq(from+i)/3); i+=1 }; val a=new Array[Int](m); val b=new Array[Int](m); var x=x0; var j=0
									while(j<m){ var s=0.0; var z=0; while(z<NM*3){ val v=next(x)(z); val g=if(v<0) 0.0 else ways(m-j-1,v,y); wt(z)=if(g>0){ val u=Repair.work(x*NM+z/3); var c=0; var h=0; while(h<7){ if(A(u(h))==0) c+=1; h+=1 }; g*math.exp((c-F(x*NM+z/3))/(t+0.15)) } else 0.0; s+=wt(z); z+=1 }; val c=pick(s); a(j)=x; b(j)=c; on(x*NM+c/3); x=next(x)(c); j+=1 }
									dp=p; df=from; dl=len; dh=a; dq=b } } }
							if(ok){ val ne=energy; if(ne<=e||rnd.nextDouble()<math.exp((e-ne)/t)){ e=ne; acc(2)+=1 } else ok=false }
							if(!ok){ devOff(); dp=o._1; df=o._2; dl=o._3; dh=oh; dq=oq; devOn() } } }
				if(e<e0-1e-9&&e<bestE-1e-9&&pairs+miss==0){ bestE=e; best=copy } }
			load(best); scan(); this }
		def text={ val sb=new StringBuilder; for(p<-0 until 3){ var i=0; while(i<n){ if(dl>0&&p==dp&&i==df){ sb.append("{"); for(z<-dq){ sb.append(five(z/3).abbrev+calls(z%3)); if(z%3>0) sb.append(" ") }; sb.append("} "); i+=dl } else { sb.append(five(mq(i)/3).abbrev); val b=bi.indexOf(i); if(b>=0) sb.append("' ["+bm(b)(p).map(five(_).abbrev).mkString+"]' ") else { sb.append(calls(mq(i)%3)); if(mq(i)%3>0) sb.append(" ") }; i+=1 } }; sb.append("| ") }; sb.toString }
		def sum=s"length ${leads*32} false $pairs missing $miss changed ${math.max(dl,dh.length)} com $com over4 $over music $music balance ${100*cnt.min/cnt.max}"
	}
	def main(a:Array[String]):Unit={ val z=System.nanoTime; val g=a.map(_.split("=")).filter(_.length==2).map(x=>x(0)->x(1)).toMap; def d(k:String,v:Double)=g.get(k).map(_.toDouble).getOrElse(v)
		val comps=g("files").split(",").flatMap(f=>scala.io.Source.fromFile(f).getLines()).filter(l=>l.startsWith("  ")&&l.contains("[")).map(_.trim).distinct.drop(d("skip",0).toInt).take(d("take",1000).toInt); val ex=Executors.newFixedThreadPool(d("threads",1).toInt)
		val fs=for((c,i)<-comps.zipWithIndex;j<-0 until d("reps",1).toInt) yield ex.submit(new Callable[Unit]{ def call()=try { val r=new St(c,d("seed",1).toLong+100*i+j,d("wD",0.05),d("wC",0.02),d("wM",0.01),d("wB",0.05),d("wR",0.05)); r.scan(); val s=r.sum; r.anneal(d("moves",3e5).toLong,d("t0",0.3),d("t1",0.12)); Polish.synchronized{ println(s"$i.$j  $s\n  ->  ${r.sum}  moves ${r.acc.mkString(" ")} [${(System.nanoTime-z)/1000000000}s]"); println("  "+r.text); System.out.flush() } } catch { case t:Throwable=>println(s"$i.$j $t"); t.printStackTrace() } })
		fs.foreach(_.get); ex.shutdown() }
}
