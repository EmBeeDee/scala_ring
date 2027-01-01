import T._
import java.util.SplittableRandom
import java.util.concurrent._

/** Mends a near miss of the wider search with one changed stretch of leads in the third part, and by changing methods within the parts */
object Finish { import Core7Blocks.ways; import Vary.{kin,rounds}; import R.workR
	val K=8
	class Fin(sol:Vary.Sol,seed:Long,turn:Int,wD:Double,wV:Double,wS:Double,st:Int=lhIx((1 to 8).toList)) extends Vary.Run(seed,turn,1,79,0.33,0.34,0.0,wV,wS,0,0,0,st){ load(sol)
		var df=0; var dl=0; var dh=Array[Int](); var dq=Array[Int]()
		def devOn()={ var i=df; while(i<df+dl){ off(a2(h(i))*NM+w(i)); i+=1 }; i=0; while(i<dh.length){ on(dh(i)*NM+dq(i)/3); i+=1 } }
		def devOff()={ var i=0; while(i<dh.length){ off(dh(i)*NM+dq(i)/3); i+=1 }; i=df; while(i<df+dl){ on(a2(h(i))*NM+w(i)); i+=1 } }
		def cost=wF1*pairs+lack+wD*math.max(dl,dh.length)+extra; val wF1=0.33; def right=pairs+miss==0
		val ww=new Array[Double](NM*3)
		/** makes a new stretch in place, or returns false */
		def fresh(of:Int,ol:Int):Boolean={ df=0; dl=0; dh=Array(); dq=Array(); if(rnd.nextInt(15)==0) return true; val by=ol>0&&rnd.nextInt(3)>0; val from=if(by) of+rnd.nextInt(3)-1 else rnd.nextInt(n); val len=if(by) ol+rnd.nextInt(3)-1 else 1+rnd.nextInt(K); val m=len+(rnd.nextInt(6) match { case 0=> -1; case 1=>1; case _=>0 }); if(from<0||len<1||len>K||from+len>n||m<1||m>K) return false
			val y=if(from+len<n) a2(h(from+len)) else start; var x=a2(h(from)); if(ways(m,x,y)==0) return false; var i=from; while(i<from+len){ off(a2(h(i))*NM+w(i)); i+=1 }; val a=new Array[Int](m); val b=new Array[Int](m); var j=0
			while(j<m){ var s=0.0; var q=0; while(q<NM*3){ val v=next(x)(q); val g=if(v<0) 0.0 else ways(m-j-1,v,y); ww(q)=if(g>0){ val r=x*NM+q/3; g*math.exp((gain(r,8)-wF1*(F(r)+32*I(r)))/(t+0.1)) } else 0.0; s+=ww(q); q+=1 }
				var u=rnd.nextDouble()*s; var c= -1; q=0; while(q<NM*3&&u>=0){ if(ww(q)>0){ c=q; u-=ww(q) }; q+=1 }; a(j)=x; b(j)=c; on(x*NM+c/3); x=next(x)(c); j+=1 }; df=from; dl=len; dh=a; dq=b; true }
		var ok=false
		def mend(moves:Int,t0:Double,t1:Double):Boolean={ var e=cost; var mv=0; ok=right; while(mv<moves&& !ok){ t=t0*math.pow(t1/t0,mv.toDouble/moves); mv+=1
				if(rnd.nextInt(3)==0){ val of=df; val ol=dl; val oh=dh; val oq=dq; devOff(); val made=fresh(of,ol); val ne=if(made) cost else 0.0; if(made&&(ne<=e||rnd.nextDouble()<math.exp((e-ne)/t))) e=ne else { if(made) devOff(); df=of; dl=ol; dh=oh; dq=oq; devOn() } }
				else { val i=rnd.nextInt(n); if(i<df||i>=df+dl){ val x=h(i); val m0=z(i)/3; val c=z(i)%3; val k0=w(i); val kk=kin(m0); if(kk.length>1){ take(x,m0,k0); val m1=kk(rnd.nextInt(kk.length)); val k1=kk(rnd.nextInt(kk.length)); put(x,m1,k1); z(i)=m1*3+c; w(i)=k1; val ne=cost; if(ne<=e||rnd.nextDouble()<math.exp((e-ne)/t)) e=ne else { take(x,m1,k1); put(x,m0,k0); z(i)=m0*3+c; w(i)=k0 } } } }
				ok=right }; ok }
		override def text={ val sb=new StringBuilder; for(p<-0 until 3){ var i=0; while(i<n){ if(p==2&&dl>0&&i==df){ sb.append("{"); for(q<-dq){ sb.append(five(q/3).abbrev+calls(q%3)); if(q%3>0) sb.append(" ") }; sb.append("} "); i+=dl } else { val in=(j:Int)=>j>=0&&j<n&&z(j)/3!=w(j)&& !(j>=df&&j<df+dl); if(in(i)&& !in(i-1)) sb.append("["); sb.append(five(if(p==2) w(i) else z(i)/3).abbrev); if(in(i)&& !in(i+1)) sb.append("]"); sb.append(calls(z(i)%3)); if(z(i)%3>0) sb.append(" "); i+=1 } }; sb.append("| ") }; sb.toString }
		def leads=3*n-dl+dh.length
	}
	def main(a:Array[String]):Unit={ val z=System.nanoTime; val g=a.map(_.split("=")).filter(_.length==2).map(x=>x(0)->x(1)).toMap; def dd(k:String,v:Double)=g.get(k).map(_.toDouble).getOrElse(v); def secs=(System.nanoTime-z)/1000000000
		val seed=dd("seed",1).toLong; val limit=dd("limit",45); val R0=dd("copies",8).toInt; val lo=dd("t1",0.1); val hi=dd("t0",0.36); val ts=Array.tabulate(R0)(i=>lo*math.pow(hi/lo,i.toDouble/(R0-1))); val rnd=new SplittableRandom(seed*99); val turn=1+(seed%2).toInt; val near=dd("near",5)
		val rs=Array.tabulate(R0)(i=>{ val r=new Vary.Run(seed*1000+i,turn,dd("lo",53).toInt,dd("hi",54).toInt,0.33,0.34,dd("wK",0.02),dd("wV",0.03),dd("wS",0.05),dd("wM",0),dd("wC",0),dd("wBal",0)); r.random(54); r }); val met=scala.collection.mutable.HashSet[Int](); val tally=new Array[Int](12); var got=0; var it=0L; val sf=new Array[Double](R0); var low=1e9; var tried=0L
		while(secs<limit){ it+=1; for(i<-0 until R0){ val r=rs(i); r.low=(1e9,""); r.anneal(500,ts(i),ts(i),false); sf(i)+=r.pairs/3.0+r.lack; low=math.min(low,r.low._1); if(r.low._1<=near){ val s=r.near; val k=(s.h.take(s.n).toList,s.z.take(s.n).toList,s.w.take(s.n).toList).hashCode; if(met.add(k)){ tried+=1; val f=new Fin(s,rnd.nextLong(),turn,0.03,0.03,0.05); f.mend(dd("mend",30000).toInt,0.4,0.1); var u=f.pairs+f.miss; tally(math.min(u,11))+=1
					if(u==0){ got+=1; f.extra; println(s"TRUE [${secs}s] length ${f.leads*32} varied ${f.varied} in ${f.parts} changed ${f.dl} for ${f.dh.length}"); println("  "+f.text); System.out.flush() } } } }
			for(i<-(it%2).toInt until R0-1 by 2){ val d=(1/ts(i)-1/ts(i+1))*(rs(i).energy-rs(i+1).energy); if(d>=0||rnd.nextDouble()<math.exp(d)){ val x=rs(i); rs(i)=rs(i+1); rs(i+1)=x } } }
		println(f"[${secs}s] rounds $it lowest $low%.2f mean ${sf.map(x=>f"${x/it}%.1f").mkString(" ")} tried $tried left ${tally.mkString(" ")} true $got") }
}
