import T._
import java.util.SplittableRandom
import java.util.concurrent._

/** Mends a near miss of the wider search with one changed stretch of leads in the third part, and by changing methods within the parts */
object Mend { var grow=0; import Core7Blocks.ways; import Trio.{kin,rounds,pair}; import R.workR
	val K=8
	class Fin(sol:Trio.Sol,seed:Long,turn:Int,wD:Double,wV:Double,wS:Double,st:Int=lhIx((1 to 8).toList),m0:Double=0,c0:Double=0,b0:Double=0) extends Trio.Run(seed,turn,1,79,0.33,0.34,if(m0>0) 0.02 else 0.0,wV,wS,m0,c0,b0,st){
		var df=0; var dl=0; var dh=Array[Int](); var dq=Array[Int]()
		def devOn()={ var i=df; while(i<df+dl){ off(a2(h(i))*NM+w(i)%NM); i+=1 }; i=0; while(i<dh.length){ on(dh(i)*NM+dq(i)/3); i+=1 } }
		def devOff()={ var i=0; while(i<dh.length){ off(dh(i)*NM+dq(i)/3); i+=1 }; i=df; while(i<df+dl){ on(a2(h(i))*NM+w(i)%NM); i+=1 } }
		def cost=wF1*pairs+lack+extra; val wF1=0.33; def right=pairs+miss==0
		val ww=new Array[Double](NM*3)
		/** makes a new stretch in place, or returns false */
		def fresh(of:Int,ol:Int):Boolean={ df=0; dl=0; dh=Array(); dq=Array(); if(rnd.nextInt(15)==0) return true; val by=ol>0&&rnd.nextInt(3)>0; val from=if(by) of+rnd.nextInt(3)-1 else rnd.nextInt(n); val len=if(by) ol+rnd.nextInt(3)-1 else 1+rnd.nextInt(K); val m=len+(if(grow>0) (if(rnd.nextInt(8)==0) 2 else 1) else rnd.nextInt(6) match { case 0=> -1; case 1=>1; case _=>0 }); if(from<0||len<1||len>K||from+len>n||m<1||m>K) return false
			val y=if(from+len<n) a2(h(from+len)) else start; var x=a2(h(from)); if(ways(m,x,y)==0) return false; var i=from; while(i<from+len){ off(a2(h(i))*NM+w(i)%NM); i+=1 }; val a=new Array[Int](m); val b=new Array[Int](m); var j=0
			while(j<m){ var s=0.0; var q=0; while(q<NM*3){ val v=next(x)(q); val g=if(v<0) 0.0 else ways(m-j-1,v,y); ww(q)=if(g>0){ val r=x*NM+q/3; g*math.exp((gain(r,8)-wF1*(F(r)+32*I(r)))/(t+0.1)) } else 0.0; s+=ww(q); q+=1 }
				var u=rnd.nextDouble()*s; var c= -1; q=0; while(q<NM*3&&u>=0){ if(ww(q)>0){ c=q; u-=ww(q) }; q+=1 }; a(j)=x; b(j)=c; on(x*NM+c/3); x=next(x)(c); j+=1 }; df=from; dl=len; dh=a; dq=b; true }
		var ok=false; load(sol)
		override def snap=new Trio.Sol(n,h.clone,z.clone,w.clone,df,dl,dh.clone,dq.clone)
		override def load(s:Trio.Sol)={ n=s.n; h=s.h.clone; z=s.z.clone; w=s.w.clone; df=s.df; dl=s.dl; dh=s.dh.clone; dq=s.dq.clone; rebuild() }
		override def rebuild()={ super.rebuild(); if(dh!=null) devOn() }
		override def allowed(i:Int,k:Int)=dl==0||i>=df+dl||i+k<=df
		override def shifted(i:Int,k:Int,k2:Int)=if(dl>0&&df>=i+k) df+=k2-k
		override def fits=leads>=157&&leads<=165&&(Trio.ref<0||(0 until n).exists(h(_)==Trio.ref))
		override val hasOther=true
		/** adds the changed stretch, the leads where parts 1 and 2 differ, and the length of the whole peal, to the cost of its shape */
		override def extra={ var c=super.extra+wD*math.max(dl,dh.length); if(Trio.wT>0){ var i=0; while(i<n){ if(z(i)/3!=w(i)/NM) c+=Trio.wT; i+=1 } }; if(m0>0){ c+=(if(leads<157) (157-leads)*0.5 else if(leads>165) (leads-165)*0.5 else 0.0); if(dl>0){ var last= -1; var q=0; val a=if(df>0) w(df-1)%NM else -1; last=a; while(q<dq.length){ if(dq(q)/3==last) c+=2*c0; last=dq(q)/3; q+=1 }; if(df+dl<n&&w(df+dl)%NM==last) c+=2*c0 } }; c }
		override def other(e:Double)={ val of=df; val ol=dl; val oh=dh; val oq=dq; devOff(); val made=fresh(of,ol); val ne=if(made) energy else 0.0; if(made&&(ne<=e||rnd.nextDouble()<math.exp((e-ne)/t))) ne else { if(made) devOff(); df=of; dl=ol; dh=oh; dq=oq; devOn(); e } }
		def mend(moves:Int,t0:Double,t1:Double):Boolean={ var e=cost; var mv=0; ok=right; while(mv<moves&& !ok){ t=t0*math.pow(t1/t0,mv.toDouble/moves); mv+=1
				if(rnd.nextInt(3)==0){ val of=df; val ol=dl; val oh=dh; val oq=dq; devOff(); val made=fresh(of,ol); val ne=if(made) cost else 0.0; if(made&&(ne<=e||rnd.nextDouble()<math.exp((e-ne)/t))) e=ne else { if(made) devOff(); df=of; dl=ol; dh=oh; dq=oq; devOn() } }
				else { val i=rnd.nextInt(n); if(i<df||i>=df+dl){ val x=h(i); val m0=z(i)/3; val c=z(i)%3; val k0=w(i); val kk=kin(m0); if(kk.length>1){ take(x,m0,k0); val m1=kk(rnd.nextInt(kk.length)); val k1=pair(m1)(rnd.nextInt(pair(m1).length)); put(x,m1,k1); z(i)=m1*3+c; w(i)=k1; val ne=cost; if(ne<=e||rnd.nextDouble()<math.exp((e-ne)/t)) e=ne else { take(x,m1,k1); put(x,m0,k0); z(i)=m0*3+c; w(i)=k0 } } } }
				ok=right }; ok }
		override def text={ val sb=new StringBuilder; for(p<-0 until 3){ var i=0; while(i<n){ if(p==2&&dl>0&&i==df){ sb.append("{"); for(q<-dq){ sb.append(five(q/3).abbrev+calls(q%3)); if(q%3>0) sb.append(" ") }; sb.append("} "); i+=dl } else { val in=(j:Int)=>j>=0&&j<n&&w(j)!=z(j)/3*(NM+1)&& !(j>=df&&j<df+dl); if(in(i)&& !in(i-1)) sb.append("["); sb.append(five(if(p==2) w(i)%NM else if(p==1) w(i)/NM else z(i)/3).abbrev); if(in(i)&& !in(i+1)) sb.append("]"); sb.append(calls(z(i)%3)); if(z(i)%3>0) sb.append(" "); i+=1 } }; sb.append("| ") }; sb.toString }
		def leads=3*n-dl+dh.length
		def count={ var c=0; for(i<-0 until n){ c+=ru(h(i)*NM+z(i)/3)+ru(a1(h(i))*NM+w(i)/NM)+(if(i>=df&&i<df+dl) 0 else ru(a2(h(i))*NM+w(i)%NM)) }; for(i<-dh.indices) c+=ru(dh(i)*NM+dq(i)/3); c }
		override def sum1={ extra; f"length ${leads*32} varied $varied in $parts changed $dl for ${dh.length} music $music%.1f runs $count balance ${100*cnt.min/cnt.max} E $bestE%.2f true $nTrue" }
	}
}
