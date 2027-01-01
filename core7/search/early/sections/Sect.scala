import T._
import java.util.SplittableRandom

/** Anneals an exact three part block with at most a few substitutions. Each substitution rings other methods in one part in place of leads of the block between one call and the next, and no two touch the same leads, so every course is the same in at least two parts */
object Sect { import R.{NR,workR}; import Trio.nb
	val K=12; val M=76; val id=permIx((1 to 8).toList); val rounds=id*7; val cw=Array(1.0,0.5,0.35)
	/** weight of all the ways from place a in the plain course to a relative lead head in k leads */
	val W=new Array[Array[Array[Double]]](K+1)
	def ways(k:Int,x:Int,y:Int)=W(k)(x%7)(mulP(inv(x/7))(y/7)*7+y%7)
	W(0)=Array.tabulate(7,N)((a,t)=>if(t==rounds+a) 1.0 else 0.0); for(k<-1 to K) W(k)=Array.tabulate(7,N)((a,t)=>(0 until NM*3).map{q=>val v=next(rounds+a)(q); if(v<0) 0.0 else cw(q%3)*ways(k-1,v,t)}.sum)
	/** the same for k leads of which only the last is called, with call c */
	val WL=Array.fill(3)(new Array[Array[Array[Double]]](K+1)); for(c<-0 until 3){ WL(c)(0)=W(0); for(k<-1 to K) WL(c)(k)=Array.tabulate(7,N)((a,t)=>(0 until NM).map{m=>val v=next(rounds+a)(m*3+(if(k==1) c else 0)); if(v<0) 0.0 else WL(c)(k-1)(v%7)(mulP(inv(v/7))(t/7)*7+t%7)}.sum) }
	def waysL(c:Int,k:Int,x:Int,y:Int)=if(c<0) ways(k,x,y) else WL(c)(k)(x%7)(mulP(inv(x/7))(y/7)*7+y%7)
	/** lead heads as they are in each part */
	val at=Array(Array.tabulate(N)(h=>h),Array.tabulate(N)(h=>mulP(pe)(h/7)*7+h%7),Array.tabulate(N)(h=>mulP(mulP(pe)(pe))(h/7)*7+h%7)); val back=Array(at(0),at(2),at(1))
	val tenor=Array.tabulate(N)(h=>lh(h).indexOf(8)+1)
	/** counts for each lead: 5678 at the back, 5678 at the front, 8765 at either end, all runs of four, 6578 at the back */
	val tally:Array[Array[Int]]=Array.tabulate(NR)(l=>{ val c=new Array[Int](5); for(k<-rows(l/NM,five(l%NM).abbrev)){ val r=V.digits(k,V.high); def is(i:Int,s:String)=(0 until 4).forall(j=>r(i+j)==s(j)-'0'); if(is(4,"5678")) c(0)+=1; if(is(0,"5678")) c(1)+=1; if(is(0,"8765")||is(4,"8765")) c(2)+=1; for(i<-Seq(0,4) if V.run(r(i),r(i+1),r(i+2),r(i+3))) c(3)+=1; if(is(4,"6578")) c(4)+=1 }; c })
	val worth=tally.map(c=>1.0*c(0)+0.7*c(1)+0.35*c(2)+0.12*c(3)+0.15*c(4))
	def from(x:Int,r:Int)=(mulP(inv(x/7))(r/NM/7)*7+r/NM%7)*NM+r%NM
	val mus=new Array[Array[Double]](120); def musicOf(x:Int)={ if(mus(x/7)==null) mus(x/7)=Array.tabulate(NR)(r=>worth(from(x,r))); mus(x/7) }
	/** part p rings leads q from lead heads x in place of l leads from place s */
	class Sub(val p:Int,val s:Int,val l:Int,val x:Array[Int],val q:Array[Int]){ def e=s+l; def call=q(q.length-1)%3; def to(s2:Int)=new Sub(p,s2,l,x,q); def len(l2:Int)=new Sub(p,s,l2,x,q) }
	class Sol(val n:Int,val h:Array[Int],val z:Array[Int],val subs:Array[Sub])
	class Opt(val most:Int,val hi:Int,val wS:Double,val wL:Double,val wSig:Double,val wM:Double,val wC:Double,val wBal:Double,val ref:Int,val goal:Int=0,val wOver:Double=0,val strict:Boolean=false)
	val wi=Array.tabulate(343)(i=>if((i/7)%7+2>=5) 1.0 else 0.34); val wF=0.33
	class Run(seed:Long,o:Opt){ val rnd=new SplittableRandom(seed); var t=0.2; val mu=if(o.ref>=0) musicOf(o.ref) else new Array[Double](NR)
		var n=0; var h=new Array[Int](M); var z=new Array[Int](M); var subs=Array[Sub](); val F=new Array[Int](NR); val I=new Array[Int](NR); val A=new Array[Int](343); val cnt=new Array[Int](NM); var pairs=0; var miss=343; var lack=wi.sum; var music=0.0
		def on(r:Int)={ pairs+=F(r)+I(r)*32; val b=nb(r); var i=0; while(i<b.length){ F(b(i))+=1; i+=1 }; I(r)+=1; val u=workR(r); i=0; while(i<7){ if(A(u(i))==0){ miss-=1; lack-=wi(u(i)) }; A(u(i))+=1; i+=1 }; cnt(r%NM)+=1; music+=mu(r) }
		def off(r:Int)={ val b=nb(r); var i=0; while(i<b.length){ F(b(i))-=1; i+=1 }; I(r)-=1; pairs-=F(r)+I(r)*32; val u=workR(r); i=0; while(i<7){ A(u(i))-=1; if(A(u(i))==0){ miss+=1; lack+=wi(u(i)) }; i+=1 }; cnt(r%NM)-=1; music-=mu(r) }
		/** a lead rung in each part of the mask */
		def put(x:Int,q:Int,act:Int)={ var p=0; while(p<3){ if((act>>p&1)==1) on(at(p)(x)*NM+q/3); p+=1 } }
		def take(x:Int,q:Int,act:Int)={ var p=0; while(p<3){ if((act>>p&1)==1) off(at(p)(x)*NM+q/3); p+=1 } }
		def head(i:Int)=if(i<n) h(i) else at(1)(h(0))
		def base(p:Int,s:Int,l:Int,add:Boolean)={ var i=s; while(i<s+l){ if(add) put(h(i),z(i),1<<p) else take(h(i),z(i),1<<p); i+=1 } }
		def path(u:Sub,add:Boolean)={ var i=0; while(i<u.x.length){ if(add) put(u.x(i),u.q(i),1) else take(u.x(i),u.q(i),1); i+=1 } }
		def rebuild()={ Seq(F,I,A,cnt).foreach(java.util.Arrays.fill(_,0)); pairs=0; miss=343; lack=wi.sum; music=0; for(i<-0 until n) put(h(i),z(i),7); for(u<-subs){ base(u.p,u.s,u.l,false); path(u,true) } }
		def leads={ var c=3*n; var i=0; while(i<subs.length){ c+=subs(i).x.length-subs(i).l; i+=1 }; c }
		/** whether the substitution calls the same calls with the tenor in the same places */
		def sameCalls(u:Sub)={ var i=u.s; var j=0; var ok=true; while(ok&&(i<u.e||j<u.x.length)){ while(i<u.e&&z(i)%3==0) i+=1; while(j<u.x.length&&u.q(j)%3==0) j+=1; if(i<u.e&&j<u.x.length){ ok=z(i)%3==u.q(j)%3&&tenor(next(h(i))(z(i)))==tenor(next(u.x(j))(u.q(j))); i+=1; j+=1 } else ok=i>=u.e&&j>=u.x.length }; ok }
		val order=Array(0,5,4,2,6,3,1,0,7); val diff=new Array[Int](90)
		/** how many separate notes a substitution needs when set out as rows of calls: one for each run of changed leads in a row, where runs a lead apart are joined; and, in changed, how many leads change */
		var changed=0; var nts=0
		def notes(u:Sub)={ var k=0; var i=u.s; var j=0; var last= -1; changed=0
			while(i<u.e||j<u.x.length){ var i1=i; while(i1<u.e&&z(i1)%3==0) i1+=1; var j1=j; while(j1<u.x.length&&u.q(j1)%3==0) j1+=1; val c=i1<u.e; val b=if(c) i1-i+1 else i1-i; val l=if(j1<u.x.length) j1-j+1 else j1-j
				if(b==l){ var a=0; while(a<b){ diff(k)=if(z(i+a)/3==u.q(j+a)/3) 0 else 1; changed+=diff(k); k+=1; a+=1 } } else { diff(k)=1; k+=1; changed+=math.max(b,l) }
				i+=b; j+=l; if(c){ val o=order(tenor(next(h(i1))(z(i1)))); var r=i; while(r<n&&z(r)%3==0) r+=1; if(r<n&&order(tenor(next(h(r))(z(r))))<o){ diff(k)=2; k+=1 } }; if(b+l==0) i=u.e }
			var c=0; var gap=9; i=0; while(i<k){ if(diff(i)==2) gap=9 else if(diff(i)==1){ if(gap>1) c+=1; gap=0 } else gap+=1; i+=1 }; c }
		def free(i:Int)={ var ok=true; var j=0; while(j<subs.length){ if(subs(j).s<i&&i<subs(j).e) ok=false; j+=1 }; ok }
		def homeAt={ var r= -1; var i=0; while(r<0&&i<n){ if(h(i)%7==0&&(h(i)==o.ref||at(1)(h(i))==o.ref||at(2)(h(i))==o.ref)&&free(i)) r=i; i+=1 }; r }
		val ms=new Array[Int](3*M+60)
		def whole()={ var c=0; var p=0; while(p<3){ var i=0; while(i<n){ var j=0; var u:Sub=null; while(j<subs.length){ if(subs(j).p==p&&subs(j).s==i) u=subs(j); j+=1 }; if(u!=null){ var k=0; while(k<u.q.length){ ms(c)=u.q(k)/3; c+=1; k+=1 }; i=u.e } else { ms(c)=z(i)/3; c+=1; i+=1 } }; p+=1 }; c }
		def shape={ val l=leads; var c=(if(l<157) (157-l)*0.5 else if(l>o.hi) (l-o.hi)*0.5 else 0.0); var nt=0; var i=0; while(i<subs.length){ val u=subs(i); if(sameCalls(u)) nt+=notes(u) else { nt+=2; changed=math.max(u.l,u.x.length); c+=o.wSig }; c+=0.002*u.l+o.wL*changed; var j=0; while(j<i){ val v=subs(j); if(v.s-u.e<2&&u.s-v.e<2) c+=o.wSig; j+=1 }; i+=1 }; nts=nt; c+=o.wS*nt+o.wOver*math.max(0,nt-o.goal)
			if(o.wC>0){ val k=whole(); var f=0; while(f<k&&ms(f)==ms((f+k-1)%k)) f+=1; var r=0; i=1; while(i<k){ if(ms((f+i)%k)==ms((f+i-1)%k)){ r+=1; c+=(if(r>=4) 4 else 1)*o.wC } else r=0; i+=1 } }
			if(o.wBal>0){ var a=0; var b=1000; i=0; while(i<NM){ if(cnt(i)>a) a=cnt(i); if(cnt(i)<b) b=cnt(i); i+=1 }; c+=o.wBal*math.max(0.0,0.6*a-b) }
			if(o.ref>=0&&homeAt<0) c+=0.6; c-o.wM*music }
		def energy=wF*pairs+lack+shape
		def snap=new Sol(n,h.clone,z.clone,subs)
		def load(s:Sol)={ n=s.n; h=s.h.clone; z=s.z.clone; subs=s.subs; rebuild() }
		/** starts the block r leads later; the whole peal is unchanged */
		def turn(r:Int)={ if(r>0&&r<n&&free(r)){ val h2=h.clone; val z2=z.clone; for(i<-0 until n){ val j=(i+r)%n; h2(i)=if(i+r<n) h(j) else at(1)(h(j)); z2(i)=z(j) }; subs=subs.map(u=>if(u.s>=r) u.to(u.s-r) else new Sub((u.p+2)%3,u.s-r+n,u.l,u.x,u.q)); h=h2; z=z2 } }
		val wt=new Array[Double](NM*3); var sum=0.0; val nx=new Array[Int](K+1); val nq=new Array[Int](K+1)
		def gain(r:Int,least:Int)={ val u=workR(r); var g=0.0; var i=0; while(i<7){ if(A(u(i))==0&&(u(i)/7)%7+2<=least) g+=wi(u(i)); i+=1 }; g }
		def weigh(x:Int,left:Int,y:Int,act:Int,mode:Int)={ sum=0; val nx=next(x); var m=0; while(m<NM){ var v=0.0; var first=true; var p=0; while(p<3){ if((act>>p&1)==1){ val r=at(p)(x)*NM+m; v+=gain(r,if(first) 8 else 4)-wF*(F(r)+32*I(r))+o.wM*mu(r); first=false }; p+=1 }; v=math.exp(math.max(-600.0,v/t)); var c=0; while(c<3){ val a=if(mode>=0&&c!=(if(left==1) mode else 0)) -1 else nx(m*3+c); val g=if(a<0) 0.0 else waysL(mode,left-1,a,y); val w=if(g>0) v*cw(c)*g else 0.0; wt(m*3+c)=w; sum+=w; c+=1 }; m+=1 } }
		/** log chance of making a path which has been taken off; leaves it off */
		def logOf(x:Array[Int],q:Array[Int],i:Int,k:Int,y:Int,act:Int,mode:Int)={ var lr=0.0; var j=0; while(j<k){ weigh(x(i+j),k-j,y,act,mode); lr+=math.log(wt(q(i+j))/sum); put(x(i+j),q(i+j),act); j+=1 }; j=0; while(j<k){ take(x(i+j),q(i+j),act); j+=1 }; lr }
		/** makes a path in nx and nq and puts it on; returns its log chance */
		def make(x0:Int,y:Int,k:Int,act:Int,mode:Int)={ var lr=0.0; var x=x0; var j=0; while(j<k){ weigh(x,k-j,y,act,mode); var u=rnd.nextDouble()*sum; var c= -1; var q=0; while(q<NM*3&&u>=0){ if(wt(q)>0){ c=q; u-=wt(q) }; q+=1 }; lr+=math.log(wt(c)/sum); nx(j)=x; nq(j)=c; put(x,c,act); x=next(x)(c); j+=1 }; lr }
		def unmake(k:Int,act:Int)={ var j=0; while(j<k){ take(nx(j),nq(j),act); j+=1 } }
		def yes(d:Double)=d>=0||rnd.nextDouble()<math.exp(d)
		def newLen(k:Int)=k+(rnd.nextInt(8) match { case 0=> -1; case 1=>1; case 2=> -2; case 3=>2; case _=>0 })
		var e=0.0
		def moveBase():Boolean={ val i=rnd.nextInt(n); val k=1+rnd.nextInt(K-2); val k2=newLen(k); if(k2<1||k2>K||i+k>n||n-k+k2>=M-1) return false; var act=7; var mode= -1; var j=0; while(j<subs.length){ val u=subs(j); if((i<u.s&&u.s<i+k)||(i<u.e&&u.e<i+k)) return false; if(u.s<=i&&u.e>=i+k){ act&= ~(1<<u.p); mode=if(u.e==i+k) u.call else 0 }; j+=1 }
			val x0=h(i); val y=head(i+k); if(waysL(mode,k2,x0,y)<=0) return false; j=0; while(j<k){ take(h(i+j),z(i+j),act); j+=1 }; val lr=logOf(h,z,i,k,y,act,mode)-make(x0,y,k2,act,mode)
			val h0=h; val z0=z; val n0=n; val s0=subs; h=h0.clone; z=z0.clone; if(k!=k2){ System.arraycopy(h0,i+k,h,i+k2,n-i-k); System.arraycopy(z0,i+k,z,i+k2,n-i-k); n=n-k+k2; subs=s0.map(u=>if(u.s<=i&&u.e>=i+k) u.len(u.l+k2-k) else if(u.s>=i+k) u.to(u.s+k2-k) else u) }; System.arraycopy(nx,0,h,i,k2); System.arraycopy(nq,0,z,i,k2)
			val ne=energy; if(yes((e-ne)/t+lr)){ e=ne; true } else { unmake(k2,act); h=h0; z=z0; n=n0; subs=s0; j=0; while(j<k){ put(h(i+j),z(i+j),act); j+=1 }; false } }
		def set(j:Int,u:Sub)={ val c=subs.clone; c(j)=u; subs=c }
		def moveSub():Boolean={ if(subs.isEmpty) return false; val j=rnd.nextInt(subs.length); val u=subs(j); val c=u.x.length; val a=rnd.nextInt(c); val k=1+rnd.nextInt(K-2); val k2=newLen(k); if(a+k>c||k2<1||k2>K||c-k+k2>K+4) return false; val x0=u.x(a); val y=if(a+k<c) u.x(a+k) else at(u.p)(head(u.e)); val mode=if(a+k<c) 0 else u.call; if(waysL(mode,k2,x0,y)<=0) return false
			var i=0; while(i<k){ take(u.x(a+i),u.q(a+i),1); i+=1 }; val lr=logOf(u.x,u.q,a,k,y,1,mode)-make(x0,y,k2,1,mode); set(j,new Sub(u.p,u.s,u.l,u.x.take(a)++nx.take(k2)++u.x.drop(a+k),u.q.take(a)++nq.take(k2)++u.q.drop(a+k)))
			val ne=energy; if(yes((e-ne)/t+lr)){ e=ne; true } else { unmake(k2,1); set(j,u); i=0; while(i<k){ put(u.x(a+i),u.q(a+i),1); i+=1 }; false } }
		/** makes a substitution longer or shorter by a lead which is the same as the block */
		def moveEdge():Boolean={ if(subs.isEmpty) return false; val j=rnd.nextInt(subs.length); val u=subs(j); val c=u.x.length; val v:Sub=rnd.nextInt(4) match {
				case 0=>if(u.l>1&&c>1&&u.q(0)==z(u.s)) new Sub(u.p,u.s+1,u.l-1,u.x.drop(1),u.q.drop(1)) else null
				case 1=>if(u.l>1&&c>1&&u.q(c-1)==z(u.e-1)&&u.x(c-1)==at(u.p)(h(u.e-1))) new Sub(u.p,u.s,u.l-1,u.x.dropRight(1),u.q.dropRight(1)) else null
				case 2=>if(u.s>0&&z(u.s-1)%3==0&&c<K+4&&subs.forall(w=>(w eq u)||w.e<=u.s-1||w.s>=u.e)) new Sub(u.p,u.s-1,u.l+1,at(u.p)(h(u.s-1))+:u.x,z(u.s-1)+:u.q) else null
				case _=>if(u.e<n&&u.call==0&&c<K+4&&subs.forall(w=>(w eq u)||w.s>=u.e+1||w.e<=u.s)) new Sub(u.p,u.s,u.l+1,u.x:+at(u.p)(h(u.e)),u.q:+z(u.e)) else null }
			if(v==null) return false; set(j,v); val ne=energy; if(yes((e-ne)/t)){ e=ne; true } else { set(j,u); false } }
		/** takes a substitution away, or makes one, or puts another in its place */
		def moveNew():Boolean={ val j=rnd.nextInt(o.most); val old=if(j<subs.length) subs(j) else null; val s0=subs; val rest=if(old==null) subs else subs.filter(_ ne old); val none=old!=null&&rnd.nextInt(12)==0; val near=old!=null&&rnd.nextInt(2)==0
			val p=if(near&&rnd.nextInt(3)>0) old.p else rnd.nextInt(3); var s=if(near) old.s+rnd.nextInt(5)-2 else rnd.nextInt(n); if(!near&&rnd.nextBoolean()) while(s>0&&z(s-1)%3==0) s-=1; var l=if(near) old.l+rnd.nextInt(5)-2 else 1+rnd.nextInt(K-1); if(s>=0&&s<n&&l>0){ var f=0; while(f<l-1&&s+f<n-1&&z(s+f)%3==0) f+=1; l=math.min(l,f+1); if(rnd.nextInt(3)==0) while(l<K&&s+l<n&&z(s+l-1)%3==0) l+=1 }; val mode=if(none||s<0||l<1||s+l>n) 0 else z(s+l-1)%3; val k=newLen(l); if(!none&&(s<0||l<1||s+l>n||k<1||k>K||rest.exists(w=>w.s<s+l&&s<w.e))) return false
			val x0=if(none) 0 else at(p)(h(s)); val y=if(none) 0 else at(p)(head(s+l)); if(!none&&waysL(mode,k,x0,y)<=0) return false; var lr=0.0
			if(old!=null){ path(old,false); if(old.x.length<=K) lr+=logOf(old.x,old.q,0,old.x.length,at(old.p)(head(old.e)),1,old.call); base(old.p,old.s,old.l,true) }
			if(!none){ base(p,s,l,false); lr-=make(x0,y,k,1,mode); subs=rest:+new Sub(p,s,l,nx.take(k),nq.take(k)) } else { subs=rest; lr=0 }
			val ne=energy; if(yes((e-ne)/t+(if(old==null) 0.0 else lr))){ e=ne; true } else { if(!none){ unmake(k,1); base(p,s,l,true) }; if(old!=null){ base(old.p,old.s,old.l,false); path(old,true) }; subs=s0; false } }
		/** moves a substitution to another part, or gives its leads to the block and the block's to it */
		def moveSwap():Boolean={ if(subs.isEmpty) return false; val s0=subs; val j=rnd.nextInt(subs.length); val u=subs(j); val bx=u.x.map(back(u.p)(_))
			if(rnd.nextBoolean()){ val p=(u.p+1+rnd.nextInt(2))%3; val v=new Sub(p,u.s,u.l,bx.map(at(p)(_)),u.q); path(u,false); base(u.p,u.s,u.l,true); base(p,u.s,u.l,false); path(v,true); set(j,v); val ne=energy; if(yes((e-ne)/t)){ e=ne; true } else { path(v,false); base(p,u.s,u.l,true); base(u.p,u.s,u.l,false); path(u,true); subs=s0; false } }
			else { val k=u.l; val k2=u.x.length; if(n-k+k2>=M-1) return false; val act=7& ~(1<<u.p); val h0=h; val z0=z; val n0=n; val v=new Sub(u.p,u.s,k2,Array.tabulate(k)(i=>at(u.p)(h(u.s+i))),z.slice(u.s,u.e)); var i=0; while(i<k){ take(h(u.s+i),z(u.s+i),act); i+=1 }; path(u,false); path(v,true)
				h=h0.clone; z=z0.clone; System.arraycopy(h0,u.e,h,u.s+k2,n-u.e); System.arraycopy(z0,u.e,z,u.s+k2,n-u.e); n=n-k+k2; System.arraycopy(bx,0,h,u.s,k2); System.arraycopy(u.q,0,z,u.s,k2); i=0; while(i<k2){ put(h(u.s+i),z(u.s+i),act); i+=1 }; subs=s0.map(w=>if(w eq u) v else if(w.s>=u.e) w.to(w.s+k2-k) else w)
				val ne=energy; if(yes((e-ne)/t)){ e=ne; true } else { i=0; while(i<k2){ take(h(u.s+i),z(u.s+i),act); i+=1 }; path(v,false); path(u,true); h=h0; z=z0; n=n0; subs=s0; i=0; while(i<k){ put(h(u.s+i),z(u.s+i),act); i+=1 }; false } } }
		var best:Sol=null; var bestE=1e9; var low=1e9; var near:Sol=null; var nTrue=0L; val tried=new Array[Long](5); val took=new Array[Long](5)
		def anneal(moves:Long,t0:Double,t1:Double,stop:Boolean)={ e=energy; var mv=0L; while(mv<moves&& !(stop&&best!=null)){ if((mv&1023)==0){ t=t0*math.pow(t1/t0,mv.toDouble/moves); turn(rnd.nextInt(n)); if((mv&0xfffff)==0) rebuild(); e=energy }; mv+=1
				val c=rnd.nextInt(20); val k=if(c<8) 0 else if(c<12) 1 else if(c<14) 2 else if(c<18) 3 else 4; tried(k)+=1; val moved=k match { case 0=>moveBase(); case 1=>moveSub(); case 2=>moveEdge(); case 3=>moveNew(); case _=>moveSwap() }
				if(moved){ took(k)+=1; val f=pairs/3.0+lack+0.3*math.max(0,nts-o.goal); if(f<low-1e-9){ low=f; near=snap }; if(pairs+miss==0&&(!o.strict||nts<=o.goal)){ nTrue+=1; if(e<bestE-1e-9){ val l=leads; if(l>=157&&l<=o.hi&&(o.ref<0||homeAt>=0)){ bestE=e; best=snap } } } } }; this }
		def check()={ val a=(pairs,miss); val m=music; rebuild(); require(a==(pairs,miss)&&math.abs(m-music)<1e-6,s"counters $a against ${(pairs,miss)}"); var x=h(0); for(i<-0 until n){ require(h(i)==x,s"lead head $i"); x=next(x)(z(i)) }; require(x==head(n)); for(u<-subs){ require((u.s until u.e-1).forall(i=>z(i)%3==0)&&u.q.init.forall(_%3==0)&&u.call==z(u.e-1)%3,"past a call"); x=at(u.p)(h(u.s)); for(i<-u.x.indices){ require(u.x(i)==x); x=next(x)(u.q(i)) }; require(x==at(u.p)(head(u.e))) } }
		def tok(q:Int)=five(q/3).abbrev+calls(q%3)+(if(q%3>0) " " else "")
		/** the three parts, starting where the music is counted from, with the substitutions in brackets */
		def text={ val s=snap; val i=homeAt; if(i>0) turn(i); val k=if(i<0) 0 else (0 until 3).find(p=>at(p)(h(0))==o.ref).get; val r=(0 until 3).map{j=>val p=(j+k)%3; val sb=new StringBuilder; var i=0; while(i<n){ val u=subs.find(w=>w.p==p&&w.s==i).orNull; if(u!=null){ sb.append("["+u.q.map(tok).mkString+"] "); i=u.e } else { sb.append(tok(z(i))); i+=1 } }; sb.toString }.mkString("| ")+"| "; val d=subs.sortBy(_.s).map(u=>s"part ${(u.p-k+3)%3+1}: ${z.slice(u.s,u.e).map(tok).mkString.trim} > ${u.q.map(tok).mkString.trim}").mkString("; "); n=s.n; h=s.h; z=s.z; subs=s.subs; (r,d) }
		def tallyAll={ val c=new Array[Int](5); val x=if(o.ref>=0) o.ref else rounds; for(r<-0 until NR if I(r)>0;j<-0 until 5) c(j)+=I(r)*tally(from(x,r))(j); c }
		def sum1={ val c=tallyAll; val k=whole(); val m=ms.take(k).map(names(_)).mkString; f"NOTES ${subs.map(notes(_)).sum} changed ${subs.map{u=>notes(u); changed}.sum} subs ${subs.length} length ${leads*32} 5678s ${c(0)}+${c(1)} 8765s ${c(2)} runs ${c(3)} com ${(1 until k).count(i=>m(i)!=m(i-1))} longest ${"(.)\\1*".r.findAllIn(m+m).map(_.length).max} balance ${100*cnt.min/cnt.max} calls ${if(subs.forall(sameCalls)) "same" else "DIFFER"} E $bestE%.2f" }
	}
	/** a peal on one line, to be read back by parse */
	def line(s:Sol)=s"${s.h(0)}@${s.z.take(s.n).mkString(",")}@${s.subs.map(u=>(Seq(u.p,u.s,u.l,u.x(0))++u.q).mkString(",")).mkString(";")}"
	def walk(x0:Int,q:Array[Int])={ var x=x0; q.map{c=>val v=x; x=next(x)(c); v} }
	def parse(l:String)={ val f=l.split("@",-1); val z=f(1).split(",").map(_.toInt); new Sol(z.length,java.util.Arrays.copyOf(walk(f(0).toInt,z),M),java.util.Arrays.copyOf(z,M),f(2).split(";").filter(_.nonEmpty).map{u=>val v=u.split(",").map(_.toInt); new Sub(v(0),v(1),v(2),walk(v(3),v.drop(4)),v.drop(4))}) }
	/** leaves out any substitution which runs past a call */
	def tidy(s:Sol)=new Sol(s.n,s.h,s.z,s.subs.filter(u=>(u.s until u.e-1).forall(i=>s.z(i)%3==0)&&u.q.init.forall(_%3==0)&&u.call==s.z(u.e-1)%3&&u.x.length<=K))
	def tokens(s:String)="[A-Z][-']?".r.findAllIn(s.replaceAll("[\\[\\] {}]","")).toArray
	def q(s:String)=names.indexOf(s.substring(0,1))*3+(if(s.length==1) 0 else calls.indexOf(s.substring(1)))
	/** reads three parts, takes one of them as the block, and finds the substitutions the others need, at most one in any stretch */
	def read(tx:String,b:Int,rnd:SplittableRandom,most:Int,gap:Int):Sol={ val ps=tx.split("\\|").map(_.trim).filter(_.nonEmpty).map(p=>tokens(p).map(q)); var x=rounds; for(p<-ps.head) x=next(x)(p); val en=x/7; val g=(0 until 120).find(g=>mulP(mulP(g)(en))(inv(g))==pe).get; x=g*7
		val hs=ps.zipWithIndex.map{case(p,j)=>p.map{q=>val v=back(j)(x); x=next(x)(q); v}}; val h=hs(b); val z=ps(b); val n=h.length; val end=at(1)(h(0)); def hd(j:Int,i:Int)=if(i<hs(j).length) hs(j)(i) else end; var out=List[Sub]()
		for(j<-0 until 3 if j!=b){ val zj=ps(j); var i=0; var k=0; while(i<n||k<zj.length){ if(i<n&&k<zj.length&&z(i)==zj(k)&&h(i)==hs(j)(k)){ i+=1; k+=1 } else { val f=(for(d<-2 to 40;a<-1 until d;c=d-a if i+a<=n&&k+c<=zj.length&&hd(b,i+a)==hd(j,k+c)&&((i+a==n)==(k+c==zj.length))&&(i+a==n||z(i+a)==zj(k+c))) yield (a,c)).head; out::=new Sub(j,i,f._1,hs(j).slice(k,k+f._2).map(at(j)(_)),zj.slice(k,k+f._2)); i+=f._1; k+=f._2 } } }
		var s=out.sortBy(_.s); def join(a:Sub,c:Sub)=new Sub(a.p,a.s,c.e-a.s,a.x++h.slice(a.e,c.s).map(at(a.p)(_))++c.x,a.q++z.slice(a.e,c.s)++c.q)
		def next2(only:Int)=s.zip(s.drop(1)).filter{case(a,c)=>a.p==c.p&&c.s-a.e<=only&&c.s>=a.e&&a.x.length+c.x.length+c.s-a.e<=K+2}
		var bad=s.zip(s.drop(1)).find{case(a,c)=>c.s<a.e}; while(bad.nonEmpty){ val d=if(rnd.nextBoolean()) bad.get._1 else bad.get._2; s=s.filter(_ ne d); bad=s.zip(s.drop(1)).find{case(a,c)=>c.s<a.e} }
		while(s.length>most){ val c=next2(gap); if(c.nonEmpty&&rnd.nextInt(4)>0){ val (a,d)=c.minBy(x=>x._2.s-x._1.e); s=s.flatMap(w=>if(w eq a) List(join(a,d)) else if(w eq d) Nil else List(w)) } else { val d=List.fill(2)(s(rnd.nextInt(s.length))).minBy(_.l); s=s.filter(_ ne d) } }
		new Sol(n,java.util.Arrays.copyOf(h,M),java.util.Arrays.copyOf(z,M),s.toArray) }
}
