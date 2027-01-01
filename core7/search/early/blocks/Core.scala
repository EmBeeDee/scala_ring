import T._
import Sect.at
import R.{NR,workR}
import java.util.SplittableRandom

/** Searches true blocks rung alike in all three parts, and tries every way of filling in the work each leaves out with a few substitutions, each in one part and between one call and the next. A block which repeats a row can never be mended this way, because the row repeats once for each part and changing one part of each course leaves one of the three */
object Core {
	val M=76; val KB=10; val nb=Trio.nb; val WD=(NR+63)/64
	/** leads which cannot both be rung, a lead and itself among them */
	val cf:Array[Array[Long]]=Array.tabulate(NR){r=>val w=new Array[Long](WD); w(r>>6)|=1L<<(r&63); for(x<-nb(r)) w(x>>6)|=1L<<(x&63); w}
	def clash(a:Int,b:Int)=(cf(a)(b>>6)>>>(b&63)&1)!=0
	def turned(r:Int,p:Int)=at(p)(r/NM)*NM+r%NM
	val turnedBy:Array[Array[Int]]=Array.tabulate(3,NR)((p,r)=>turned(r,p))
	/** rotation of lead heads by any number of sevenths of a course, for reaching a lead head in the same course */
	def orbit(x:Int,q:Int)=orb(x)*NM+q/3
	/** bells 5 to 7: the 8 always courses the 7, so it lacks work only where the 7 does */
	val fixedBell:Array[Boolean]=Array.tabulate(343)(i=>{ val b=(i/7)%7+2; b>=5&&b<8 })

	/** One way of ringing section sec differently in part 1: leads x from lead head to lead head by q, the missing work it supplies, and the sections of the block (part*20+section) it is false against, which must also be changed */
	class Fill(val sec:Int,val x:Array[Int],val q:Array[Int],val gain:Long,val needs:Long)

	/** Tries every set of at most k substitutions of up to longest leads */
	class Filler(k:Int,longest:Int,needMost:Int,cap:Int,BW:Int=40){
		val C=new Array[Int](NR); val pos=new Array[Int](NR); val A=new Array[Int](343); val lead=new Array[Int](3*M); val bit=new Array[Int](343)
		val sFrom=new Array[Int](24); val sTo=new Array[Int](24); var nSec=0; var missing=0; var full=0L; var n=0; var h:Array[Int]=null; var z:Array[Int]=null
		val fills=new Array[Fill](cap); var nf=0; val top=new Array[Int](24); var left=0; var nodes=0L; var over=0L
		val px=new Array[Int](longest+1); val pq=new Array[Int](longest+1); val pr=new Array[Int](longest+1)
		private def dfs(sec:Int,j:Int,x:Int,y:Int,c:Int,gain:Long,needs:Long,same:Boolean):Unit={ val l=sTo(sec)-sFrom(sec); var m=0
			while(m<NM){ val r=x*NM+m; val own=if(mark(r)==stamp) known(r) else { val w=if(C(r)==0&&pos(r)<0) 0L else if(needMost==0) -1L else needsOf(sec,r,0L); mark(r)=stamp; known(r)=w; w }; val nd=if(own<0) -1L else if((own& ~needs)==0) needs else joined(needs|own)
				if(nd>=0){ var ok=true; var i=0; while(ok&&i<j){ if(clash(pr(i),r)) ok=false; i+=1 }
					if(ok){ val u=workR(r); var g=gain; i=0; while(i<7){ val b=bit(u(i)); if(b>=0) g|=1L<<b; i+=1 }; px(j)=x; pr(j)=r; val s2=same&&j<l&&m==z(sFrom(sec)+j)/3
						pq(j)=m*3+c; if(next(x)(m*3+c)==y&& !(s2&&j+1==l)&&nf<cap){ fills(nf)=new Fill(sec,px.take(j+1),pq.take(j+1),g,nd); nf+=1; val b=java.lang.Long.bitCount(g); if(b>top(sec)) top(sec)=b }
						if(j+1<longest){ val v=next(x)(m*3); pq(j)=m*3; if(v>=0) dfs(sec,j+1,v,y,c,g,nd,s2) } } }
				m+=1 } }
		private def needsOf(sec:Int,r:Int,needs:Long):Long={ var w=needs; if(pos(r)>=0) w=add(sec,w,pos(r)); val b=nb(r); var i=0; var left=C(r); while(left>0&&w>=0&&i<b.length){ if(pos(b(i))>=0){ w=add(sec,w,pos(b(i))); left-=1 }; i+=1 }; w }
		private def add(sec:Int,w:Long,p:Int):Long={ val s=p%20; val o=w|1L<<p; if(s==sec||java.lang.Long.bitCount(o)>needMost||java.lang.Long.bitCount(o&(1L<<s|1L<<(s+20)|1L<<(s+40)))>1) -1L else o }
		val mark=new Array[Int](NR); val known=new Array[Long](NR); var stamp=0
		private def joined(o:Long)={ val x=o&0xfffffL; val y=o>>>20&0xfffffL; val z=o>>>40&0xfffffL; if(java.lang.Long.bitCount(o)>needMost||(x&y)!=0||(y&z)!=0||(x&z)!=0) -1L else o }
		private def tally(r:Int,d:Int)={ val b=nb(r); var i=0; while(i<b.length){ C(b(i))+=d; i+=1 } }
		/** sets out a true block which starts just after a call */
		def load(n0:Int,h0:Array[Int],z0:Array[Int]):Unit={ n=n0; h=h0; z=z0; java.util.Arrays.fill(C,0); java.util.Arrays.fill(pos,-1); java.util.Arrays.fill(A,0); java.util.Arrays.fill(bit,-1); nf=0; nSec=0; java.util.Arrays.fill(top,0)
			var i=0; var s=0; while(i<n){ if(z(i)%3>0){ sFrom(nSec)=s; sTo(nSec)=i+1; nSec+=1; s=i+1 }; i+=1 }
			var sec=0; while(sec<nSec){ i=sFrom(sec); while(i<sTo(sec)){ var p=0; while(p<3){ val r=turnedBy(p)(h(i)*NM+z(i)/3); lead(p*M+i)=r; pos(r)=p*20+sec; tally(r,1); val u=workR(r); var j=0; while(j<7){ A(u(j))+=1; j+=1 }; p+=1 }; i+=1 }; sec+=1 }
			missing=0; i=0; while(i<343){ if(A(i)==0&&fixedBell(i)){ if(missing<63) bit(i)=missing; missing+=1 }; i+=1 }; full=if(missing>=63) -1L else (1L<<missing)-1 }
		def list():Unit={ var sec=0; while(sec<nSec){ var i=sFrom(sec); while(i<sTo(sec)){ val r=lead(i); tally(r,-1); pos(r)= -1; i+=1 }
			stamp+=1; val e=sTo(sec); dfs(sec,0,h(sFrom(sec)),if(e<n) h(e) else at(1)(h(0)),z(e-1)%3,0L,0L,true)
			i=sFrom(sec); while(i<sTo(sec)){ val r=lead(i); tally(r,1); pos(r)=sec; i+=1 }; sec+=1 }; if(nf==cap) over+=1 }
		/** the most missing work that k substitutions could supply between them, if they never overlapped */
		def bound(k:Int)={ val t=top.take(nSec).sorted; t.takeRight(k).sum }
		/** how much work is still missing after choosing the best substitution k times over, whether or not they are true to each other */
		def greedy():Int={ var w=full; var used=0L; var j=0; while(j<k&&w!=0){ var b= -1; var g=0; var i=0; while(i<nf){ val f=fills(i); if((used>>>f.sec&1)==0){ val c=java.lang.Long.bitCount(f.gain&w); if(c>g){ g=c; b=i } }; i+=1 }; if(b<0) j=k else { w&= ~fills(b).gain; used|=1L<<fills(b).sec; j+=1 } }; java.lang.Long.bitCount(w) }
		val pick=new Array[Fill](k); val part=new Array[Int](k); var found:List[Array[(Fill,Int)]]=Nil; var least=99; var most1=0; val supply=new Array[Int](64); var budget=0L
		private def trueTo(f:Fill,p:Int,j:Int)={ var ok=true; var a=0; while(ok&&a<j){ val g=pick(a); val tp=turnedBy(p); val tg=turnedBy(part(a)); var i=0; while(ok&&i<f.x.length){ val r=tp(f.x(i)*NM+f.q(i)/3); var b=0; while(ok&&b<g.x.length){ if(clash(r,tg(g.x(b)*NM+g.q(b)/3))) ok=false; b+=1 }; i+=1 }; a+=1 }; ok }
		private def shift(w:Long,p:Int):Long=if(w==0||p==0) w else { var o=0L; var v=w; while(v!=0){ val b=java.lang.Long.numberOfTrailingZeros(v); v&=v-1; o|=1L<<((b/20+p)%3*20+b%20) }; o }
		private def allWork(j:Int)={ var a=0; while(a<j){ val f=pick(a); val p=part(a); var i=sFrom(f.sec); while(i<sTo(f.sec)){ val u=workR(lead(p*M+i)); var b=0; while(b<7){ A(u(b))-=1; b+=1 }; i+=1 }; i=0; while(i<f.x.length){ val u=workR(turnedBy(p)(f.x(i)*NM+f.q(i)/3)); var b=0; while(b<7){ A(u(b))+=1; b+=1 }; i+=1 }; a+=1 }
			var lost=0; a=0; while(a<343){ if(A(a)==0&&(a/7)%7<6) lost+=1; a+=1 }
			a=0; while(a<j){ val f=pick(a); val p=part(a); var i=sFrom(f.sec); while(i<sTo(f.sec)){ val u=workR(lead(p*M+i)); var b=0; while(b<7){ A(u(b))+=1; b+=1 }; i+=1 }; i=0; while(i<f.x.length){ val u=workR(turnedBy(p)(f.x(i)*NM+f.q(i)/3)); var b=0; while(b<7){ A(u(b))-=1; b+=1 }; i+=1 }; a+=1 }; lost }
		/** want: work still to supply; have: sections changed, by part; need: sections which must be changed */
		private def go(j:Int,want:Long,have:Long,need:Long):Unit={ nodes+=1; val open=need& ~have
			if(want==0&&open==0){ if(j>0){ val lost=allWork(j); if(lost<least) least=lost; if(lost==0) found::=Array.tabulate(j)(i=>(pick(i),part(i))) } }
			if(j<k&&nodes<budget&&java.lang.Long.bitCount(want)<=(k-j)*most1&&java.lang.Long.bitCount(open)<=k-j&&(k-j<2||java.lang.Long.bitCount(want)<=reach(k-j,want,have,j))){
				var b= -1; var sec= -1; if(open!=0) sec=java.lang.Long.numberOfTrailingZeros(open) else if(want!=0){ var i=0; while(i<missing){ if((want>>>i&1)!=0&&(b<0||supply(i)<supply(b))) b=i; i+=1 } }
				if(open!=0||want!=0){ var i=0; while(i<nf){ val f=fills(i); if((if(sec>=0) f.sec==sec%20 else (f.gain>>>b&1)!=0)&&(have&(1L<<f.sec|1L<<(f.sec+20)|1L<<(f.sec+40)))==0&&java.lang.Long.bitCount(want& ~f.gain)<=(k-j-1)*most1){ var p=if(sec>=0) sec/20 else 0; val p1=if(sec>=0) p else if(j==0) 0 else 2; while(p<=p1){ val nd=need|shift(f.needs,p); val hv=have|1L<<(p*20+f.sec); if(consistent(nd|hv)&&trueTo(f,p,j)){ pick(j)=f; part(j)=p; go(j+1,want& ~f.gain,hv,nd) }; p+=1 } }; i+=1 } } } }
		val peak=Array.ofDim[Int](k+1,24)
		/** the most of the wanted work that j more sections could supply */
		private def reach(m:Int,want:Long,have:Long,j:Int)={ val t=peak(j); java.util.Arrays.fill(t,0); val hv=(have|have>>>20|have>>>40)&0xfffffL; var i=0; while(i<nf){ val f=fills(i); if((hv>>>f.sec&1)==0){ val c=java.lang.Long.bitCount(f.gain&want); if(c>t(f.sec)) t(f.sec)=c }; i+=1 }
			var g=0; i=0; while(i<m){ var b=0; var q=1; while(q<nSec){ if(t(q)>t(b)) b=q; q+=1 }; g+=t(b); t(b)=0; i+=1 }; g }
		val bWant=Array.ofDim[Long](2,BW); val bHave=Array.ofDim[Long](2,BW); val bNeed=Array.ofDim[Long](2,BW); val bPick=Array.ofDim[Int](2,BW,k); val bScore=Array.ofDim[Int](2,BW); val bn=new Array[Int](2)
		/** the least work that k substitutions true to each other are found to leave out, keeping the best BW sets at each step; the sets which leave nothing out are in found */
		def beam(rnd:SplittableRandom):Int={ found=Nil; if(missing>=63) return 99; var a=0; bn(0)=1; bWant(0)(0)=full; bHave(0)(0)=0; bNeed(0)(0)=0; var j=0
			while(j<k){ val b=1-a; bn(b)=0; var worst=999; var x=0
				while(x<bn(a)){ val want=bWant(a)(x); val have=bHave(a)(x); val need=bNeed(a)(x); val hv=(have|have>>>20|have>>>40)&0xfffffL; var y=0; while(y<j){ val c=bPick(a)(x)(y); pick(y)=fills(c/3); part(y)=c%3; y+=1 }
					var i=0; while(i<nf){ val f=fills(i); if((hv>>>f.sec&1)==0){ val w=want& ~f.gain; val left=java.lang.Long.bitCount(w); if(left<worst){ var p=0; val pm=if(j==0) 1 else 3; while(p<pm){ val nh=have|1L<<(p*20+f.sec); val nn=need|shift(f.needs,p); val open=java.lang.Long.bitCount(nn& ~nh); val sc=left+open*2
						if(sc<worst&&open<=k-j-1&&consistent(nh|nn)&&trueTo(f,p,j)){ var at=if(bn(b)<BW) bn(b) else { var m=0; var q=1; while(q<BW){ if(bScore(b)(q)>bScore(b)(m)) m=q; q+=1 }; m }; var dup=false; var q=0; while(!dup&&q<bn(b)){ dup=bWant(b)(q)==w&&bHave(b)(q)==nh&&bNeed(b)(q)==nn; q+=1 }
							if(!dup){ if(bn(b)<BW) bn(b)+=1; bWant(b)(at)=w; bHave(b)(at)=nh; bNeed(b)(at)=nn; bScore(b)(at)=sc; System.arraycopy(bPick(a)(x),0,bPick(b)(at),0,j); bPick(b)(at)(j)=i*3+p; if(bn(b)==BW){ worst=0; q=0; while(q<BW){ if(bScore(b)(q)>worst) worst=bScore(b)(q); q+=1 } } } }; p+=1 } } }; i+=1 }
					x+=1 }
				a=b; j+=1 }
			var best=99; var x=0; while(x<bn(a)){ if(bScore(a)(x)<best+1){ var y=0; while(y<k){ val c=bPick(a)(x)(y); pick(y)=fills(c/3); part(y)=c%3; y+=1 }; val l=allWork(k); if(l==0) found::=Array.tabulate(k)(i=>(pick(i),part(i))); if(l<best) best=l }; x+=1 }; best }
		private def consistent(w:Long)={ val a=w&0xfffffL; val b=w>>>20&0xfffffL; val c=w>>>40&0xfffffL; (a&b)==0&&(b&c)==0&&(a&c)==0 }
		def solve(limit:Long)={ found=Nil; least=99; nodes=0; budget=limit; most1=0; var i=0; while(i<nSec){ if(top(i)>most1) most1=top(i); i+=1 }; if(missing<63&&bound(k)>=missing){ java.util.Arrays.fill(supply,0); i=0; while(i<nf){ var g=fills(i).gain; while(g!=0){ supply(java.lang.Long.numberOfTrailingZeros(g))+=1; g&=g-1 }; i+=1 }; go(0,full,0,0) }; found }
		def solution(s:Array[(Fill,Int)])=new Sect.Sol(n,java.util.Arrays.copyOf(h,Sect.M),java.util.Arrays.copyOf(z,Sect.M),s.map{case(f,p)=>new Sect.Sub(p,sFrom(f.sec),sTo(f.sec)-sFrom(f.sec),f.x.map(at(p)(_)),f.q)})
	}

	/** Anneals the block alone */
	class Chain(seed:Long,lo:Int,hi:Int,wP:Double,wR:Double,wCall:Double){ val rnd=new SplittableRandom(seed); var t=0.3
		var n=0; var h=new Array[Int](M); var z=new Array[Int](M); val F=new Array[Int](NL); val A=new Array[Int](NA); var pairs=0; var lack=0.0; var lost=0; var ncall=0; var e=0.0
		val wa=Array.tabulate(NA)(i=>if(i%35>=28) wR else if(i%35>=21) 0.0 else 1.0)
		def on(o:Int)={ pairs+=F(o); val b=nbr(o); var i=0; while(i<b.length){ F(b(i))+=1; i+=1 }; val u=atw(o); i=0; while(i<7){ if(A(u(i))==0){ lack-=wa(u(i)); lost-=1 }; A(u(i))+=1; i+=1 } }
		def off(o:Int)={ val b=nbr(o); var i=0; while(i<b.length){ F(b(i))-=1; i+=1 }; pairs-=F(o); val u=atw(o); i=0; while(i<7){ A(u(i))-=1; if(A(u(i))==0){ lack+=wa(u(i)); lost+=1 }; i+=1 } }
		def rebuild()={ java.util.Arrays.fill(F,0); java.util.Arrays.fill(A,0); pairs=0; lack=wa.sum; lost=NA; ncall=0; for(i<-0 until n){ on(orbit(h(i),z(i))); if(z(i)%3>0) ncall+=1 }; e=energy }
		def energy=wP*pairs+lack+(if(n<lo) (lo-n)*2.0 else if(n>hi) (n-hi)*2.0 else 0.0)+wCall*math.max(0,ncall-18)+(if(ncall>20||ncall==0) 100 else 0)
		def load(n0:Int,h0:Array[Int],z0:Array[Int])={ n=n0; System.arraycopy(h0,0,h,0,n); System.arraycopy(z0,0,z,0,n); rebuild() }
		def head(i:Int)=if(i<n) h(i) else at(1)(h(0)); val h2=new Array[Int](M); val z2=new Array[Int](M)
		def turn(r:Int)=if(r>0&&r<n){ var i=0; while(i<n){ val j=if(i+r<n) i+r else i+r-n; h2(i)=if(i+r<n) h(j) else at(1)(h(j)); z2(i)=z(j); i+=1 }; System.arraycopy(h2,0,h,0,n); System.arraycopy(z2,0,z,0,n) }
		val wt=new Array[Double](NM*3); var sum=0.0; val nx=new Array[Int](KB+1); val nq=new Array[Int](KB+1); val cw=Sect.cw
		def weigh(x:Int,left:Int,y:Int)={ sum=0; val g=next(x); val o=orb(x)*NM; var m=0; while(m<NM){ val u=atw(o+m); var v= -wP*F(o+m); var i=0; while(i<7){ if(A(u(i))==0) v+=wa(u(i)); i+=1 }; v=math.exp(v/t); var c=0; while(c<3){ val a=g(m*3+c); val w=if(a<0) 0.0 else v*cw(c)*Sect.ways(left-1,a,y); wt(m*3+c)=w; sum+=w; c+=1 }; m+=1 } }
		def move():Boolean={ val i=rnd.nextInt(n); val k=1+rnd.nextInt(KB-2); if(i+k>n) return false; val k2=k+(rnd.nextInt(8) match { case 0=> -1; case 1=>1; case 2=> -2; case 3=>2; case _=>0 }); if(k2<1||k2>KB||n-k+k2>=M-1) return false
			val x0=h(i); val y=head(i+k); if(Sect.ways(k2,x0,y)<=0) return false; val c0=ncall; var j=0; while(j<k){ off(orbit(h(i+j),z(i+j))); if(z(i+j)%3>0) ncall-=1; j+=1 }
			var lr=0.0; j=0; while(j<k){ weigh(h(i+j),k-j,y); lr+=math.log(wt(z(i+j))/sum); on(orbit(h(i+j),z(i+j))); j+=1 }; j=0; while(j<k){ off(orbit(h(i+j),z(i+j))); j+=1 }
			var x=x0; j=0; while(j<k2){ weigh(x,k2-j,y); var u=rnd.nextDouble()*sum; var c= -1; var q=0; while(q<NM*3&&u>=0){ if(wt(q)>0){ c=q; u-=wt(q) }; q+=1 }; lr-=math.log(wt(c)/sum); nx(j)=x; nq(j)=c; on(orbit(x,c)); if(c%3>0) ncall+=1; x=next(x)(c); j+=1 }
			val n0=n; n=n0-k+k2; val ne=energy; val d=(e-ne)/t+lr; if(d>=0||rnd.nextDouble()<math.exp(d)){ if(k!=k2){ System.arraycopy(h,i+k,h,i+k2,n0-i-k); System.arraycopy(z,i+k,z,i+k2,n0-i-k) }; System.arraycopy(nx,0,h,i,k2); System.arraycopy(nq,0,z,i,k2); e=ne; true }
			else { n=n0; ncall=c0; j=0; while(j<k2){ off(orbit(nx(j),nq(j))); j+=1 }; j=0; while(j<k){ on(orbit(h(i+j),z(i+j))); j+=1 }; false } }
		/** mixes the block up at a high temperature, then settles it back to a true one */
		def scramble(hot:Int,cool:Int,t0:Double,t1:Double)={ var i=0; while(i<hot+cool){ t=if(i<hot) t0 else t0*math.pow(t1/t0,(i-hot).toDouble/cool); if(i%64==0) turn(rnd.nextInt(n)); move(); i+=1 }; i=0; while(pairs>0&&i<20000){ move(); i+=1 }; t=t1 }
		/** starts the block just after a call, so that every section is in one piece */
		def square()={ var i=n-1; while(i>=0&&z(i)%3==0) i-=1; if(i>=0&&i<n-1) turn(i+1); i>=0 }
		def hash={ var v=1L; var i=0; while(i<n){ v+=mix(orbit(h(i),z(i))*3L+z(i)%3); i+=1 }; v }
		private def mix(a:Long)={ var x=(a+1)*0x9E3779B97F4A7C15L; x^=x>>>30; x*=0xBF58476D1CE4E5B9L; x^=x>>>27; x*=0x94D049BB133111EBL; x^x>>>31 }
	}
}
