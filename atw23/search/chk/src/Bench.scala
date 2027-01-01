import java.util.SplittableRandom
/** Times the counting loop alone over three layouts of the marks. */
object Bench { def main(a: Array[String]): Unit = {
  val tb = Check5.load("mb"); val n = tb.nMethods
  val per = tb.options.map(_.map(_.marks)).toArray
  val flat = per.map(ms=> ms.flatten)
  val owners = new Array[Int](tb.nMarks); val r0 = new SplittableRandom(3)
  for (i <- 0 until n; m <- per(i)(r0.nextInt(per(i).length))) owners(m)^= 1<<i
  def loop(secs: Int, name: String)(f: (Int,Int,Int)=>Int) = { val r = new SplittableRandom(5); val t0 = System.nanoTime; var c = 0L; var x = 0L
    while (System.nanoTime-t0<secs*1000000000L) { var k = 0; while (k<10000) { val i = r.nextInt(n); x+= f(i, r.nextInt(per(i).length), 6); k+= 1 }; c+= k }
    println("CHK "+name+" %.2fM/s ".format(c*1000.0/(System.nanoTime-t0))+x%7) }
  val P: (Int,Int,Int)=>Int = (i, o, lim)=> { val ms = per(i)(o); val others = ~(1<<i); var c = 0; var k = 0
    while (k<232 && c<=lim) { c+= Integer.bitCount(owners(ms(k))&others)+Integer.bitCount(owners(ms(k+1))&others)+Integer.bitCount(owners(ms(k+2))&others)+Integer.bitCount(owners(ms(k+3))&others); k+= 4 }; c }
  val F: (Int,Int,Int)=>Int = (i, o, lim)=> { val ms = flat(i); val others = ~(1<<i); var c = 0; var k = o*232; val e = k+232
    while (k<e && c<=lim) { c+= Integer.bitCount(owners(ms(k))&others)+Integer.bitCount(owners(ms(k+1))&others)+Integer.bitCount(owners(ms(k+2))&others)+Integer.bitCount(owners(ms(k+3))&others); k+= 4 }; c }
  for (_ <- 1 to 3) { loop(4,"separate arrays")(P); loop(4,"one flat array")(F) } } }
