import net.snowtiger.spliced.atw.anneal._
import java.util.SplittableRandom
object Check6 { def main(a: Array[String]): Unit = {
  val tb = Check5.load(a(0)); val secs = a(1).toInt; val t0 = System.currentTimeMillis; var n = 0L
  println("CHK loaded "+tb.size)
  new ClashAnnealer(tb, MusicWeights(0.1,1,1), 16, 0.1, new SplittableRandom(1)).anneal(350000000L, 0.95, 0.3, ()=> { n+= 1; System.currentTimeMillis-t0>secs*1000L })(_=> ())
  println("CHK new moves a second %.2fM".format(n*16384/1000.0/(System.currentTimeMillis-t0))) } }
object Check7 { def main(a: Array[String]): Unit = {
  val tb = Check5.load(a(0)); val w = MusicWeights(0.1,1,1); println("CHK loaded "+tb.size)
  val s = new Atw23Search(tb, w, a(1).toInt, a(4).toLong); s.anneal(a(2).toInt, a(3).toLong*1000000); println("CHK improving"); s.improve(a(5).toInt)
  for (b <- s.best) println("CHK best "+b._1); if (s.best.nonEmpty) println(tb.composition(s.best.head._2)) } }
