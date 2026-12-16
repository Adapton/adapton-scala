import adapton.Engine

object Benchmark:
  type Block = Vector[Int]
  type Edits = Vector[(Int,Block)]

  def merge(a: Block, b: Block, cap: Int): Block =
    var i = 0
    var j = 0
    val out = Vector.newBuilder[Int]
    while i+j < cap && (i<a.size || j<b.size) do
      if j==b.size || (i<a.size && a(i)<=b(j)) then
        out += a(i)
        i += 1
      else
        out += b(j)
        j += 1
    out.result()

  def run(xs: Vector[Block], edits: Edits, cap: Int): Vector[Block] =
    val g = Engine()
    val cells = xs.zipWithIndex.map((x,i) => g.cell("x"+i,x))
    def build(i: Int,l: Int,r: Int): g.Thunk[Block] =
      if l+1==r then g.thunk("t"+i,cells(l))(g.get(cells(l)).sorted)
      else
        val mid = (l+r)/2
        val a = build(i*2,l,mid)
        val b = build(i*2+1,mid,r)
        g.thunk("t"+i,(a,b,cap))(merge(g.force(a),g.force(b),cap))
    val root = build(1,0,xs.size)
    val first = g.force(root)
    first +: edits.map { (i,x) =>
      g.put(cells(i),x)
      g.force(root)
    }

  def plain(xs: Vector[Block], edits: Edits): Vector[Block] =
    edits.scanLeft(xs)((a,e) => a.updated(e._1,e._2)).map(_.flatten.sorted)

  def main(args: Array[String]): Unit =
    for line <- scala.io.Source.stdin.getLines() do
      val Array(n,s,m,rot) = line.split(" ").map(_.toInt)
      var seed = s.toLong
      val xs = Vector.fill(n/256)(Vector.fill(256) {
        seed = seed*48271%2147483647
        seed.toInt
      })
      val edits = Vector.tabulate(m) { i =>
        val p = (11+37*i)%xs.size
        (p,xs(p).updated(0,-i-1))
      }
      val caps = Vector(0,256,n/10,n)
      val rows = new Array[Vector[Block]](4)
      val times = new Array[Long](4)
      for i <- 0 until 4 do
        val j = (i+rot)%4
        val start = System.nanoTime()
        rows(j) = if j==0 then plain(xs,edits) else run(xs,edits,caps(j))
        times(j) = System.nanoTime()-start
      for j <- 1 until 4 do require(rows(j)==rows(0).map(_.take(caps(j))))
      println(times.mkString(" "))
