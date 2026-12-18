package adapton

import java.lang.Long.rotateLeft
import java.nio.file.{Files, Path}
import ujson.{Arr,Value}

object Driver:
  // Fixed-key SipHash-1-3. Each 16-bit lane contributes one level.
  def hash(s: String): Long =
    var a = 0x736f6d6570736575L
    var b = 0x646f72616e646f6dL
    var c = 0x6c7967656e657261L
    var d = 0x7465646279746573L
    def mix(): Unit =
      a += b
      b = rotateLeft(b,13) ^ a
      a = rotateLeft(a,32)
      c += d
      d = rotateLeft(d,16) ^ c
      a += d
      d = rotateLeft(d,21) ^ a
      c += b
      b = rotateLeft(b,17) ^ c
      c = rotateLeft(c,32)
    val raw = s.getBytes("UTF-8")
    val padded = raw ++ Array.fill[Byte](7-raw.length%8)(0) :+ raw.length.toByte
    for bytes <- padded.grouped(8) do
      val m = java.nio.ByteBuffer.wrap(bytes).order(java.nio.ByteOrder.LITTLE_ENDIAN).getLong
      d ^= m
      mix()
      a ^= m
    c ^= 255L
    for _ <- 1 to 3 do mix()
    a ^ b ^ c ^ d
  def level(s: String): Int =
    val h = hash(s)
    (0 until 4).map { i =>
      val lane = ((h >>> (16*i)).toInt & 65535) | 65536
      Integer.numberOfTrailingZeros(lane) << (6*i)
    }.sum
  def emit(xs: Vector[Int]): Unit = println("OUT " + ujson.write(Arr.from(xs)))

  def main(args: Array[String]): Unit =
    if args.isEmpty then checks()
    else if args.head == "--portable" then args.tail.foreach(d => Portable.run(Path.of(d)))
    else
      val ex = ujson.read(args(0))
      val g = Engine(true)
      if ex("kind").str == "typecheck" then typecheck(g,ex)
      else Trees(g,ex).run()
      Files.writeString(Path.of(args(1)),g.history)

  def checks(): Unit =
    locally {
      val g = Engine()
      val x = g.cell("x",0)
      val y = g.cell("y",0)
      val sum = g.thunk("sum",(x,y))(g.get(x) + g.get(y))
      val root = g.thunk("root",sum)(g.force(sum))
      require(g.force(root) == 0)
      for i <- 1 to 100 do
        g.put(x,i % 2)
        require(g.force(root) == i % 2)
        require(g.readerCount == 3)
      g.put(y,7)
      require(g.force(root) == 7)
    }
    for logging <- List(false,true) do
      val g = Engine(logging)
      val x = g.cell("x",(2,"a"))
      var runs = 0
      val parity = g.thunk("parity",x)(g.getAt(x,"first")(_._1) % 2)
      val view = g.thunk("view",parity) {
        runs += 1
        g.force(parity)
      }
      assert(runs == 0 && g.force(view) == 0)
      g.put(x,(2,"b"))
      assert(g.force(view) == 0 && g.counts(4) == 0)
      g.put(x,(4,"b"))
      assert(g.force(view) == 0 && runs == 1 && g.counts(4) == 1)
      g.put(x,(5,"b"))
      assert(g.force(view) == 1 && runs == 2 && g.counts(4) == 3)
      val numeric = g.cell[AnyVal]("numeric",1)
      val child = g.thunk("number",numeric)(g.get(numeric))
      val isLong = g.thunk("type",child)(g.force(child).isInstanceOf[Long])
      assert(!g.force(isLong))
      g.put(numeric,1L)
      assert(g.force(isLong))
      assert(g.memo("numericKey",1)("int") == "int")
      assert(g.memo("numericKey",1L)("long") == "long")
      assert(scala.util.Try(g.memo("bad",0){ g.cell("a",1); g.cell("a",2) }).isFailure)

  def typecheck(g: Engine, ex: Value): Unit =
    import g.*
    require(ex("shape").str == "small")
    val n = ex("n").num.toInt
    val depth = 32 - Integer.numberOfLeadingZeros(n-1)
    type C = Cell[Context]
    sealed trait Context
    case class Branch(l: C,r: C) extends Context
    case class Bucket(entries: Map[String,Int]) extends Context
    def empty(path: String): C =
      val value = if path.length > depth then Bucket(Map.empty)
        else
          val right = empty(path+"1")
          Branch(empty(path+"0"),right)
      cell(s"ctx($path)",value)
    def insert(c: C,x: String,ty: Int,path: String = "/"): C =
      val next = get(c) match
        case Bucket(m) => Bucket(m.updated(x,ty))
        case Branch(l,r) =>
          if ((hash(x) >>> (path.length-1)) & 1) == 1 then Branch(l,insert(r,x,ty,path+"1"))
          else Branch(insert(l,x,ty,path+"0"),r)
      cell(s"ctx-$x($path)",next)
    def find(root: C,x: String): Int =
      val bucket = (0 until depth).foldLeft(root) { (c,i) =>
        val right = ((hash(x) >>> i) & 1) == 1
        getAt(c,if right then "right" else "left") { ctx =>
          val b = ctx.asInstanceOf[Branch]
          if right then b.r else b.l
        }
      }
      getAt(bucket,"key "+x)(_.asInstanceOf[Bucket].entries.getOrElse(x,3))
    def dest(x: String) = Cell[C](s"defs(def-$x-value)")
    def errors(x: String) = Cell[Int](s"errors($x)")
    val init = cell("defs(init)",empty("/"))
    case class Step(i: Int, expr: String):
      val x = (if i%2 == 0 then "a" else "b") + (i/2)
      val symbol = "def-"+x
    val steps = Array.tabulate(2*n)(i => Step(i,"orig"))
    val starts = steps.indices.filter(i => i==0 || level(steps(i).symbol) >= ex("k").num*262144)
    def make(a: Int): (String,Thunk[Unit]) =
      val chunk = steps.slice(a,starts.find(_ > a).getOrElse(steps.length)).toVector
      val s = chunk.head.symbol
      val t = thunk(s"defs($s-step)",chunk) {
        for step <- chunk do
          val Step(i,expr) = step
          val x = step.x
          val prev = get(if i==0 then init else dest(steps(i-1).x))
          val (ty,errs) = memo("check-"+x,(prev,step)) {
            if i%2==0 then (if expr=="new" then 1 else 0,0)
            else
              val operands = List("a"+(i/2)) ++ Option.when(i>1)("b"+(i/2-1))
              (0,operands.count(y => find(prev,y)!=0))
          }
          put(errors(x),errs)
          put(dest(x),insert(prev,x,ty))
      }
      (s,t)
    def tree(items: Vector[(String,Thunk[Unit])]): Option[Thunk[Unit]] =
      Option.when(items.nonEmpty) {
        val i = items.indices.maxBy(j => level(items(j)._1))
        val (s,t) = items(i)
        val left = tree(items.take(i))
        val right = tree(items.drop(i+1))
        thunk(s"defs($s-node)",(left,t,right)) {
          left.foreach(force(_))
          force(t)
          right.foreach(force(_))
        }
      }
    val root = tree(starts.map(make).toVector).get
    def observe(): Unit =
      force(root)
      val last = dest(steps.last.x)
      get(last)
      val ctx = get(last)
      emit(steps.toVector.map(s => 100*find(ctx,s.x)+get(errors(s.x))))
    observe()
    for edit <- ex("edits").arr do
      val i = edit(0).num.toInt*2
      steps(i) = Step(i,edit(1).str)
      make(starts.filter(_<=i).last)
      observe()
