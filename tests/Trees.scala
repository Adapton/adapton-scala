package adapton

import Driver.*

final class Trees(val g: Engine, ex: ujson.Value):
  import g.*
  type Items = Vector[(String,Int)]
  case class Link(s: String, xs: Items, next: Cell[Option[Link]])
  case class Chunk(s: String, xs: Items, next: Thunk[Option[Chunk]])
  type Stream = Option[Chunk]
  type T = Cell[Tree]
  sealed trait Tree
  case class Leaf(s: String,xs: Items) extends Tree
  case class Fork(s: String,l: T,r: T) extends Tree
  val n = ex("n").num.toInt
  val mode = ex("mode").str
  val sort = mode.startsWith("sort-")
  def boundary(s: String) = level(s) >= 262144*ex("k").num
  val counters = scala.collection.mutable.Map.empty[String,Int].withDefaultValue(0)
  def bump(s: String,v: Int): Unit =
    counters(s) += v
    poke(Cell[Int](s),counters(s))

  private val head = within("inputList") {
    var seed = ex("seed").num.toLong
    val data = Vector.tabulate(n) { i =>
      seed = ((seed*48271) & 0xffffffffL) % 0x7fffffff
      ((i+1).toString,(seed%(n*137)).toInt)
    }
    val tail = data.foldRight(Option.empty[Link]) { (e,rest) =>
      Some(Link(e._1,Vector(e),cell(e._1,rest)))
    }
    cell("inputHead",tail)
  }
  val nil = thunk[Stream]("(nilChunks)",())(None)
  type Cursor = Cell[Option[Link]]
  def chunk(x: Link): (T,Cursor) =
    var xs = x.xs
    var c = x.next
    var y = get(c)
    while y.exists(a => !boundary(a.s)) do
      xs ++= y.get.xs
      c = y.get.next
      y = get(c)
    (cell[Tree](x.s+"-leaf",Leaf(x.s,xs)),c)
  def build(c: Cursor,l: T,parent: Int,end: Cursor): (T,Cursor) =
    get(c) match
      case None => (l,end)
      case Some(x) if level(x.s)>parent => (l,c)
      case Some(x) =>
        val (leaf,rest) = chunk(x)
        val h = level(x.s)
        val (r,t) = memo(x.s+"-rec1",(rest,leaf,h,end))(build(rest,leaf,h,end))
        val f = cell[Tree](x.s+"-binary",Fork(x.s,l,r))
        memo(x.s+"-rec2",(t,f,parent,end))(build(t,f,parent,end))
  def input(): Option[T] = within("inputTree") {
    get(head).map { x =>
      val end = cell[Option[Link]]("(nilList)",None)
      val (l,c) = chunk(x)
      build(c,l,Int.MaxValue,end)._1
    }
  }

  def append(a: Stream,b: Stream): Stream = a match
    case None => b
    case Some(x) => Some(x.copy(next=thunk(x.s,(x,b))(append(force(x.next),b))))
  def advance(c: Chunk,i: Int): (Stream,Int) =
    if i+1<c.xs.size then (Some(c),i+1) else (force(c.next),0)
  def merge(left: Stream,i0: Int,right: Stream,j0: Int): Stream =
    var (a,i) = (left,i0)
    var (b,j) = (right,j0)
    var acc = Vector.empty[(String,Int)]
    while a.nonEmpty || b.nonEmpty do
      val take = b.isEmpty || a.exists(_.xs(i)._2 <= b.get.xs(j)._2)
      val e = if take then a.get.xs(i) else b.get.xs(j)
      if acc.nonEmpty && boundary(e._1) then
        bump("chunkMerged",acc.size)
        val key = (a,i,b,j)
        return Some(Chunk(acc.head._1,acc,thunk(e._1,key)(merge(key._1,key._2,key._3,key._4))))
      acc :+= e
      if take then
        val next = advance(a.get,i)
        a = next._1
        i = next._2
      else
        val next = advance(b.get,j)
        b = next._1
        j = next._2
    Option.when(acc.nonEmpty) {
      bump("chunkMerged",acc.size)
      Chunk(acc.head._1,acc,nil)
    }
  def reduce(t: T): Stream = get(t) match
    case Leaf(s,xs) if sort => memo(s"chunkSort($s)",xs) {
      bump("chunkElements",xs.size)
      bump("chunks",1)
      Some(Chunk(s,xs.sortBy(_._2),nil))
    }
    case Leaf(s,xs) => Some(Chunk(s,xs,nil))
    case f @ Fork(s,l,r) => memo(s,f) {
      val a = reduce(l)
      val b = reduce(r)
      if sort then within(s"cmerge($s)")(merge(a,0,b,0))
      else within(s"append($s)")(append(a,b))
    }
  def leaf(x: Chunk): T = cell[Tree](x.s+"-oelement",Leaf(x.s,x.xs))
  def grow(c: Stream,l: T,parent: Int): (T,Stream) = c match
    case Some(x) if level(x.s)<=parent =>
      val a = leaf(x)
      val h = level(x.s)
      val (r,rest) = memo(x.s+"-orec1",(x,a,h))(grow(force(x.next),a,h))
      val f = cell[Tree](x.s+"-obinary",Fork(x.s,l,r))
      memo(x.s+"-orec2",(rest,f,parent))(grow(rest,f,parent))
    case _ => (l,c)
  def values(t: T): Vector[Int] = peek(t) match
    case Leaf(_,xs) => xs.map(_._2)
    case Fork(_,l,r) => values(l) ++ values(r)

  def first(t: T): Items = get(t) match
    case Leaf(_,xs) => xs
    case Fork(_,l,_) => first(l)
  def join(l: T,r: T,tail: Items): T = (get(l),get(r)) match
    case (Leaf(s,xs),Leaf(_,_)) =>
      put(l,Leaf(s,xs++tail))
      l
    case (a: Fork,b) if b.isInstanceOf[Leaf] || level(a.s)>=level(b.asInstanceOf[Fork].s) =>
      put(l,a.copy(r=join(a.r,r,tail)))
      l
    case (_,b: Fork) =>
      put(r,b.copy(l=join(l,b.l,tail)))
      r
    case _ => sys.error("invalid join")
  def editTree(root: Cell[Option[T]],p: Int,v: Option[Int]): Unit =
    val target = (p+1).toString
    var path = List.empty[(T,Fork,Boolean)]
    def replace(t: Option[T]): Unit = path match
      case Nil => put(root,t)
      case (c,f,left)::_ => put(c,if left then f.copy(l=t.get) else f.copy(r=t.get))
    var t = get(root).get
    while true do
      get(t) match
        case Leaf(s,xs) =>
          v match
            case Some(y) => put(t,Leaf(s,xs.map(e => if e._1==target then (target,y) else e)))
            case None if s!=target => put(t,Leaf(s,xs.filterNot(_._1==target)))
            case None if xs.size>1 =>
              val name = xs(1)._1
              replace(Some(within("inputTree")(cell[Tree](name+"-leaf",Leaf(name,xs.tail)))))
            case None =>
              val next = path.headOption.map(_._2.r)
              path = path.drop(1)
              replace(next)
          return
        case Fork(s,l,r) if v.isEmpty && s==target =>
          replace(Some(join(l,r,first(r).tail)))
          return
        case f: Fork =>
          val left = p+1 < f.s.toInt
          path = (t,f,left) :: path
          t = if left then f.l else f.r

  def run(): Unit =
    val tree = thunk("InTree",head)(input())
    val root = timed("inputTree") {
      val t = force(tree)
      Option.when(mode.endsWith("tree"))(cell("treeRoot",t))
    }
    val out = thunk("OutTree",(tree,root)) {
      within("outputTree") {
        root.fold(force(tree))(get(_)).flatMap(reduce).map(x => grow(force(x.next),leaf(x),Int.MaxValue)._1)
      }
    }
    def observe(span: String): Unit =
      emit(timed(span)(force(out)).fold(Vector.empty[Int])(values))
    observe("outputTree")
    val prev = Array.tabulate(n)(_ - 1)
    val next = Array.tabulate(n)(_ + 1)
    def cursor(i: Int): Cursor = if i<0 then head else Cell(s"inputList(${i+1})")
    for e <- ex("edits").arr do
      val p = e(0).num.toInt
      val v = e(1).numOpt.map(_.toInt)
      timed("edit") {
        root match
          case Some(r) => editTree(r,p,v)
          case None =>
            val s = (p+1).toString
            val link = v.fold(get(cursor(p)))(y => Some(Link(s,Vector((s,y)),cursor(p))))
            put(cursor(prev(p)),link)
      }
      observe("repair")
      if v.isEmpty then
        if prev(p)>=0 then next(prev(p)) = next(p)
        if next(p)<n then prev(next(p)) = prev(p)
