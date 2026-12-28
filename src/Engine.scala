//> using scala 3.3.6
//> using dep com.lihaoyi::ujson:4.1.0
package adapton

import scala.collection.mutable.*
import ujson.{Arr, Obj, Value, Null}

/** A synchronous, single-owner demanded computation graph. */
final class Engine(logging: Boolean = false, counting: Boolean = true):
  private val measured = logging || counting
  final case class Cell[A](name: String)
  final case class Thunk[A](name: String)
  private case class Id(name: String, time: Int):
    def json = Arr(name, "Now", time)
  private val top = Id("Here", 0)
  private class Node(var id: Id, val key: Any, val space: String, val body: Option[() => Any]):
    val trace = ArrayBuffer.empty[Edge]
    var result = Option.empty[(Int, Any)]
    def dirty = trace.exists(_.dirty)
  private class Edge(val id: Int, val src: Id, val dst: Id, var kind: String,
                     var seen: Any, val project: Any => Any, val label: String):
    var dirty = false
    var start = clock
    var end = clock
  private val nodes = Map.empty[String, Node]
  private val incoming = Map.empty[String, LinkedHashSet[Edge]]
  private def readers(x: String) = incoming.getOrElseUpdate(x, LinkedHashSet.empty)
  private var frames = List.empty[Node]
  private var scope = ""
  private var clock = 0
  private var serial = 1000
  private val totals = Array.fill(10)(0)
  def counts = totals.take(6).toVector
  def countsV8 = totals.toVector
  def resetStats(): Unit = java.util.Arrays.fill(totals, 0)
  private val events, versions, edges = Arr()
  private var pending = Option.empty[String]
  private val captures = Arr()
  private case class Sample(id: Id, data: Option[Any])
  private val prior = Map.empty[String,(Int, Map[String,Sample])]
  def history =
    val doc = Obj("events" -> events, "nodes" -> versions, "edges" -> edges)
    if captures.arr.nonEmpty then doc("checkpoints") = captures
    ujson.write(doc)

  def checkpoint[A](root: Thunk[A]): Option[String] =
    if !logging then return None
    require(frames.isEmpty && pending.contains(root.name))
    pending = None
    val baseline = prior.get(root.name)
    val rows = Arr()
    val current = Map.empty[String,Sample]
    for (name,n) <- nodes do
      val old = baseline.flatMap(_._2.get(name))
      val data = if n.body.isEmpty then Some(n.key) else n.result.map(_._2)
      val relation = (old,data) match
        case (_,None) => "unevaluated"
        case (None,_) => "new"
        case (Some(Sample(_,None)),_) => "unknown"
        case (Some(Sample(_,Some(a))),Some(b)) => if same(a,b) then "same" else "changed"
      current(name) = Sample(n.id,data)
      rows.arr += Obj("before" -> old.fold[Value](Null)(_.id.json), "after" -> n.id.json,
        "kind" -> (if n.body.isEmpty then "cell" else "result"), "relation" -> relation)
    val endIndex = events.arr.size
    val cp = Obj("root" -> nodes(root.name).id.json, "eventCount" -> endIndex,
      "previousEventCount" -> baseline.fold[Value](Null)(p => ujson.Num(p._1.toDouble)), "comparisons" -> rows)
    captures.arr += cp
    prior(root.name) = (endIndex,current)
    Some(ujson.write(cp))
  private def event(kind: String, fields: (String, Value)*) =
    if logging then
      val obj = Obj("metaTime" -> clock, "type" -> kind)
      fields.foreach((k,v) => obj(k) = v)
      events.arr += obj
  private def recordNode(n: Node): Unit =
    if logging then
      val data = if n.body.isEmpty then Obj("type" -> "nonThunk", "value" -> n.key.toString)
        else Obj("type" -> "thunk", "body" -> n.key.toString,
          "space" -> (if n.space == "" then "Here" else n.space),
          "trace" -> Arr.from(n.trace.map(_.id)),
          "result" -> n.result.fold[Value](Null)((t,v) => Arr(t,v.toString)))
      versions.arr += Obj("metaTime" -> clock, "nodeId" -> n.id.json, "node" -> data)
  private def recordEdge(e: Edge): Unit =
    if logging then
      val action = Obj("type" -> e.kind)
      if e.kind.startsWith("force") then action("thunk") = nodes(e.dst.name).key.toString
      if e.kind != "forceBegin" then action("value") = e.seen.toString
      if e.label.nonEmpty then action("projection") = e.label
      val data = Obj("source" -> e.src.json, "target" -> e.dst.json, "action" -> action,
        "metaTimes" -> Arr(e.start, e.end), "status" -> (if e.dirty then "signaled" else "aligned"))
      edges.arr += Obj("metaTime" -> clock, "edgeId" -> e.id, "edge" -> data)
  private def link(dst: Id, kind: String, seen: Any, p: Any => Any = identity, label: String = "") =
    serial += 1
    val e = Edge(serial, frames.headOption.fold(top)(_.id), dst, kind, seen, p, label)
    frames.headOption.foreach(_.trace += e)
    if logging || frames.nonEmpty then readers(dst.name) += e
    recordEdge(e)
    e
  private def unlink(n: Node): Unit =
    n.trace.foreach { e =>
      readers(e.dst.name) -= e
      event("removeEdge", "edgeId" -> e.id)
    }
    n.trace.clear()
  private def mark(e: Edge, dirty: Boolean): Unit =
    if measured && e.src != top then totals(if dirty then 6 else 7) += 1
    e.dirty = dirty
    event(if dirty then "edgeSignaled" else "edgeAligned", "edgeId" -> e.id)
    recordEdge(e)
  // Scala universal equality widens numbers, so 1 == 1L even when a
  // downstream computation distinguishes their runtime types.
  private def same(a: Any, b: Any): Boolean =
    java.util.Objects.equals(a.asInstanceOf[AnyRef], b.asInstanceOf[AnyRef])

  private def holds(e: Edge, n: Node) =
    (e.kind == "put" && same(e.seen,n.key)) || (e.kind == "get" && same(e.seen,e.project(n.key)))

  // Scan siblings in insertion order, then visit affected parents in reverse.
  private def signal(n: Node): Unit =
    var pending = List((n.id.name,true))
    var started = false
    while pending.nonEmpty do
      val (x,direct) = pending.head
      pending = pending.tail
      for e <- readers(x) if e.kind != "put" || e.src != top do
        if !started then event("signalingBegin", "nodeId" -> n.id.json)
        started = true
        if !e.dirty && (if direct then !holds(e,n) else e.kind.startsWith("force")) then
          mark(e,true)
          if e.src != top then pending = (e.src.name,false) :: pending
    if started then event("signalingEnd", "nodeId" -> n.id.json)

  private def allocate(x: String, key: Any, body: Option[() => Any], poke: Boolean = false): Unit =
    clock += 1
    val old = nodes.get(x)
    require(old.forall(_.body.isDefined == body.isDefined), s"Conflicting kinds for $x")
    val changed = old.forall(n => !same(n.key,key))
    if changed then
      old.foreach { prev =>
        require(!frames.contains(prev), s"Active thunk $x")
        require(!readers(x).exists(e => e.kind == "put" && !same(e.seen,key) && frames.exists(_.id == e.src)),
          s"Conflicting writes to $x")
        if !logging then unlink(prev)
      }
      val n = Node(Id(x,clock), key, scope, body)
      nodes(x) = n
      recordNode(n)
      event(if poke then "pokeNode" else "addNode", "nodeId" -> n.id.json)
    if !poke then
      if logging || frames.nonEmpty then event("addEdge", "edgeId" -> link(nodes(x).id,"put",key).id)
      if measured then totals(0) += 1
    if changed && old.nonEmpty then signal(nodes(x))

  private def qualify(x: String) = if scope.isEmpty then x else s"$scope($x)"
  def within[A](name: String)(f: => A): A =
    val outer = scope
    scope = qualify(name)
    try f finally scope = outer
  def timed[A](span: String)(f: => A): A =
    val before = counts
    event("timeBegin","span" -> span)
    try f finally
      event("timeEnd","span" -> span,"counts" -> Arr.from(counts.zip(before).map(_ - _)))
  def cell[A](name: String, value: A): Cell[A] =
    val c = Cell[A](qualify(name))
    put(c,value)
    c
  def put[A](c: Cell[A], v: A): Unit = allocate(c.name,v,None)
  def poke[A](c: Cell[A], v: A): Unit = allocate(c.name,v,None,true)
  def peek[A](c: Cell[A]): A =
    val n = nodes(c.name)
    require(n.body.isEmpty)
    n.key.asInstanceOf[A]
  def get[A](c: Cell[A]): A = getAt(c,"")(identity)
  def getAt[A,B](c: Cell[A], label: String)(p: A => B): B =
    clock += 1
    val v = p(peek(c))
    if logging || frames.nonEmpty then
      val e = link(Id(c.name,clock),"get",v,a => p(a.asInstanceOf[A]),label)
      event("addEdge","edgeId" -> e.id)
    if measured then totals(1) += 1
    v
  def thunk[A](name: String, key: Any)(f: => A): Thunk[A] =
    val t = Thunk[A](qualify(name))
    allocate(t.name,key,Some(() => f))
    t
  def memo[A](name: String, key: Any)(f: => A): A = force(thunk(name,key)(f))
  def force[A](t: Thunk[A]): A =
    val v = demand(nodes(t.name),None)
    if logging && frames.isEmpty then pending = Some(t.name)
    if measured then totals(2) += 1
    v.asInstanceOf[A]

  private def repair(n: Node): Boolean =
    while n.dirty do
      val it = n.trace.iterator
      while it.hasNext do
        val e = it.next()
        if e.dirty then
          if measured then totals(9) += 1
          val child = nodes(e.dst.name)
          if e.kind == "force" then
            val before = e.seen
            if !same(demand(child,Some(e)),before) || child.dirty then return false
          else if !holds(e,child) then return false
          mark(e,false)
    true

  private def demand(n: Node, reuse: Option[Edge]): Any =
    require(n.body.nonEmpty && !frames.contains(n), s"Invalid demand for ${n.id.name}")
    clock += 1
    val e = reuse.getOrElse(link(Id(n.id.name,clock),if n.result.isDefined then "force" else "forceBegin",
      n.result.map(_._2).getOrElse(())))
    n.result match
      case None =>
        if reuse.isEmpty then event("addEdge","edgeId" -> e.id)
        event("forceBegin","edgeId" -> e.id,"cacheMiss" -> true)
        if measured then totals(3) += 1
      case Some((t,v)) =>
        event("forceBegin","edgeId" -> e.id,"cacheHit" -> t)
        val stale = n.dirty
        if stale then event("repairBegin","nodeId" -> n.id.json)
        if !stale || repair(n) then
          if measured && stale then totals(8) += 1
          if stale then event("repairEnd","nodeId" -> n.id.json,"outcome" -> "aligned")
          event("forceEnd","edgeId" -> e.id)
          if measured then totals(5) += 1
          return v
        unlink(n)
        val old = n.id
        clock += 1
        n.id = Id(old.name,clock)
        n.result = None
        recordNode(n)
        event("addNode","nodeId" -> n.id.json)
        event("repairEnd","nodeId" -> old.json,"outcome" -> "reevaluated")
        if measured then totals(4) += 1
    val start = clock
    val outer = scope
    scope = n.space
    frames = n :: frames
    val result = try n.body.get.apply()
      catch
        case error: Throwable =>
          unlink(n)
          throw error
      finally
        frames = frames.tail
        scope = outer
    clock += 1
    n.result = Some((clock,result))
    recordNode(n)
    event("forceEnd","edgeId" -> e.id)
    e.kind = "force"
    e.seen = result
    e.start = start
    e.end = clock
    e.dirty = false
    if n.dirty then mark(e,true)
    event("updateEdge","edgeId" -> e.id)
    recordEdge(e)
    result

  final class StandingGroup:
    private val live = LinkedHashMap.empty[Object, () => Unit]
    final class Observer[A] private[StandingGroup] (root: Thunk[A]):
      def release(): Unit = { live.remove(this); () }
      def value(): Option[A] = if live.contains(this) then Some(force(root)) else None

    def observe[A](root: Thunk[A]): Observer[A] =
      force(root)
      val handle = new Observer(root)
      live(handle) = () => { force(root); () }
      handle

    def stabilize(): Unit = live.valuesIterator.foreach(f => f())
