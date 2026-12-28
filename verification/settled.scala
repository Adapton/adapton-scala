import adapton.Engine
import java.nio.file.{Files, Paths}
import scala.collection.mutable

@main def settled(plan: String, output: String, mode: String): Unit =
  val g = Engine(true)
  val tasks = mutable.Map.empty[String,g.Thunk[Vector[Int]]]
  def read(name: String) = g.get(g.Cell[Vector[Int]](name))
  def task(op: String, args: List[String]): Vector[Int] =
    def force(i: Int) = g.force(tasks(args(i)))
    op match
      case "bad" =>
        if read("guard").head == 0 then sys.error("root-failure-"+args.head)
        Vector(1)
      case "panel" =>
        force(0)
        read("published")
      case "checker" =>
        val codes = mutable.ArrayBuffer.empty[Int]
        for j <- 0 until args.head.toInt do
          val stack = mutable.Stack.empty[(Int,Int)]
          for t <- read("d"+j) do
            if t > 0 then stack.push((codes(t-1)/100,0))
            else if t >= -2 then stack.push((-t-1,0))
            else
              val (b,eb) = stack.pop()
              val (a,ea) = stack.pop()
              def err(p: Boolean) = if p then 1 else 0
              if t == -5 then
                val (c,ec) = stack.pop()
                stack.push((a,ea+eb+ec+err(c!=2)+err(a!=b)))
              else stack.push((if t == -4 then 2 else 0, ea+eb+err(a!=0)+err(b!=0)))
          val (ty,errors) = stack.pop()
          codes += 100*ty+errors
        codes.toVector
      case "leaf" => read(args.head)
      case "first" => Vector(read("published").head)
      case "end" => Vector(args.head.toInt)
      case "wrap" => force(0)
      case "publish" =>
        val xs = force(0)
        g.cell("published", xs)
        xs
      case "observe" =>
        val xs = force(0)
        force(1)
        xs
      case "range" => force(0).filter(x => args(1).toInt <= x && x < args(2).toInt)
      case "gate" => if read("present").head == 1 then force(1) ++ force(2) else Vector(args.head.toInt)
      case "join" => force(0) ++ force(1)
      case "merge" => (force(0) ++ force(1)).sorted
      case _ => sys.error(op)
  val group = new g.StandingGroup
  var handle = Option.empty[group.Observer[Vector[Int]]]
  for line <- Files.readString(Paths.get(plan)).linesIterator do
    line.split(" ").toList match
      case "cell" :: name :: args => g.cell(name, args.map(_.toInt).toVector)
      case "task" :: name :: op :: args => tasks(name) = g.thunk(name, (op,args))(task(op,args))
      case List("read", _) => handle.get.value()
      case List("sample", _) => println("SAMPLE " + g.countsV8.mkString("[",",","]"))
      case List("inspect", name) => println("OUT " + read(name).mkString("[",",","]"))
      case List("observe", name) =>
        handle = Some(group.observe(tasks(name)))
        g.checkpoint(tasks(name))
      case List("batch", name) =>
        group.stabilize()
        if name != "paused" then g.checkpoint(tasks(name))
      case List("release", _) => handle.get.release()
      case List("manual", name) =>
        g.force(tasks(name))
        g.checkpoint(tasks(name))
      case List("idle", _) => ()
      case List("demand", name) =>
        val root = tasks(name)
        println("OUT " + g.force(root).mkString("[",",","]"))
        if mode == "on" then g.checkpoint(root)
        println("COUNTS " + g.countsV8.mkString("[",",","]"))
      case _ => sys.error(line)
  Files.writeString(Paths.get(output),g.history)
