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
  for line <- Files.readString(Paths.get(plan)).linesIterator do
    line.split(" ").toList match
      case "cell" :: name :: args => g.cell(name, args.map(_.toInt).toVector)
      case "task" :: name :: op :: args => tasks(name) = g.thunk(name, (op,args))(task(op,args))
      case List("demand", name) =>
        val root = tasks(name)
        println("OUT " + g.force(root).mkString("[",",","]"))
        if mode == "on" then g.checkpoint(root)
        println("COUNTS " + g.countsV8.mkString("[",",","]"))
      case _ => sys.error(line)
  Files.writeString(Paths.get(output),g.history)
