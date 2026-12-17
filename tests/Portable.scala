package adapton

import java.nio.file.{Files, Path}
import scala.collection.mutable

object Portable:
  def run(dir: Path): Unit =
    val g = Engine(true)
    val bodies = mutable.Map.empty[String, Array[String]]
    val chunks = mutable.Map.empty[String, g.Thunk[Any]]
    def execute(id: String): Any =
      val words = bodies(id).iterator
      val result = words.next().toInt
      val registers = mutable.ArrayBuffer.empty[Any]
      def read(): Any = registers(words.next().toInt)
      while words.hasNext do
        val value: Any = words.next() match
          case "N" => words.next().toInt
          case "P" => (read(),read())
          case "F" => read().asInstanceOf[(Any,Any)]._1
          case "S" => read().asInstanceOf[(Any,Any)]._2
          case "A" => read().asInstanceOf[Int] + read().asInstanceOf[Int]
          case "C" =>
            val same = read()==read()
            val yes = read()
            val no = read()
            if same then yes else no
          case "R" => g.Cell[Any](words.next())
          case "W" => g.cell[Any](words.next(),read())
          case "G" => g.get(read().asInstanceOf[g.Cell[Any]])
          case "Q" => g.force(chunks(words.next()))
          case "M" =>
            val name = words.next()
            val key = words.next()
            g.memo(name,key)(execute(key))
        registers += value
      registers(result)
    val output = StringBuilder()
    for line <- Files.readString(dir.resolve("program")).linesIterator do
      val w = line.split(" ")
      w(0) match
        case "B" => bodies(w(1)) = w.drop(2)
        case "T" => chunks(w(1)) = g.thunk(w(1),w(2))(execute(w(2)))
        case "I" => execute(w(1))
        case "D" =>
          val row = mutable.ArrayBuffer.empty[Int]
          for key <- w.drop(1) do
            var xs = execute(key)
            while xs != 0 do
              val pair = xs.asInstanceOf[(Int,Any)]
              row += pair._1
              xs = pair._2
          output.append(row.mkString("OUT [",",","]\n"))
    Files.writeString(dir.resolve("scala.out"),output.toString)
    Files.writeString(dir.resolve("scala.json"),g.history)
