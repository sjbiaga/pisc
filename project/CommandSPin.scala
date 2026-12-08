import sbt._
import Keys._

import complete.DefaultParsers._

import internal.util.complete._

import java.io.File
import java.nio.file.Path

object CommandSPin {

  def spin = Command("spin") { state =>
    import state._

    val extracted = Project.extract(state)
    import extracted._

    // https://stackoverflow.com/questions/30653900/sbt-parsers-and-dynamic-completions

    val dir = Path.of(extracted.get(baseDirectory).getPath).getParent.toString

    def examples(path: String, prefix: String) = {
      val fileExamples = new FileExamples(new File(Path.of(dir, "examples", path).toString), prefix)
      fileExamples().map(_.stripSuffix(".pisc")).toSeq
    }

    val A = Seq("127.0.0.1", "localhost").map("-A" + _)
    val F = Seq("cats.effect.IO", "zio.Task").map("-F" + _)
    val P = "-P" + Int.MaxValue
    val opts = Map("-ce" -> (A ++ Seq(P, "-H0", "-T123456", "-Etrue", "-Icauses", "-Iparents", "-Iprobability", "-IsyncRate", "-IwhatIf", "-Jfalse")),
                   "-cef" -> (A ++ Seq(P, "-H0", "-T123456", "-Etrue", "-Icauses", "-Iparents", "-Iprobability", "-IsyncRate", "-IwhatIf", "-Jfalse")),
                   "-cot" -> (A ++ Seq(P, "-H0", "-T123456", "-Etrue", "-Icauses", "-Iparents", "-Iprobability", "-IsyncRate", "-IwhatIf", "-Jfalse") ++ F),
                   "-zio" -> (A ++ Seq(P, "-H0", "-T123456", "-Etrue", "-Icauses", "-Iparents", "-Iprobability", "-IsyncRate", "-IwhatIf", "-Jfalse")),
                   "-ziof" -> (A ++ Seq(P, "-H0", "-T123456", "-Etrue", "-Icauses", "-Iparents", "-Iprobability", "-IsyncRate", "-IwhatIf", "-Jfalse")),
                   "-fs2" -> (A ++ Seq(P, "-H0", "-T123456", "-Etrue", "-Icauses", "-Iparents", "-Iprobability", "-IsyncRate", "-IwhatIf", "-Jfalse") ++ F),
                   "-zs" -> (A ++ Seq(P, "-H0", "-T123456", "-Etrue", "-Icauses", "-Iparents", "-Iprobability", "-IsyncRate", "-IwhatIf", "-Jfalse")),
                   "-go" -> Seq(P, "-H0", "-T123456"),
                   "-kk" -> (Seq(P) ++ (0 to 1).map("-O" + _))
               )

    def suggestions(args: Seq[String]): Seq[String] =
      args.flatMap {
        case it if it.startsWith("-") && args.size == 1 =>
          Seq("-ce", "-cef", "-cot", "-zio", "-ziof", "-kk", "-fs2", "-zs", "-go").filter(_.startsWith(it.toLowerCase))
        case it =>
          { if (it.isEmpty && args.size == 1) suggestions(Seq("-")) else Nil } ++
          { if (args.size > 1 && opts.contains(args(1))) opts(args(1)) else Nil } ++
          examples("test", it) ++ { if (it.startsWith("test")) Nil else examples("pisc", it) }
      }

    val spinArgsParser: Parser[Seq[String]] = {

      def loop(previous: Seq[String]): Parser[Seq[String]] = {
        token(Space) ~> NotSpace.examples(suggestions(previous): _*).flatMap(res => loop(previous :+ res))
      }.?.map(_.getOrElse(previous))

      loop(Seq("")).map(_.tail)

    }

    spinArgsParser
  } { (state, pisc) =>

    val extracted = Project.extract(state)
    import extracted._

    //https://blog.michal.pawlik.dev/posts/til/sbt-task-with-custom-settings/

    val runKey = currentRef / Compile / run

    val (overrideSettings, runArguments) =
      pisc.headOption.map(_.toLowerCase) match {
        case Some(it) if it.head == '-' =>
          Seq(currentRef / Compile / mainClass := Some(s"pisc.${it.tail}.Main")) -> pisc.tail
        case _ =>
          Seq(currentRef / Compile / mainClass := Some("pisc.ce.Main")) -> pisc
      }

    val runState = appendWithSession(overrideSettings, state)

    Project
      .extract(runState)
      .runInputTask(runKey, runArguments.mkString(" ", " ", ""), runState)

    state
  }

}
