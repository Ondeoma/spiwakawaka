package spiwakawaka.runner

import cats.effect.*

import scala.jdk.CollectionConverters.*

/** 外のコマンドを実行する。出力（標準エラーも合わせる）は onOutput に流す。取り消されたらプロセスを止める。 */
object Proc {

  def run(cmd: List[String], env: Map[String, String] = Map.empty)(onOutput: String => IO[Unit]): IO[Int] =
    Resource.make(IO.blocking {
      val pb = new ProcessBuilder(cmd.asJava).redirectErrorStream(true)
      pb.environment().putAll(env.asJava)
      pb.redirectInput(ProcessBuilder.Redirect.from(new java.io.File("/dev/null")))
      pb.start()
    })(p => IO.blocking(if p.isAlive then p.destroyForcibly(): Unit)).use { p =>
      fs2.io.readInputStream(IO(p.getInputStream), 8192, closeAfterUse = true).through(fs2.text.utf8.decode)
        .evalMap(onOutput).compile.drain *> IO.interruptible(p.waitFor())
    }

  /** 出力をまとめて返す（短いコマンド向け）。 */
  def output(cmd: List[String], env: Map[String, String] = Map.empty): IO[(Int, String)] =
    Ref.of[IO, Vector[String]](Vector.empty).flatMap(buf =>
      run(cmd, env)(s => buf.update(_ :+ s)).flatMap(code => buf.get.map(b => code -> b.mkString))
    )
}
