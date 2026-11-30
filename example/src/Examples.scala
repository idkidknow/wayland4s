package wayland4s.example

import cats.effect.ExitCode
import cats.effect.IO
import cats.effect.IOApp

object Examples extends IOApp {
  def run(args: List[String]): IO[ExitCode] = args match {
    case List("list-globals") => ListGlobals.run.as(ExitCode.Success)
    case _ =>
      IO.consoleForIO.errorln("Usage: example list-globals").as(ExitCode.Error)
  }
}
