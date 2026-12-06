package wayland4s.scanner

import caseapp.ArgsName
import caseapp.CaseApp
import caseapp.HelpMessage
import caseapp.ProgName
import caseapp.RemainingArgs
import cats.data.NonEmptyList
import cats.syntax.all.*
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.StandardCopyOption
import scala.meta.Source
import wayland4s.scanner.xml.Protocol

@ProgName("wayland4s-scanner")
@ArgsName("PROTOCOL.xml...")
final case class ScannerOptions(
    @HelpMessage("Package of the generated code.")
    `package`: String,
    @HelpMessage("Output path for wayland4s-core.")
    coreOutput: String,
)

object Scanner extends CaseApp[ScannerOptions] {
  def run(options: ScannerOptions, remaining: RemainingArgs): Unit = {
    val result = for {
      paths <- NonEmptyList
        .fromList(remaining.all.toList)
        .toRight("supply at least one protocol XML file")
      pkg <- PackageName.parse(options.`package`)
      protocols <- paths.traverse(readProtocol)
      source <- ClientGenerator
        .generate(pkg, protocols)
        .toEither
        .leftMap(_.mkString_("\n"))
      _ <- Either
        .catchNonFatal(
          write(Path.of(options.coreOutput).toAbsolutePath, source)
        )
        .leftMap(_.getMessage)
    } yield ()
    result.left.foreach { message =>
      Console.err.println(message)
      sys.exit(1)
    }
  }

  private def readProtocol(path: String): Either[String, Protocol] =
    Either
      .catchNonFatal(Path.of(path))
      .leftMap(_.getMessage)
      .flatMap(ProtocolXML.read)

  private def write(output: Path, source: Source): Unit = {
    Files.createDirectories(output.getParent)
    val tmp =
      Files.createTempFile(output.getParent, ".wayland4s-scanner-", ".tmp")
    try {
      Files.write(
        tmp,
        java.util.List.of(ScalaSource.render(source)),
        StandardCharsets.UTF_8,
      )
      Files.move(
        tmp,
        output,
        StandardCopyOption.ATOMIC_MOVE,
        StandardCopyOption.REPLACE_EXISTING,
      )
    } finally Files.deleteIfExists(tmp)
  }
}
