package wayland4s.scanner

import caseapp.ArgsName
import caseapp.CaseApp
import caseapp.HelpMessage
import caseapp.ProgName
import caseapp.RemainingArgs
import caseapp.ValueDescription
import cats.syntax.all.*
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.StandardCopyOption
import scala.meta.Source

@ProgName("wayland4s-scanner")
@ArgsName("PROTOCOL.xml")
final case class ScannerOptions(
    @HelpMessage("Package of the generated code.")
    `package`: String,
    @HelpMessage("Output path for wayland4s-core.")
    coreOutput: String,
    @ValueDescription("XML=PACKAGE")
    @HelpMessage(
      "Resolve interfaces and enums from XML using existing bindings in PACKAGE. Repeat for each direct dependency."
    )
    importProtocol: List[String] = Nil,
    @HelpMessage(
      "Disable the bundled wayland.xml import from wayland4s.core.client.protocol."
    )
    noImportCore: Boolean = false,
)

object Scanner extends CaseApp[ScannerOptions] {
  def run(options: ScannerOptions, remaining: RemainingArgs): Unit = {
    val result = for {
      targetPath <- remaining.all match {
        case Seq(path) => Right(path)
        case Seq() => Left("too few arguments")
        case _ => Left("too many arguments")
      }
      pkg <- PackageName.parse(options.`package`)
      target <- readInput(targetPath, pkg)
      core <- Option
        .unless(options.noImportCore)("wayland4s.core.client.protocol")
        .traverse { name =>
          for {
            pkg <- PackageName.parse(name)
            protocol <- ProtocolXML.readCore()
          } yield ProtocolInput(protocol, pkg)
        }
      imports <- options.importProtocol.traverse(readImport)
      source <- ClientGenerator
        .generate(target, core.toList ++ imports)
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

  private def readInput(
      path: String,
      pkg: PackageName,
  ): Either[String, ProtocolInput] =
    Either
      .catchNonFatal(Path.of(path))
      .leftMap(_.getMessage)
      .flatMap(ProtocolXML.read)
      .map(ProtocolInput(_, pkg))

  private def readImport(spec: String): Either[String, ProtocolInput] = {
    val split = spec.lastIndexOf('=')
    for {
      _ <- Either.cond(
        split > 0 && split < spec.length - 1,
        (),
        s"--import-protocol expects XML=PACKAGE, got '$spec'",
      )
      pkg <- PackageName.parse(spec.substring(split + 1))
      input <- readInput(spec.substring(0, split), pkg)
    } yield input
  }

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
