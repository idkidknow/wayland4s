package wayland4s.scanner

import caseapp.ArgsName
import caseapp.Command
import caseapp.CommandsEntryPoint
import caseapp.HelpMessage
import caseapp.ProgName
import caseapp.Recurse
import caseapp.RemainingArgs
import caseapp.ValueDescription
import cats.syntax.all.*
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.StandardCopyOption
import scala.annotation.tailrec
import scala.meta.Source

@ProgName("core")
@ArgsName("PROTOCOL.xml")
@HelpMessage("Generate core client bindings.")
final case class CoreOptions(
    @HelpMessage("Package of the generated code.")
    `package`: String,
    @HelpMessage("Path to the generated Scala file.")
    output: String,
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

@ProgName("cats")
@ArgsName("PROTOCOL.xml")
@HelpMessage("Generate Cats Effect client bindings.")
final case class CatsOptions(
    @Recurse common: CoreOptions,
    @HelpMessage("Package of the core bindings.")
    corePackage: String,
)

@ProgName("batch")
@ArgsName("-- COMMAND ARGS... [-- COMMAND ARGS...]...")
@HelpMessage(
  "Run multiple core or cats commands in one process. Prefix each command with --."
)
final case class BatchOptions()

object Scanner extends CommandsEntryPoint {
  def progName = "wayland4s-scanner"
  def commands = Seq(Core, Cats, Batch)

  private object Batch extends Command[BatchOptions] {
    private def invoke[A](command: Command[A], args: Seq[String]): Unit =
      command.parser.detailedParse(args).fold(command.error, command.run.tupled)

    def run(options: BatchOptions, remaining: RemainingArgs): Unit = {
      if (remaining.remaining.nonEmpty) fail("expected -- before each command")

      @tailrec def loop(args: Seq[String]): Unit = {
        val (command, rest) = args.span(_ != "--")
        command match {
          case "core" +: args => invoke(Core, args)
          case "cats" +: args => invoke(Cats, args)
          case _ => fail("expected a core or cats command after --")
        }
        if (rest.nonEmpty) loop(rest.tail)
      }
      loop(remaining.unparsed)
    }
  }

  private object Core extends Command[CoreOptions] {
    def run(options: CoreOptions, remaining: RemainingArgs): Unit =
      generate(options, remaining) { (_, target, interfaces) =>
        ClientGenerator.generate(target, interfaces)
      }
  }

  private object Cats extends Command[CatsOptions] {
    def run(options: CatsOptions, remaining: RemainingArgs): Unit = {
      if (options.common.`package` == options.corePackage)
        fail("--package and --core-package must be different")
      generate(options.common, remaining, Some(options.corePackage))(
        CatsGenerator.generate
      )
    }
  }

  private lazy val bundledCore = for {
    pkg <- PackageName.parse("wayland4s.core.client.protocol")
    protocol <- ProtocolXML.readCore()
  } yield ProtocolInput(protocol, pkg)

  private def generate(
      options: CoreOptions,
      remaining: RemainingArgs,
      corePackage: Option[String] = None,
  )(
      render: (PackageName, ProtocolInput, List[ClientInterface]) => Source
  ): Unit = {
    val result = for {
      targetPath <- remaining.all match {
        case Seq(path) => Right(path)
        case Seq() => Left("too few arguments")
        case _ => Left("too many arguments")
      }
      pkg <- PackageName.parse(options.`package`)
      corePkg <- corePackage.traverse(PackageName.parse)
      target <- readInput(targetPath, corePkg.getOrElse(pkg))
      core <- Option.unless(options.noImportCore)(bundledCore).sequence
      imports <- options.importProtocol.traverse(readImport)
      interfaces <- ProtocolResolver
        .resolve(target, core.toList ++ imports)
        .toEither
        .leftMap(_.map(error => s"$targetPath: $error").mkString_("\n"))
      _ <- Either
        .catchNonFatal {
          write(
            Path.of(options.output).toAbsolutePath,
            render(pkg, target, interfaces),
          )
        }
        .leftMap(_.getMessage)
    } yield ()
    result.left.foreach(fail)
  }

  private def fail(message: String): Nothing = {
    Console.err.println(message)
    sys.exit(1)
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
