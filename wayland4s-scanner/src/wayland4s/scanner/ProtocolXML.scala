package wayland4s.scanner

import cats.syntax.all.*
import com.ctc.wstx.api.ReaderConfig
import com.ctc.wstx.dtd.DTDSchemaFactory
import com.ctc.wstx.io.InputBootstrapper
import com.ctc.wstx.io.SystemId
import com.ctc.wstx.sax.WstxSAXParserFactory
import com.ctc.wstx.stax.WstxInputFactory
import java.io.InputStream
import java.nio.file.Files
import java.nio.file.Path
import org.codehaus.stax2.XMLStreamReader2
import org.xml.sax.SAXParseException
import scala.util.Using
import scala.xml.XML
import wayland4s.scanner.xml.Protocol

private[wayland4s] object ProtocolXML {
  private lazy val waylandDtd =
    new DTDSchemaFactory().createSchema(getClass.getResource("wayland.dtd"))

  private class ProtocolInput extends WstxInputFactory {
    override def createSR(
        config: ReaderConfig,
        id: SystemId,
        input: InputBootstrapper,
        forEventReader: Boolean,
        autoCloseInput: Boolean,
    ): XMLStreamReader2 = {
      config.doSupportDTDs(false)
      config.doSupportNamespaces(false)
      val reader =
        super.createSR(config, id, input, forEventReader, autoCloseInput)
      reader.validateAgainst(waylandDtd)
      reader
    }
  }

  def read(path: Path): Either[String, Protocol] =
    read(path)(Files.newInputStream(path))

  def readCore(): Either[String, Protocol] =
    read(Path.of("wayland.xml"))(getClass.getResourceAsStream("wayland.xml"))

  private def read(
      path: Path
  )(open: => InputStream): Either[String, Protocol] =
    Either
      .catchNonFatal {
        val factory = new WstxSAXParserFactory(new ProtocolInput)
        Using.resource(open)(XML.withSAXParser(factory.newSAXParser()).load(_))
      }
      .leftMap {
        case e: SAXParseException =>
          s"line ${e.getLineNumber}, column ${e.getColumnNumber}: ${e.getMessage}"
        case e => e.getMessage
      }
      .flatMap(root => Protocol.fromElem(root).leftMap(_.message))
      .leftMap(detail => s"$path: $detail")
}
