package transpiler.format.types

import transpiler.format.specs.Footer
import transpiler.format.specs.Component

import transpiler.format.utils.{
  JSONConfig,
  StringLanguageOutputWriter => ioWriter
}
import transpiler.format.utils.HtmlSafe
import transpiler.format.CustomException

import java.nio.charset.StandardCharsets.UTF_8
import java.util.Base64
import org.json4s._
import org.json4s.jackson.JsonMethods._
import scala.util.matching.Regex

class FooterType(cssClasses: List[String]) extends CachedType(cssClasses) {

  // Footers can be customized per department.
  // Footer config is passed as base64 JSON with contact details.
  override def writeHeader(component: Component): Unit = {}
  override def writeFooter(): Unit = {}
  override def writeBody(component: Component): Unit = {

    component match {
      case footerSpec: Footer => {
        val footerURL = footerSpec.defaultFooterURL
        val templateHtml: String = cacheResult("footer_template", footerURL)
        ioWriter.puts(FooterType.applyFooterConfig(templateHtml, footerSpec.footerConfig))
      }
      case _: Component => throw CustomException("Wrong component type for Footer")
    }
  }
}

object FooterType {

  private implicit val formats: Formats = org.json4s.DefaultFormats

  // Apply base64 JSON footer config to template, falling back to defaults when empty or invalid.
  private[transpiler] def applyFooterConfig(html: String, footerConfig: String): String = {
    if (footerConfig != null && footerConfig.nonEmpty) {
      try {
        val decodedConfig = new String(Base64.getDecoder.decode(footerConfig), UTF_8)
        val config = parse(decodedConfig).extract[Map[String, Any]]

        val contactPhone = stringField(config, "contact_phone")
        val contactEmail = stringField(config, "contact_email")
        val contactName = stringField(config, "contact_name")

        // Replace placeholders in format {{PLACEHOLDER|default}}
        var footerHtml = replacePlaceholder(html, "CONTACT_PHONE", contactPhone)
        footerHtml = replacePlaceholder(footerHtml, "CONTACT_PHONE_DISPLAY", contactPhone)
        footerHtml = replacePlaceholder(footerHtml, "CONTACT_EMAIL", contactEmail)
        footerHtml = replacePlaceholder(footerHtml, "CONTACT_EMAIL_DISPLAY", contactEmail)
        replacePlaceholder(footerHtml, "CONTACT_NAME", contactName)
      } catch {
        case _: Exception =>
          replaceWithDefaults(html)
      }
    } else {
      replaceWithDefaults(html)
    }
  }

  private def stringField(config: Map[String, Any], key: String): String =
    config.get(key).flatMap(Option(_)).map(_.toString).getOrElse("")

  // Replace all placeholders with their default values
  private[transpiler] def replaceWithDefaults(html: String): String = {
    val pattern = "\\{\\{([A-Z_]+)\\|([^}]*)\\}\\}".r
    pattern.replaceAllIn(html, m => Regex.quoteReplacement(m.group(2)))
  }

  // Replace placeholder with value, or use default if value is empty
  private[transpiler] def replacePlaceholder(html: String, placeholder: String, value: String): String = {
    val pattern = s"\\{\\{${placeholder}\\|([^}]*)\\}\\}".r
    pattern.replaceAllIn(html, m => {
      Regex.quoteReplacement(if (value.nonEmpty && value != "null") HtmlSafe.text(value) else m.group(1))
    })
  }
}
