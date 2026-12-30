package transpiler

import java.nio.charset.StandardCharsets.UTF_8
import java.util.Base64

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import transpiler.format.types.FooterType.{
  applyFooterConfig,
  replacePlaceholder,
  replaceWithDefaults
}

class FooterPlaceholderSpec extends AnyFlatSpec with Matchers {

  private val template =
    """<a class="footer-text" href="tel:{{CONTACT_PHONE|+91-1332-285311}}">{{CONTACT_NAME|Registrar}}</a>"""

  private val fullTemplate =
    """<a href="tel:{{CONTACT_PHONE|+91-1332-285311}}">{{CONTACT_PHONE_DISPLAY|+91-1332-285311}}</a>""" +
      """<a href="mailto:{{CONTACT_EMAIL|registrar@iitr.ac.in}}">{{CONTACT_EMAIL_DISPLAY|registrar@iitr.ac.in}}</a>""" +
      """<span>{{CONTACT_NAME|Registrar}}</span>"""

  private def encode(json: String): String =
    Base64.getEncoder.encodeToString(json.getBytes(UTF_8))

  "A footer contact name" should "be written as text, not markup" in {
    val html = replacePlaceholder(template, "CONTACT_NAME", "<img src=x onerror=alert(1)>")
    html should not include "<img"
    html should include(">&lt;img src=x onerror=alert(1)&gt;</a>")
  }

  "A footer contact phone" should "not leave the href attribute" in {
    val html = replacePlaceholder(template, "CONTACT_PHONE", "1\" onmouseover=\"alert(1)")
    html should include("href=\"tel:1&quot; onmouseover=&quot;alert(1)\"")
  }

  it should "keep dollar signs and backslashes literally" in {
    replacePlaceholder(template, "CONTACT_PHONE", "$1 \\ $0") should include("href=\"tel:$1 \\ $0\"")
  }

  "Ordinary footer values" should "render as before" in {
    replacePlaceholder(template, "CONTACT_PHONE", "+91-1332-284000") should include(
      "href=\"tel:+91-1332-284000\""
    )
    replacePlaceholder(template, "CONTACT_NAME", "कुलसचिव कार्यालय") should include(">कुलसचिव कार्यालय</a>")
    replacePlaceholder(template, "CONTACT_NAME", "") should include(">Registrar</a>")
    replacePlaceholder(template, "CONTACT_NAME", "null") should include(">Registrar</a>")
  }

  "An ampersand in a contact name" should "be written as an entity" in {
    replacePlaceholder(template, "CONTACT_NAME", "R&D Cell") should include(">R&amp;D Cell</a>")
  }

  "applyFooterConfig" should "resolve empty contact_name to its default" in {
    val html = applyFooterConfig(fullTemplate, "eyJjb250YWN0X25hbWUiOiAiIn0=")
    html should not include "{{"
    html should include("""href="tel:+91-1332-285311">+91-1332-285311</a>""")
    html should include("""href="mailto:registrar@iitr.ac.in">registrar@iitr.ac.in</a>""")
    html should include("<span>Registrar</span>")
  }

  it should "resolve missing contact_name to its default while keeping overrides" in {
    val html = applyFooterConfig(fullTemplate, encode("""{"contact_phone": "+91-1332-284000"}"""))
    html should include("""href="tel:+91-1332-284000">+91-1332-284000</a>""")
    html should include("""href="mailto:registrar@iitr.ac.in">registrar@iitr.ac.in</a>""")
    html should include("<span>Registrar</span>")
  }

  it should "keep valid fields when another field is JSON null" in {
    val config = encode("""{"contact_phone": "+91-1332-284000", "contact_email": "dept@iitr.ac.in", "contact_name": null}""")
    val html = applyFooterConfig(fullTemplate, config)
    html should include("""href="tel:+91-1332-284000">+91-1332-284000</a>""")
    html should include("""href="mailto:dept@iitr.ac.in">dept@iitr.ac.in</a>""")
    html should include("<span>Registrar</span>")
  }

  it should "escape HTML characters in valid overrides" in {
    val config = encode("""{"contact_phone": "1\" onmouseover=\"alert(1)", "contact_email": "a&b@iitr.ac.in", "contact_name": "<b/> R&D"}""")
    val html = applyFooterConfig(fullTemplate, config)
    html should include("""href="tel:1&quot; onmouseover=&quot;alert(1)">1&quot; onmouseover=&quot;alert(1)</a>""")
    html should include("""href="mailto:a&amp;b@iitr.ac.in">a&amp;b@iitr.ac.in</a>""")
    html should include("<span>&lt;b/&gt; R&amp;D</span>")
  }

  it should "fall back to defaults for empty, malformed, or non-object configs" in {
    val expected =
      """<a href="tel:+91-1332-285311">+91-1332-285311</a>""" +
        """<a href="mailto:registrar@iitr.ac.in">registrar@iitr.ac.in</a>""" +
        """<span>Registrar</span>"""
    val badConfigs = Seq("", "!!!not-base64!!!", encode("{bad"), encode("null"), encode("[]"))
    badConfigs.foreach { cfg =>
      applyFooterConfig(fullTemplate, cfg) shouldBe expected
    }
  }

  "Template defaults with dollar signs or backslashes" should "be kept literally" in {
    val specialTemplate =
      """<a href="tel:{{CONTACT_PHONE|$0 \ +91}}">{{CONTACT_NAME|Dept $1 \ HQ}}</a>"""
    val expected = """<a href="tel:$0 \ +91">Dept $1 \ HQ</a>"""
    replaceWithDefaults(specialTemplate) shouldBe expected
    applyFooterConfig(specialTemplate, "") shouldBe expected
    applyFooterConfig(specialTemplate, "!!!not-base64!!!") shouldBe expected
    applyFooterConfig(specialTemplate, encode("""{"contact_name": null}""")) shouldBe expected
  }
}
