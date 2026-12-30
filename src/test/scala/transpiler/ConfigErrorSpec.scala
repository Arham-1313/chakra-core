package transpiler

import java.io.{ByteArrayOutputStream, PrintStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths}

import org.json4s._
import org.json4s.jackson.JsonMethods.{compact, parse, render => renderJson}
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import transpiler.format.{CustomException, XMLTree}
import transpiler.format.utils.{StringLanguageOutputWriter => ioWriter, JSONConfig, SpecUtils}

class ConfigErrorSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll {

  private val page =
    """<HTML><Head title="t"/><Body><FlexBox><Breadcrumb><TextLink link="/">Home</TextLink></Breadcrumb></FlexBox></Body></HTML>"""

  private val components = parse(new String(Files.readAllBytes(Paths.get("components.json")), UTF_8))

  private var written = Seq[Path]()

  override def afterAll(): Unit = {
    written.foreach(Files.deleteIfExists)
    JSONConfig.createConfig("components.json")
  }

  // A copy of components.json without one component, or without one LibraryConfig key.
  private def without(name: String): Path = {
    val broken = components.removeField { case (field, _) => field == name }
    broken should not equal components
    val config = Files.createTempFile("broken", ".json")
    Files.write(config, compact(renderJson(broken)).getBytes(UTF_8))
    written :+= config
    config
  }

  private def use(config: Path): Path = {
    JSONConfig.createConfig(config.toString)
    config
  }

  private def renderPage(): String = {
    ioWriter.clear()
    SpecUtils.reset()
    Main.render(XMLTree.fromString(page).generateCompleteSpec())
  }

  private def errorOf(body: => Any): String = (the[CustomException] thrownBy body).getMessage

  "A page that uses a component components.json doesn't have" should "fail naming the component and the file" in {
    val config = use(without("Breadcrumb"))
    errorOf(renderPage()) shouldEqual s"""$config has no entry for "Breadcrumb""""
  }

  it should "be one line on stderr and exit code 1 from the command line" in {
    val config = without("Breadcrumb")
    val err = new ByteArrayOutputStream
    val args = Array("--stdin-input", "-i", page, "-c", config.toString, "-m", "W10=", "--write-stdout")

    val code = Console.withOut(new ByteArrayOutputStream)(Main.run(args, new PrintStream(err, true, "UTF-8")))

    code shouldEqual 1
    val lines = err.toString("UTF-8").trim.linesIterator.toSeq
    lines should have size 1
    lines.head should endWith(s"""$config has no entry for "Breadcrumb"""")
    lines.head should not include "NoSuchElementException"
  }

  "Each lookup of a component" should "name a component that has no entry" in {
    val config = use(without("Breadcrumb"))
    val missing = s"""$config has no entry for "Breadcrumb""""

    errorOf(JSONConfig.getCSSClasses("Breadcrumb")) shouldEqual missing
    errorOf(JSONConfig.getJsFiles("Breadcrumb")) shouldEqual missing
    errorOf(JSONConfig.getCSSFiles("Breadcrumb")) shouldEqual missing
    errorOf(JSONConfig.getPossibleChildren("Breadcrumb")) shouldEqual missing
    // The other components are still found.
    JSONConfig.getCSSClasses("FlexBox") should not be empty
  }

  "A components.json without a LibraryConfig key" should "fail naming js_host" in {
    val config = use(without("js_host"))
    val missing = s"""$config has no "js_host" in "LibraryConfig""""

    errorOf(JSONConfig.getLibraryJSConfig()) shouldEqual missing
    errorOf(renderPage()) shouldEqual missing
  }

  it should "fail naming css_host" in {
    val config = use(without("css_host"))
    val missing = s"""$config has no "css_host" in "LibraryConfig""""

    errorOf(JSONConfig.getLibraryCSSConfig()) shouldEqual missing
    errorOf(renderPage()) shouldEqual missing
  }

  it should "fail naming a key read by name, or a key that holds a map" in {
    val noToken = use(without("secret_token"))
    errorOf(JSONConfig.getLibraryConfig("secret_token")) shouldEqual
      s"""$noToken has no "secret_token" in "LibraryConfig""""

    val noUrls = use(without("base_urls"))
    errorOf(JSONConfig.getLibraryConfigMap("base_urls")) shouldEqual
      s"""$noUrls has no "base_urls" in "LibraryConfig""""
  }

  it should "still give an empty string for a missing optional key, and render the page" in {
    use(without("asset_version"))

    JSONConfig.getOptionalLibraryConfig("asset_version") shouldEqual ""
    renderPage() should include("""<div class="ui breadcrumb"""")
  }

  "A components.json without LibraryConfig" should "fail naming LibraryConfig for every library lookup" in {
    val config = use(without("LibraryConfig"))
    val missing = s"""$config has no entry for "LibraryConfig""""

    errorOf(JSONConfig.getLibraryJSConfig()) shouldEqual missing
    errorOf(JSONConfig.getLibraryCSSConfig()) shouldEqual missing
    errorOf(JSONConfig.getLibraryConfig("secret_token")) shouldEqual missing
    errorOf(JSONConfig.getLibraryConfigMap("base_urls")) shouldEqual missing
    errorOf(JSONConfig.getOptionalLibraryConfig("asset_version")) shouldEqual missing
  }

  "The components.json in the repo" should "render the page and answer every lookup as before" in {
    JSONConfig.createConfig("components.json")

    renderPage() should include("""<div class="ui breadcrumb"""")
    JSONConfig.getCSSClasses("Breadcrumb") shouldEqual List("ui", "breadcrumb")
    JSONConfig.getJsFiles("Breadcrumb") shouldEqual Set("breadcrumb.js")
    JSONConfig.getCSSFiles("Breadcrumb") shouldEqual List()
    JSONConfig.getPossibleChildren("Breadcrumb") shouldEqual List()
    JSONConfig.getLibraryConfig("secret_token") shouldEqual "SECRET"
    JSONConfig.getLibraryConfigMap("base_urls").keySet shouldEqual Set("omniport_base_url", "chakra_base_url")
  }
}
