package transpiler

import java.net.InetSocketAddress
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files

import com.sun.net.httpserver.{HttpExchange, HttpServer}
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import transpiler.format.{CustomException, XMLTree}
import transpiler.format.specs.{FacultyCard, Info}
import transpiler.format.specs.dynamicComponents.FacultyList
import transpiler.format.utils.{StringLanguageOutputWriter => ioWriter, JSONConfig, SpecUtils}

class FacultyListSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll {

  private val defaultResponse =
    """{
      "activeFaculty": [{"fullName": "Active Person", "interest": ["Catalysis"], "profileLink": "https://example.org/active"}],
      "retiredFaculty": [{"fullName": "Retired Person"}],
      "professorOfPractice": [{"fullName": "Practice Person"}]
    }"""

  @volatile private var response = defaultResponse

  private def withResponse(body: String)(block: => Unit): Unit = {
    val previous = response
    response = body
    try block
    finally response = previous
  }

  private val server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)

  override def beforeAll(): Unit = {
    server.createContext(
      "/",
      (exchange: HttpExchange) => {
        val body = response.getBytes(UTF_8)
        exchange.sendResponseHeaders(200, body.length)
        exchange.getResponseBody.write(body)
        exchange.close()
      }
    )
    server.start()
    val config = Files.createTempFile("components", ".json")
    val url = s"http://127.0.0.1:${server.getAddress.getPort}"
    val components = new String(Files.readAllBytes(new java.io.File("components.json").toPath), UTF_8)
    Files.write(
      config,
      components.replaceAll("\"omniport_base_url\"\\s*:\\s*\"[^\"]*\"", s"\"omniport_base_url\": \"$url\"").getBytes(UTF_8)
    )
    JSONConfig.createConfig(config.toString)
    Files.delete(config)
  }

  override def afterAll(): Unit = {
    server.stop(0)
    JSONConfig.createConfig("components.json")
  }

  private def render(xml: String): String = {
    ioWriter.clear()
    SpecUtils.reset()
    val spec = XMLTree.fromString(xml).generateCompleteSpec()
    spec.rawType.foreach(rawType => rawType.write(spec))
    ioWriter.result
  }

  "FacultyList" should "show the active faculty when show_active_faculty is missing" in {
    val html = render("""<FacultyList department_code="doms"/>""")
    html should include("Active Person")
    html should include("Retired Person")
  }

  it should "leave out only the active faculty when show_active_faculty is false" in {
    val html = render(
      """<FacultyList department_code="doms" show_active_faculty="false" show_professor_of_practice="true"/>"""
    )
    html should not include "Active Person"
    html should include("Retired Person")
    html should include("Practice Person")
  }

  it should "allow a section between the active and the retired faculty" in {
    val html = render(
      """<FullWidthContainer>
        <FacultyList department_code="doms" show_retired_faculty="false"/>
        <TitleBar><TypographyText type="section-heading">JOINT FACULTY</TypographyText></TitleBar>
        <FacultyList department_code="doms" show_active_faculty="false"/>
      </FullWidthContainer>"""
    )
    val order = Seq("Active Person", "JOINT FACULTY", "Retired Faculty", "Retired Person").map(html.indexOf(_))
    order should not contain -1
    order shouldBe order.sorted
    "Active Person".r.findAllIn(html).length shouldBe 1
    "Retired Person".r.findAllIn(html).length shouldBe 1
  }

  private val readMore = """<a href="https://example.org/active" class="link-content">"""

  it should "show card descriptions when show_description is missing" in {
    val html = render("""<FacultyList department_code="doms" show_retired_faculty="false"/>""")
    html should include("Catalysis")
    html.indexOf("Catalysis") should be < html.indexOf(readMore)
    render("""<FacultyList department_code="doms" show_retired_faculty="false" show_description="true"/>""") shouldEqual html
  }

  it should "leave out card descriptions but keep READ MORE when show_description is false" in {
    val html = render("""<FacultyList department_code="doms" show_retired_faculty="false" show_description="false"/>""")
    html should not include "Catalysis"
    html should not include "ui description"
    html should include("<div class=\"body\">")
    html should include(readMore)
    html should include("READ MORE")
  }

  private val allCategoriesResponse =
    """{
      "activeFaculty": [{"fullName": "Active Person", "interest": ["Catalysis"], "profileLink": "https://example.org/active"}],
      "retiredFaculty": [{"fullName": "Retired Person"}],
      "exFaculty": [{"fullName": "Ex Person"}],
      "adjunctFaculty": [{"fullName": "Adjunct Person"}],
      "visitingFaculty": [{"fullName": "Visiting Person"}],
      "professorOfPractice": [{"fullName": "Practice Person"}]
    }"""

  it should "accept case-insensitive and whitespace-padded show_* flags" in {
    withResponse(allCategoriesResponse) {
      val html = render(
        """<FacultyList department_code="doms"
          show_active_faculty="False"
          show_retired_faculty="  TRUE  "
          show_ex_faculty="True"
          show_adjunct_faculty=" true "
          show_visiting_faculty="   "
          show_professor_of_practice=" false "
          show_description="  FALSE "/>"""
      )
      html should not include "Active Person"
      html should include("Retired Person")
      html should include("Ex Person")
      html should include("Adjunct Person")
      html should not include "Visiting Person"
      html should not include "Practice Person"
      html should not include "Catalysis"

      val descHtml = render(
        """<FacultyList department_code="doms"
          show_active_faculty="  TRUE "
          show_retired_faculty=" false "
          show_description="True"/>"""
      )
      descHtml should include("Active Person")
      descHtml should include("Catalysis")
      descHtml should not include "Retired Person"

      val defaultActiveHtml = render(
        """<FacultyList department_code="doms"
          show_active_faculty="   "
          show_retired_faculty="   "
          show_description="   "/>"""
      )
      defaultActiveHtml should include("Active Person")
      defaultActiveHtml should include("Catalysis")
      defaultActiveHtml should include("Retired Person")
    }
  }

  it should "fail with CustomException on invalid show_* flag values" in {
    Seq(
      ("show_retired_faculty", "yes"),
      ("show_description", "1"),
      ("show_active_faculty", "invalid")
    ).foreach { case (attr, value) =>
      val err = the[CustomException] thrownBy {
        render(s"""<FacultyList department_code="doms" $attr="$value"/>""")
      }
      err.getMessage should include(attr)
      err.getMessage should include(value)
    }
  }

  it should "omit Retired Faculty heading and empty FlexBox when retiredFaculty is absent" in {
    val activeOnly =
      """{"activeFaculty": [{"fullName": "Active Person", "profileLink": "https://example.org/active"}]}"""
    withResponse(activeOnly) {
      val html = render("""<FacultyList department_code="doms"/>""")
      html should include("Active Person")
      html should not include "Retired Faculty"
      "ui flexbox".r.findAllIn(html).length shouldBe 1
    }
  }

  it should "omit all enabled empty optional categories" in {
    val activeOnly =
      """{"activeFaculty": [{"fullName": "Active Person", "profileLink": "https://example.org/active"}]}"""
    withResponse(activeOnly) {
      val html = render(
        """<FacultyList department_code="doms"
          show_ex_faculty="true"
          show_adjunct_faculty="true"
          show_visiting_faculty="true"
          show_professor_of_practice="true"/>"""
      )
      html should include("Active Person")
      html should not include "Retired Faculty"
      html should not include "Ex Faculty"
      html should not include "Adjunct Faculty"
      html should not include "Visiting Faculty"
      html should not include "Professor Of Practice"
      "ui flexbox".r.findAllIn(html).length shouldBe 1
    }
  }

  it should "omit active faculty FlexBox when activeFaculty is empty" in {
    val retiredOnly = """{"retiredFaculty": [{"fullName": "Retired Person"}]}"""
    withResponse(retiredOnly) {
      val html = render("""<FacultyList department_code="doms"/>""")
      html should include("Retired Faculty")
      html should include("Retired Person")
      "ui flexbox".r.findAllIn(html).length shouldBe 1
    }
  }

  it should "render nothing when all faculty categories are empty" in {
    withResponse("{}") {
      val html = render("""<FacultyList department_code="doms"/>""")
      html.trim shouldBe ""
      html should not include "ui flexbox"
      html should not include "Retired Faculty"
    }
  }

  it should "not emit a stray quote before </Info> in faculty cards" in {
    val cardXml = FacultyList.facultyCardXMLTemplate(
      Array("/dp.png", "Asha", "Professor", "/p", "a[at]iitr.ac.in", "IIT Roorkee", "1234", "ML")
    )
    cardXml should include("</Info>")
    cardXml should not include "\"</Info>"

    val flex = XMLTree.fromString(s"<FlexBox>$cardXml</FlexBox>").generateCompleteSpec()
    val card = flex.getChildren.head.asInstanceOf[FacultyCard]
    val info = card.getChildren(1).asInstanceOf[Info]
    info.getInnerText should not include "\""

    ioWriter.clear()
    SpecUtils.reset()
    flex.rawType.foreach(rawType => rawType.write(flex))
    """(?s)>[^<]*"[^<]*<""".r.findFirstIn(ioWriter.result) shouldBe None
  }
}
