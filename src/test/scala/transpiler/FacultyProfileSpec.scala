package transpiler

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import transpiler.format.{CustomException, XMLTree}
import transpiler.format.specs.dynamicComponents.FacultyProfile
import transpiler.format.utils.{StringLanguageOutputWriter => ioWriter, JSONConfig, SpecUtils}

class FacultyProfileSpec extends AnyFlatSpec with Matchers {

  JSONConfig.createConfig("components.json")

  private def renderFragment(xmlFragment: String): String = {
    ioWriter.clear()
    SpecUtils.reset()
    val spec = XMLTree.fromString(xmlFragment).generateCompleteSpec()
    spec.rawType.foreach(rawType => rawType.write(spec))
    ioWriter.result
  }

  private def renderProfileCard(resume: Any): String = {
    val response = Map[String, Any](
      "fullName" -> "Test Faculty",
      "designation" -> "professor",
      "displayPicture" -> "/media/dp.png",
      "resume" -> resume
    )
    renderFragment(FacultyProfile.getDataForProfileContainer(response))
  }

  private def renderSecondContainer(sectionXml: String): String =
    renderFragment(s"<SecondContainer>$sectionXml</SecondContainer>")

  "The faculty profile card" should "link Download Resume to an uploaded resume" in {
    val html = renderProfileCard("/media/faculty_biodata/resume/cv.pdf")
    html should include("Download Resume")
    html should include("https://channeli.in/media/faculty_biodata/resume/cv.pdf")
  }

  it should "omit Download Resume when the resume is null" in {
    renderProfileCard(null) should not include "Download Resume"
  }

  it should "omit Download Resume when the resume is empty" in {
    renderProfileCard("") should not include "Download Resume"
  }

  "getStudentsXML" should "render supervised projects when doctorates are empty" in {
    val xml = FacultyProfile.getStudentsXML(
      Map(
        "supervisionProject" -> List(
          Map("topic" -> "Demo", "scholarsName" -> "Asha")
        )
      )
    )
    xml should include("Students")
    xml should include("SuperVisions")
    val html = renderSecondContainer(xml)
    html should include("SuperVisions")
    html should include("Demo")
    html should include("Asha")
  }

  it should "render both doctorates and supervised projects when both are present" in {
    val xml = FacultyProfile.getStudentsXML(
      Map(
        "supervisionDoctorate" -> List(
          Map("topic" -> "Thesis Topic", "scholarsName" -> "Vikram")
        ),
        "supervisionProject" -> List(
          Map("topic" -> "Project Topic", "scholarsName" -> "Asha")
        )
      )
    )
    val html = renderSecondContainer(xml)
    html should include("Thesis Topic")
    html should include("Vikram")
    html should include("Project Topic")
    html should include("Asha")
  }

  it should "return empty when doctorates, projects, and associate scholars are empty" in {
    FacultyProfile.getStudentsXML(Map()) shouldBe ""
  }

  "getInterestXML" should "return empty when interest is missing, empty, or blank" in {
    FacultyProfile.getInterestXML(Map()) shouldBe ""
    FacultyProfile.getInterestXML(Map("interest" -> List())) shouldBe ""
    FacultyProfile.getInterestXML(Map("interest" -> List("   "))) shouldBe ""
  }

  it should "render Research Interests with escaped text when non-empty" in {
    val xml = FacultyProfile.getInterestXML(
      Map("interest" -> List("Fluid Mechanics", "R&D Policy"))
    )
    xml should include("Research Interests")
    xml should include("<Description>")
    val html = renderSecondContainer(xml)
    html should include("Research Interests")
    html should include("Fluid Mechanics, R&amp;D Policy")
  }

  "getBioSketchXML" should "return empty when education and professionalBackground are empty" in {
    FacultyProfile.getBioSketchXML(Map()) shouldBe ""
  }

  it should "omit Educational Details when education is empty and professionalBackground is present" in {
    val xml = FacultyProfile.getBioSketchXML(
      Map(
        "professionalBackground" -> List(
          Map(
            "organisation" -> "IIT Roorkee",
            "position" -> "Professor",
            "startDate" -> "2020"
          )
        )
      )
    )
    xml should not include "Educational Details"
    val html = renderSecondContainer(xml)
    html should include("BioSketch")
    html should include("Professional Background")
    html should include("IIT Roorkee")
  }

  it should "omit leading and trailing commas when degree or field is missing or blank" in {
    val entries = List(
      Map("degree" -> "PhD", "field" -> ""),
      Map("degree" -> "", "field" -> "Physics"),
      Map("degree" -> "MTech", "field" -> "   "),
      Map("degree" -> "   ", "field" -> "Chemistry"),
      Map("degree" -> "BTech", "field" -> "CSE")
    )
    val xml = FacultyProfile.getBioSketchXML(Map("education" -> entries))
    xml should not include "PhD, "
    xml should not include ", Physics"
    xml should not include "MTech, "
    xml should not include ", Chemistry"
    val html = renderSecondContainer(xml)
    html should include("Educational Details")
    html should include("PhD")
    html should include("Physics")
    html should include("MTech")
    html should include("Chemistry")
    html should include("BTech, CSE")
  }

  "FacultyProfile.parseNode" should "reject missing, empty, or blank employee_id" in {
    a[CustomException] should be thrownBy FacultyProfile.parseNode(<FacultyProfile/>)
    a[CustomException] should be thrownBy FacultyProfile.parseNode(<FacultyProfile employee_id=""/>)
    a[CustomException] should be thrownBy FacultyProfile.parseNode(<FacultyProfile employee_id="   "/>)
  }
}
