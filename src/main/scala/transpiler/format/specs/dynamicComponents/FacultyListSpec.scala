package transpiler.format.specs.dynamicComponents

import java.util.Locale
import scala.xml
import transpiler.format.specs.{ParentNodeComponent, Component}
import transpiler.format.types.FacultyListType
import transpiler.format.types._
import transpiler.format.XMLTree
import transpiler.format.utils.{JSONConfig => config, SpecUtils => utils}
import transpiler.format.utils.HtmlSafe
import transpiler.format.CustomException

class FacultyList(children: Seq[Component])
    extends ParentNodeComponent(children) {

  override def componentName = "FacultyList"

  override def validChildren: Seq[String] =
    Seq("FullWidthContainer", "TitleBar")

  override def rawType: Option[RawType] = Some(
    new FacultyListType(getCSSClasses(config.getCSSClasses(componentName)))
  )
}

object FacultyList {

  private def parseFlag(
      xmlNode: xml.Node,
      name: String,
      default: Boolean
  ): Boolean = {
    val raw = utils.getAttrib(xmlNode, name)
    raw.trim.toLowerCase(Locale.ROOT) match {
      case "true"  => true
      case "false" => false
      case ""      => default
      case _ =>
        throw CustomException(
          s"Invalid value '$raw' for $name in FacultyList (expected true or false)"
        )
    }
  }

  private def renderSection(
      heading: Option[String],
      faculty: List[Any],
      showDescription: Boolean
  ): Seq[ParentNodeComponent] = {
    if (faculty.isEmpty) {
      return Seq.empty
    }
    val titleBar = heading.map { title =>
      XMLTree
        .fromString(
          s"""
        <TitleBar>
            <TypographyText type="section-heading">
                $title
            </TypographyText>
        </TitleBar>
        """
        )
        .generateCompleteSpec()
    }
    val flexBox = XMLTree
      .fromString(
        s"""
        <FlexBox>
            ${facultyXMLString(faculty, showDescription)}
        </FlexBox>
        """
      )
      .generateCompleteSpec()
    titleBar.toSeq :+ flexBox
  }

  def parseNode(
      xmlNode: xml.Node
  ): FacultyList = {

    val deptCode: String = utils.getAttrib(xmlNode, "department_code") match {
      case ""   => throw CustomException("Dept code missing in Faculty List")
      case code => code
    }

    val show_active_faculty: Boolean =
      parseFlag(xmlNode, "show_active_faculty", default = true)
    // weather to show or not the retired faculties. (by default true)
    val show_retired_faculty: Boolean =
      parseFlag(xmlNode, "show_retired_faculty", default = true)
    val show_ex_faculty: Boolean =
      parseFlag(xmlNode, "show_ex_faculty", default = false)
    val show_adjunct_faculty: Boolean =
      parseFlag(xmlNode, "show_adjunct_faculty", default = false)
    val show_visiting_faculty: Boolean =
      parseFlag(xmlNode, "show_visiting_faculty", default = false)
    val show_professor_of_practice: Boolean =
      parseFlag(xmlNode, "show_professor_of_practice", default = false)
    val show_description: Boolean =
      parseFlag(xmlNode, "show_description", default = true)
    val response: Map[String, Any] =
      utils.getDataFromApi(
        s"faculty_list/",
        Map("dept_code" -> deptCode),
        "omniport"
      )
    val activeFaculty = utils.getListFromResponse(response, "activeFaculty")
    val retiredFaculty = utils.getListFromResponse(response, "retiredFaculty")
    val exFaculty = utils.getListFromResponse(response, "exFaculty")
    val adjunctFaculty=utils.getListFromResponse(response,"adjunctFaculty")
    val professorOfPractice=utils.getListFromResponse(response,"professorOfPractice")
    val visitingFaculty=utils.getListFromResponse(response,"visitingFaculty")

    val sections = Seq(
      (show_active_faculty, None, activeFaculty),
      (show_retired_faculty, Some("Retired Faculty"), retiredFaculty),
      (show_ex_faculty, Some("Ex Faculty"), exFaculty),
      (show_adjunct_faculty, Some("Adjunct Faculty"), adjunctFaculty),
      (show_visiting_faculty, Some("Visiting Faculty"), visitingFaculty),
      (show_professor_of_practice, Some("Professor Of Practice"), professorOfPractice)
    )
    val children: Seq[ParentNodeComponent] = sections.flatMap {
      case (enabled, heading, faculty) if enabled =>
        renderSection(heading, faculty, show_description)
      case _ => Seq.empty
    }

    return new FacultyList(children)
  }
  def getDataForCard(
      jsonResult: Map[String, Any]
  ): Array[String] = {
    val displayPicture =
      utils.getStringFromResponse(jsonResult, "displayPicture")
    val name = utils.getStringFromResponse(jsonResult, "fullName")
    val contactMap = utils.getMapFromAny(
      utils.getMapFromResponse(jsonResult, "contactInformation")
    )
    val email =
      utils
        .getStringFromResponse(contactMap, "instituteWebmailAddress")
        .replace("@", "[at]")
    val address = utils.getStringFromResponse(jsonResult, "address")
    val phone = getPhoneNumber(contactMap)
    val designation = utils.getStringFromResponse(jsonResult, "designation")
    val profileLink =
      utils
        .getStringFromResponse(jsonResult, "profileLink")
        .replaceAll("%3D", "=")

    val interests: String = getFacultyInterests(
      utils.getListFromResponse(jsonResult, "interest")
    )

    return Array(
      displayPicture,
      name,
      designation,
      profileLink,
      email,
      address,
      phone,
      interests
    )
  }

  def getPhoneNumber(
      contact: Map[String, Any]
  ): String = {
    val primary_ph = utils.getStringFromResponse(contact, "primaryPhoneNumber")
    primary_ph match {
      case "" => utils.getStringFromResponse(contact, "secondaryPhoneNumber")
      case _  => primary_ph
    }
  }

  def getFacultyInterests(
      interests: List[Any]
  ): String = {
    return HtmlSafe.text(interests.mkString(", "))
  }

  def getEmailString(email: String): String = {
    if (email != "") {
      return s"""<TypographyText type="intro-text">${email}</TypographyText>
               <Icon data-icon="email"></Icon>"""
    }
    return "";

  }

  def getLocationString(location: String): String = {
    if (location != "") {
      val unbrokenLocation =
        location.replaceAll("""(?i)\b(IIT)\s+(Roorkee)\b""", "$1&#160;$2")
      return s"""<TypographyText type="intro-text">${unbrokenLocation}</TypographyText>
               <Icon data-icon="location"></Icon>"""
    }
    return "";

  }

  def getContactString(phone: String): String = {
    if (phone != "") {
      return s"""<TypographyText type="intro-text">${phone}</TypographyText>
               <Icon data-icon="phone"></Icon>"""
    }

    return "";
  }

  def facultyCardXMLTemplate(
      data: Array[String],
      showDescription: Boolean = true
  ): String = {
    val xmlString = new StringBuilder

    xmlString.append(s"""<FacultyCard>
        <Image src="https://channeli.in/${data(0)}"></Image>
        <Info>
            <TypographyText type="intro-text">${data(1)}</TypographyText>
            <TypographyText type="intro-text-light">
            ${data(2)}</TypographyText>""")

    xmlString.append(getEmailString(data(4)));
    xmlString.append(getLocationString(data(5)));
    xmlString.append(getContactString(data(6)));

    val description =
      if (showDescription) s"<Description>${data(7)}</Description>" else ""
    xmlString.append(
      s"""</Info>
           $description
           <TextLink link="${data(3)}">READ MORE</TextLink>
           </FacultyCard>"""
    )

    return xmlString.result()
  }
  def facultyXMLString(
      list: List[Any],
      showDescription: Boolean = true
  ): StringBuilder = {
    var xmlString: StringBuilder = new StringBuilder

    def lastName(fullName: String): String =
    fullName.trim.split("\\s+").lastOption.getOrElse("").toLowerCase
    val sortedList = list
      .map(faculty =>
        (
          lastName(utils.getStringFromResponse(utils.getMapFromAny(faculty), "fullName")),

          faculty
        )
      )
      .sortBy(_._1)
      .map(_._2)

    sortedList.foreach { faculty =>
      {
        var facMap = utils.getMapFromAny(faculty)
        val cardData: Array[String] = getDataForCard(facMap)
        xmlString.append(facultyCardXMLTemplate(cardData, showDescription))
      }
    }
    xmlString
  }
}
