package transpiler

import java.io.ByteArrayOutputStream

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import transpiler.format.XMLTree
import transpiler.format.specs.dynamicComponents._
import transpiler.format.utils.{JSONConfig, SpecUtils}

class ChildValidationSpec extends AnyFlatSpec with Matchers {
  JSONConfig.createConfig("components.json")

  private def warnings(xml: String): List[String] = {
    SpecUtils.reset()
    val stderr = new ByteArrayOutputStream
    Console.withErr(stderr) {
      XMLTree.fromString(xml).generateCompleteSpec(menu = "W10=")
    }
    stderr.toString("UTF-8").linesIterator.toList
  }

  private val columns = "<FirstContainer/><SecondContainer/>"
  private val heading = """<TypographyText type="section-heading">Title</TypographyText>"""

  private def wrap(tag: String, children: String): String = {
    val start = if (tag == "BulletedList") """<BulletedList data-icon="download">""" else s"<$tag>"
    s"$start$children</$tag>"
  }

  private val examples = Seq(
    "HTML" -> "<Head/><Body/>",
    "Head" -> "<Meta/>",
    "Body" -> "<Header/><Menu/><FullWidthContainer/><Footer/>",
    "FullWidthContainer" -> "<TitleBox/><TabContainer/><BlueBasicList/><ImageAccordion/>",
    "HalfWidthContainer" -> columns,
    "FortySixtyContainer" -> columns,
    "SixtyFortyContainer" -> columns,
    "TwentyEightyContainer" -> columns,
    "EightyTwentyContainer" -> columns,
    "FirstContainer" -> "<Iframe/><NumberedCardContainer/><ContactCard/>",
    "SecondContainer" -> "<QuoteCard/><DescriptionCardContainer/><PublicationList/>",
    "FlexBox" -> "<CompleteInfoCard/><SpotlightCard/><ProfilePlaceholder/>",
    "TabContainer" -> "<Tab/>",
    "Tab" -> "Title<Content/>",
    "Content" -> s"$heading<NumberedList/><TabContainer/><Table/><Gallery/>",
    "NormalAccordion" -> s"$heading<Item/>",
    "ImageAccordion" -> s"$heading<Item><FluidImage/><Content/></Item>",
    "Item" -> s"""$heading<BulletedList data-icon="download"/><MultiButton/>""",
    "Slider" -> "<ImageCard/><SpotlightCard/><ImageDescCard/>",
    "Carousel" -> "<FluidImage/>",
    "Gallery" -> "<FluidImage/>",
    "FluidImage" -> heading,
    "Table" -> "<TableRow/>",
    "TableRow" -> "<TableHeadCell/><TableValueCell/>",
    "TableValueCell" -> "<TextLink/>",
    "BasicList" -> "<ListItem/><EventItem/>",
    "BlueBasicList" -> "<ListItem/><NoticeItem/>",
    "BulletedList" -> "<ListItem/>",
    "NumberedList" -> "<ListItem><Content/></ListItem>",
    "PublicationList" -> "<PublicationListItem/>",
    "ListItem" -> s"$heading<Content/>",
    "PublicationListItem" -> s"<TitleBar/>$heading",
    "EventItem" -> "<Info/>",
    "NoticeItem" -> s"<TitleBar/>$heading",
    "NumberedCardContainer" -> "<NumberedCard/>",
    "NumberedCard" -> "<Description/>",
    "DescriptionCardContainer" -> "<DescriptionCard/>",
    "DescriptionCard" -> s"$heading<Description/><ArrowLink/>",
    "ImageCard" -> "<Image/><Content/>",
    "ImageDescCard" -> "<Image/><Info/>",
    "SpotlightCard" -> "<Image/>",
    "TextCard" -> s"$heading<ArrowLink/>",
    "IconCard" -> s"<Icon/>$heading",
    "StatsCard" -> "<Icon/><Info/>",
    "CompleteInfoCard" -> s"<Icon/><Info/>$heading",
    "ContactCard" -> s"$heading<Icon/><SocialIconContainer/>",
    "QuoteCard" -> "<Description/><TextLink/><Icon/><Image/><Info/>",
    "FacultyCard" -> "<Image/><Info/><Description/><TextLink/>",
    "FacultyProfCard" -> "<TwentyEightyContainer/>",
    "ProfilePlaceholder" -> "<Icon/><Info/>",
    "Info" -> s"$heading<Icon/><IconTypography/><ArrowLink/><Description/>",
    "SocialIconContainer" -> "<SocialIcon/>",
    "IconTypography" -> s"<Icon/>$heading",
    "TitleBar" -> s"$heading<TextLink/><Button/>",
    "TitleBox" -> s"<Breadcrumb/>$heading",
    "Breadcrumb" -> "<Icon/><TextLink/>",
    "FloatingButton" -> "<Image/>",
    "MultiButton" -> "<Button/>",
    "Menu" -> "<FlexBox/>",
    "MenuItem" -> s"<IconTypography/><MenuItem/>$heading"
  )

  examples.foreach { case (tag, children) =>
    val invalid = if (tag == "Table") "TableValueCell" else "TableRow"

    tag should "accept its supported children and warn only for the misplaced child" in {
      warnings(wrap(tag, children)) shouldBe empty
      val messages = warnings(wrap(tag, s"$children<$invalid/>"))
      messages should have size 1
      messages.head should include(s"$tag > $invalid")
      messages.head should include("Allowed children: ")
    }
  }

  // These components normally fetch data to construct their own children.
  private val dynamic = Seq(
    new FacultyList(Nil) -> "FlexBox",
    new FacultyProfile(Nil) -> "FacultyProfCard",
    new StudentList(Nil) -> "Table",
    new AlumniList(Nil) -> "Table",
    new NoticeList(Nil) -> "BlueBasicList"
  )

  dynamic.foreach { case (parent, child) =>
    parent.componentName should "accept its generated child and reject a loose row" in {
      parent.isChildValid(XMLTree.fromString(s"<$child/>").generateCompleteSpec()) shouldBe true
      parent.isChildValid(XMLTree.fromString("<TableRow/>").generateCompleteSpec()) shouldBe false
    }
  }

  "Child validation" should "only allow names the parser can produce" in {
    val leaves = Seq(
      "ArrowLink", "Button", "Description", "Footer", "Header", "Icon", "Iframe", "Image",
      "Meta", "SocialIcon", "TableHeadCell", "TextLink", "TypographyLink", "TypographyText"
    )
    val parsed = (examples.map(_._1) ++ leaves).map { tag =>
      val tree = XMLTree.fromString(wrap(tag, ""))
      tree.generateComponentSpec(tree.rootDocumentNode, menu = "W10=")
    }
    val components = parsed ++ dynamic.map(_._1)
    val names = components.map(_.componentName).toSet
    components.foreach { parent =>
      withClue(parent.componentName) {
        parent.validChildren.filterNot(names) shouldBe empty
      }
    }
  }

  it should "accept the website group generated for a faculty profile" in {
    val profile = FacultyProfile.getProfileXMLString(
      imageSrc = "/photo.jpg",
      interests = "Materials",
      fullName = "Test Faculty",
      designation = "Professor",
      email = "faculty@example.org",
      phone = "123",
      website = "https://example.org",
      resume = "/resume.pdf"
    )
    warnings(profile) shouldBe empty
  }

  it should "identify each offending sibling and list the allowed children" in {
    val xml = "<Body><Table><Image/><TableRow/><Image/></Table></Body>"
    warnings(xml) shouldEqual List(1, 2).map { index =>
      s"Warning: Body > Table > Image[$index]: <Image> is not allowed in <Table>. Allowed children: TableRow"
    }
  }

  it should "catch children discarded by leaf parsers without treating text as a child" in {
    warnings("<Body><Description>Text<Image/></Description></Body>") shouldEqual List(
      "Warning: Body > Description > Image: <Image> is not allowed in <Description>. Allowed children: none"
    )
  }
}
