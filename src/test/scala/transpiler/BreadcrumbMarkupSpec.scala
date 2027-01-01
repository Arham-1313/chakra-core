package transpiler

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import transpiler.format.XMLTree
import transpiler.format.utils.{StringLanguageOutputWriter => ioWriter, JSONConfig, SpecUtils}

class BreadcrumbMarkupSpec extends AnyFlatSpec with Matchers {

  JSONConfig.createConfig("components.json")

  private val home = """<TextLink link="/">Home</TextLink>"""
  private val academics = """<TextLink link="/academics.html">Academics</TextLink>"""
  private val arrow = """<Icon icon="right_arrow_breadcrumb"/>"""

  private def render(body: String): String = {
    ioWriter.clear()
    SpecUtils.reset()
    Main.render(
      XMLTree.fromString(s"""<HTML><Head title="t"/><Body>$body</Body></HTML>""").generateCompleteSpec()
    )
  }

  private val opening = """<div class="ui breadcrumb" role="navigation" aria-label="Breadcrumb">"""

  // The breadcrumb from its opening tag to the closing tag at the same indent, on one line.
  private def breadcrumbOf(html: String): String = {
    val lines = html.linesIterator.toSeq
    val starts = lines.indices.filter(index => lines(index).trim.startsWith("""<div class="ui breadcrumb""""))
    starts should have size 1
    val indent = lines(starts.head).takeWhile(_.isWhitespace)
    val end = lines.indexWhere(_ == indent + "</div>", starts.head)
    end should be > starts.head
    lines.slice(starts.head, end + 1).map(_.trim).mkString
  }

  private def anchors(html: String): Seq[String] = """<a [^>]*>""".r.findAllIn(html).toSeq

  "A Breadcrumb" should "be a navigation landmark labelled Breadcrumb, with its last link as the current page" in {
    val html = render(s"<FlexBox><Breadcrumb>$home$academics</Breadcrumb></FlexBox>")

    breadcrumbOf(html) shouldEqual
      opening +
      """<div class="ui link"><a href="/" class="link-content">Home</a></div>""" +
      """<div class="ui link"><a href="/academics.html" class="link-content" aria-current="page">Academics</a></div>""" +
      "</div>"
    html should not include """<div class="ui breadcrumb">"""
  }

  it should "mark the last link, not the icon after it, and keep the icons where they were" in {
    val crumbs = breadcrumbOf(render(s"<FlexBox><Breadcrumb>$home$arrow$academics$arrow</Breadcrumb></FlexBox>"))

    anchors(crumbs) shouldEqual Seq(
      """<a href="/" class="link-content">""",
      """<a href="/academics.html" class="link-content" aria-current="page">"""
    )
    val parts = """<div class="ui link">|<img [^>]*>""".r.findAllIn(crumbs).map(_.take(4)).toSeq
    parts shouldEqual Seq("<div", "<img", "<div", "<img")
    "aria-current".r.findAllIn(crumbs) should have size 1
  }

  it should "mark its only link" in {
    val crumbs = breadcrumbOf(render(s"<FlexBox><Breadcrumb>$home</Breadcrumb></FlexBox>"))

    anchors(crumbs) shouldEqual Seq("""<a href="/" class="link-content" aria-current="page">""")
  }

  it should "still be a labelled landmark when it has no link" in {
    breadcrumbOf(render("<FlexBox><Breadcrumb/></FlexBox>")) shouldEqual opening + "</div>"
    val onlyIcon = breadcrumbOf(render(s"<FlexBox><Breadcrumb>$arrow</Breadcrumb></FlexBox>"))
    onlyIcon should not include "aria-current"
  }

  it should "be the same inside a TitleBox" in {
    val title = """<TypographyText type="intro-text">Academics</TypographyText>"""
    val crumbs = breadcrumbOf(render(s"<TitleBox><Breadcrumb>$home$arrow$academics</Breadcrumb>$title</TitleBox>"))

    crumbs should startWith(opening)
    anchors(crumbs).last shouldEqual """<a href="/academics.html" class="link-content" aria-current="page">"""
  }

  it should "keep a link's own classes and escape its address" in {
    val blue = """<TextLink link="/a?b=1&amp;c=2" blue="true">Blue</TextLink>"""
    val crumbs = breadcrumbOf(render(s"<FlexBox><Breadcrumb>$home$blue</Breadcrumb></FlexBox>"))

    crumbs should include("""<a href="/a?b=1&amp;c=2" class="link-content" aria-current="page">Blue</a>""")
  }

  "A TextLink outside a breadcrumb" should "not be marked as the current page" in {
    val html = render(s"<FlexBox>$home$academics</FlexBox><FlexBox><Breadcrumb>$home</Breadcrumb></FlexBox>")

    "aria-current".r.findAllIn(html) should have size 1
    html should include("""<a href="/academics.html" class="link-content">""")
  }
}
