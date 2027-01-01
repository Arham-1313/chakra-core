package transpiler

import java.nio.charset.StandardCharsets.UTF_8
import java.util.Base64

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import transpiler.format.XMLTree
import transpiler.format.utils.{
  JSONConfig,
  SpecUtils,
  StringLanguageOutputWriter => ioWriter
}

class MenuVisibilitySpec extends AnyFlatSpec with Matchers {

  JSONConfig.createConfig("components.json")

  private def renderJson(payload: String): String = {
    val encoded = Base64.getEncoder.encodeToString(payload.getBytes(UTF_8))
    ioWriter.clear()
    SpecUtils.reset()
    val menu = XMLTree.fromString("<Menu></Menu>").generateCompleteSpec(encoded)
    menu.rawType.foreach(_.write(menu))
    ioWriter.result
  }

  private def count(haystack: String, needle: String): Int =
    haystack.sliding(needle.length).count(_ == needle)

  "Menu" should "render top-level leaf items without a dropdown icon or submenu list" in {
    val html = renderJson("""[{"Academics": {"link": "/academics.html", "hidden": "False"}}]""")
    html should include("Academics")
    html should not include "data-icon=\"dropdown\""
    html should not include "icon-typography"
    html should not include "<ul>"
  }

  it should "treat empty and null sub_menu values as leaf items" in {
    val html = renderJson(
      """[
        {"Empty": {"link": "/empty", "hidden": "False", "sub_menu": []}},
        {"NullSub": {"link": "/null", "hidden": false, "sub_menu": null}}
      ]"""
    )
    html should include("Empty")
    html should include("NullSub")
    html should not include "data-icon=\"dropdown\""
    html should not include "<ul>"
  }

  it should "render a dropdown icon only on parents with visible submenu children" in {
    val html = renderJson(
      """[{"Institute": {"link": "#", "hidden": "False", "sub_menu": [
        {"Newsroom": {"link": "/newsroom.html"}},
        {"Gallery": {"link": "/gallery.html", "hidden": "False"}}
      ]}}]"""
    )
    count(html, "data-icon=\"dropdown\"") shouldEqual 1
    count(html, "<ul>") shouldEqual 1
    html should include("Newsroom")
    html should include("Gallery")
  }

  it should "omit hidden submenu entries while keeping visible siblings and parent dropdown" in {
    val html = renderJson(
      """[{"Institute": {"link": "#", "hidden": "False", "sub_menu": [
        {"Visible": {"link": "/visible"}},
        {"HiddenTitle": {"link": "/h1", "hidden": "True"}},
        {"HiddenBool": {"link": "/h2", "hidden": true}},
        {"HiddenUpper": {"link": "/h3", "hidden": "TRUE"}}
      ]}}]"""
    )
    html should include("Visible")
    html should not include "HiddenTitle"
    html should not include "HiddenBool"
    html should not include "HiddenUpper"
    count(html, "data-icon=\"dropdown\"") shouldEqual 1
    count(html, "<ul>") shouldEqual 1
  }

  it should "drop the dropdown icon and list when every submenu entry is hidden" in {
    val html = renderJson(
      """[{"Institute": {"link": "#", "hidden": "False", "sub_menu": [
        {"HiddenA": {"link": "/a", "hidden": "True"}},
        {"HiddenB": {"link": "/b", "hidden": true}}
      ]}}]"""
    )
    html should include("Institute")
    html should not include "HiddenA"
    html should not include "HiddenB"
    html should not include "data-icon=\"dropdown\""
    html should not include "<ul>"
  }

  it should "filter hidden nodes and update dropdown icons across nested submenu levels" in {
    val hiddenMid = renderJson(
      """[{"Top": {"link": "#", "sub_menu": [
        {"Mid": {"link": "/mid", "hidden": true, "sub_menu": [
          {"Leaf": {"link": "/leaf", "hidden": false}}
        ]}}
      ]}}]"""
    )
    hiddenMid should include("Top")
    hiddenMid should not include "Mid"
    hiddenMid should not include "Leaf"
    hiddenMid should not include "data-icon=\"dropdown\""
    hiddenMid should not include "<ul>"

    val emptiedMid = renderJson(
      """[{"Top": {"link": "#", "sub_menu": [
        {"Mid": {"link": "/mid", "hidden": false, "sub_menu": [
          {"HiddenLeaf": {"link": "/leaf", "hidden": "True"}}
        ]}}
      ]}}]"""
    )
    emptiedMid should include("Top")
    emptiedMid should include("Mid")
    emptiedMid should not include "HiddenLeaf"
    count(emptiedMid, "data-icon=\"dropdown\"") shouldEqual 1
    count(emptiedMid, "<ul>") shouldEqual 1
  }

  it should "accept missing, empty, null, boolean, and mixed-case hidden values without MatchError" in {
    val html = renderJson(
      """[
        {"Missing": {"link": "/missing"}},
        {"Blank": {"link": "/blank", "hidden": ""}},
        {"NullVal": {"link": "/null", "hidden": null}},
        {"BoolFalse": {"link": "/bf", "hidden": false}},
        {"BoolTrue": {"link": "/bt", "hidden": true}},
        {"LowerTrue": {"link": "/lt", "hidden": "true"}},
        {"UpperFalse": {"link": "/uf", "hidden": "FALSE"}},
        {"PaddedTrue": {"link": "/pt", "hidden": " True "}},
        {"Parent": {"link": "#", "sub_menu": [
          {"SubMissing": {"link": "/sm"}},
          {"SubBlank": {"link": "/sb", "hidden": ""}},
          {"SubNull": {"link": "/sn", "hidden": null}},
          {"SubFalse": {"link": "/sf", "hidden": false}},
          {"SubTrue": {"link": "/st", "hidden": true}},
          {"SubMixed": {"link": "/smx", "hidden": " tRuE "}}
        ]}}
      ]"""
    )
    Seq("Missing", "Blank", "NullVal", "BoolFalse", "UpperFalse", "Parent", "SubMissing", "SubBlank", "SubNull", "SubFalse")
      .foreach(label => html should include(label))
    Seq("BoolTrue", "LowerTrue", "PaddedTrue", "SubTrue", "SubMixed")
      .foreach(label => html should not include label)
  }
}
