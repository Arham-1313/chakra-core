package transpiler.format.types

import transpiler.format.specs.{Component, ParentNodeComponent, TextLink}
import transpiler.format.utils.{StringLanguageOutputWriter => ioWriter}
import transpiler.format.utils.HtmlSafe

// The WAI-ARIA breadcrumb pattern: a labelled navigation landmark whose last link is the current page.
class BreadcrumbType(cssClasses: List[String]) extends RawType(cssClasses) {

  // The landmark is a role on the div, not a nav tag: the library spaces a FlexBox's div children.
  override def writeHeader(component: Component): Unit =
    ioWriter.puts(
      s"""<$htmlTag class="${HtmlSafe.classAttr(cssClasses)}" role="navigation" aria-label="Breadcrumb">"""
    )

  override def writeBody(component: Component): Unit = component match {
    case breadcrumb: ParentNodeComponent =>
      val children = breadcrumb.getChildren
      val lastLink = children.lastIndexWhere(_.isInstanceOf[TextLink])
      children.zipWithIndex.foreach {
        case (link, index) if index == lastLink =>
          RawType.writeWith(link) {
            case linkType: SimpleLinkType => linkType.writeCurrentPage(link)
            case other                    => other.write(link)
          }
        case (child, _) => writeChild(child)
      }
    case other => unexpected(other)
  }
}
