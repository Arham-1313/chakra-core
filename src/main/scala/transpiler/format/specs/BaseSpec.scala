package transpiler.format.specs

import transpiler.format.PageLocation
import transpiler.format.types._

/* A trait representing all components */
abstract class Component(innerText: String, inverted: Boolean = false) {
  // Set while the page is parsed. A component built by hand has none.
  var location: Option[PageLocation] = None
  def locatedAt(place: Option[PageLocation]): this.type = {
    location = place
    this
  }
  def componentName: String
  def validChildren: Seq[String]
  def isChildValid(child: Component): Boolean = validChildren.contains(child.componentName)

  def rawType: Option[RawType]
  def getInnerText: String = innerText
  def getCSSClasses(confCSSClasses: List[String]): List[String] = {
    if (inverted)
      return confCSSClasses ++ List("inverted")
    else
      return confCSSClasses
  }
}

/* This abstrace class represents every component which can possibly have a child */
abstract class ParentNodeComponent(
    children: Seq[Component],
    innerText: String = "",
    inverted: Boolean = false
) extends Component(innerText, inverted) {

  def getChildren: Seq[Component] = children

  def isChildrenValid(): Boolean = children.forall(isChildValid)
}

abstract class LeafNodeComponent(
    innerText: String = "",
    inverted: Boolean = false
) extends Component(innerText, inverted) {
  final def validChildren: Seq[String] = Seq.empty
}
