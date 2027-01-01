package transpiler.format.utils

import scala.io.Source

import org.json4s._
import org.json4s.jackson.JsonMethods._
import transpiler.format.CustomException

object JSONConfig {

  private var configMap: Map[String, Any] = Map()

  // The file the config was read from, as it was given, so an error can say where to look.
  private var configFile: String = "components.json"

  def jsonStrToMap(jsonStr: String): Map[String, Any] = {
    implicit val formats = org.json4s.DefaultFormats

    parse(jsonStr).extract[Map[String, Any]]
  }

  def createConfig(fileName: String): Unit = {

    val fileContents = Source.fromFile(fileName, "UTF-8").getLines.mkString

    configMap = jsonStrToMap(fileContents)
    configFile = fileName

  }

  // A server's components.json is kept by hand, so a missing entry is named with its file.
  private def entry(name: String): Map[String, Any] =
    configMap.get(name) match {
      case Some(value) => asMapStr(value)
      case None        => throw CustomException(s"""$configFile has no entry for "$name"""")
    }

  private def libraryConfig: Map[String, Any] = entry("LibraryConfig")

  private def missingLibraryKey(key: String): CustomException =
    CustomException(s"""$configFile has no "$key" in "LibraryConfig"""")

  private def libraryValue(key: String): String =
    getListStr(libraryConfig, key).headOption.getOrElse(throw missingLibraryKey(key))

  def getCSSClasses(component: String): List[String] = {
    var componentMap = entry(component)

    var cssClasses = getListStr(componentMap, "css_classes")

    cssClasses match {
      case cssList: List[String] => cssList
      case _ => throw CustomException("Problem in CSS Class list")
    }

  }

  def getLibraryConfig(key: String): String = libraryValue(key)

  // Empty when the key is missing, for settings an older components.json may not have.
  def getOptionalLibraryConfig(key: String): String =
    getListStr(libraryConfig, key).headOption.getOrElse("").trim

  def getLibraryConfigMap(key: String): Map[String, Any] =
    asMapStr(libraryConfig.getOrElse(key, throw missingLibraryKey(key)))

  def getLibraryJSConfig(): String = libraryValue("js_host")

  def getLibraryCSSConfig(): String = libraryValue("css_host")

  def getJsFiles(component: String): Set[String] = {
    var componentMap = entry(component)

    var cssClasses = getListStr(componentMap, "js_files")

    cssClasses match {
      case cssList: List[String] => cssList.toSet
      case _                     => Set()
    }

  }

  def getCSSFiles(component: String): List[String] = {
    var componentMap = entry(component)

    var cssClasses = getListStr(componentMap, "css_files")

    cssClasses match {
      case cssList: List[String] => cssList
      case _                     => List()
    }

  }

  def getPossibleChildren(component: String): List[String] = {
    var componentMap = entry(component)

    var possibleChildren = getListStr(componentMap, "possible_children")

    possibleChildren match {
      case childrenList: List[String] => childrenList
      case _ => throw CustomException("Problem in CSS Children List")
    }
  }

  // TODO: Maybe add scala type reflection to deal with possible erasure bugs? Or too much work :p
  private def asMap(src: Any): Map[Any, Any] = {
    src match {
      case srcMap: Map[Any, Any] @unchecked =>
        srcMap
      case unknown =>
        throw CustomException("Error parsing Config JSON")
    }
  }

  private def asMapStr(src: Any): Map[String, Any] =
    anyMapToStrMap(asMap(src))

  private def asMapStrStr(src: Any, path: List[String]): Map[String, String] =
    anyMapToStrStrMap(asMap(src, path))

  private def anyMapToStrMap(
      anyMap: Map[Any, Any]
  ): Map[String, Any] = {
    anyMap.map { case (key, value) =>
      val keyStr = asStr(key)
      keyStr -> value
    }
  }
  private def anyMapToStrStrMap(anyMap: Map[Any, Any]): Map[String, String] = {
    anyMap.map { case (key, value) =>
      val keyStr = asStr(key)
      val valueStr = asStr(value)
      keyStr -> valueStr
    }
  }

  private def asStr(src: Any): String = {
    src match {
      case str: String =>
        str
      case n: Int =>
        n.toString
      case n: Long =>
        n.toString
      case n: Double =>
        n.toString
      case n: Boolean =>
        n.toString
      case _ =>
        throw CustomException("Error Parsing key in Config")
    }
  }

  private def getListStr(
      src: Map[String, Any],
      field: String
  ): List[String] = {
    src.get(field) match {
      case Some(srcList: List[Any]) =>
        srcList.zipWithIndex.map { case (element, idx) =>
          asStr(element)
        }
      case Some(singleObject: String) =>
        List(singleObject)
      case None =>
        List()
      case unknown =>
        throw CustomException("Problem getting css class list")
    }
  }

}
