package ba.sake.regenesca

import scala.meta._
import scala.meta.dialects.Scala34

class SourceMergerClassesSuite extends BaseSuite {

  val sourceMerger = SourceMerger()

  test("should add new vals and defs, leaving existing ones intact") {
    val first = source"""
package ba.sake.sharaf.petclinic.web.controllers
import ba.sake.sharaf.*, routing.*
class VetController() extends SharafController {
  val oldVal = "abc"
  override def routes = Routes {
    case GET() -> Path("vets") =>
      val pageReq = Request.current.queryParamsValidated[PageRequest]
      Response.withStatus(200)
  }
  def oldMethod: Int = ???
}
    """
    val generated = source"""
package ba.sake.sharaf.petclinic.web.controllers
import ba.sake.sharaf.*, routing.*
class VetController() extends SharafController {
  val newVal = "def"
  override def routes = Routes {
    case GET() -> Path("vets") =>
      val pageReq = Request.current.queryParamsValidated[PageRequest]
      Response.withStatus(200)
  }
  def newMethod: Int = ???
}
    """
    val expected = source"""
package ba.sake.sharaf.petclinic.web.controllers
import ba.sake.sharaf.*, routing.*
class VetController() extends SharafController {
  val oldVal = "abc"
  val newVal = "def"
  override def routes = Routes {
    case GET() -> Path("vets") =>
      val pageReq = Request.current.queryParamsValidated[PageRequest]
      Response.withStatus(200)
  }
  def oldMethod: Int = ???
  def newMethod: Int = ???
}
    """
    val result = sourceMerger.merge(first, generated)
    assertEqStructure(result, expected)
  }

  test(
    "should overwrite methods completely when mergeDefBody = false"
  ) {
    val first = source"""
package ba.sake.sharaf.petclinic.web.controllers
import ba.sake.sharaf.*, routing.*
class VetController() extends SharafController {
  def oldDef1 = {
    val x = 1
    x + x
  }
  def oldDef2 = "bbb"
}
    """
    val generated = source"""
package ba.sake.sharaf.petclinic.web.controllers
import ba.sake.sharaf.*, routing.*
class VetController() extends SharafController {
  def oldDef1 = {
    val x = 42
    x + y
  }
}
    """
    val expected = source"""
package ba.sake.sharaf.petclinic.web.controllers
import ba.sake.sharaf.*, routing.*
class VetController() extends SharafController {
  def oldDef1 = {
    val x = 42
    x + y
  }
  def oldDef2 = "bbb"
}
    """
    val result = SourceMerger(mergeDefBodies = false).merge(first, generated)
    assertEqStructure(result, expected)
  }

  test("should add a class parameter") {
    locally {
      val original = source"""  class Pet() """
      val generated = source"""  class Pet(name: String) """
      val expected = source"""  class Pet(name: String) """
      val merged = sourceMerger.merge(original, generated)
      assertEqStructure(merged, expected)
    }
    locally {
      val original = source"""  class Pet(id: Option[Long]) """
      val generated = source"""  class Pet(id: Option[Long], name: String) """
      val expected = source"""  class Pet(id: Option[Long], name: String) """
      val merged = sourceMerger.merge(original, generated)
      assertEqStructure(merged, expected)
    }
  }

  test("should add a non-default class parameter before the first param with default") {
    locally {
      val original = source""" case class Pet(id: Long, age: Int = 0, tags: List[String] = Nil) """
      val generated = source""" case class Pet(id: Long, age: Int = 0, tags: List[String] = Nil, name: String) """
      val expected = source""" case class Pet(id: Long, name: String, age: Int = 0, tags: List[String] = Nil) """
      val merged = sourceMerger.merge(original, generated)
      assertEqStructure(merged, expected)
      assertEqStructure(sourceMerger.merge(merged.parse[Source].get, generated), expected)
    }
    locally {
      // multiple new params: non-default ones before defaults (in order), default ones at the end
      val original = source""" case class Pet(id: Long, age: Int = 0) """
      val generated =
        source""" case class Pet(id: Long, age: Int = 0, name: String, nick: String = "", email: String) """
      val expected =
        source""" case class Pet(id: Long, name: String, email: String, age: Int = 0, nick: String = "") """
      val merged = sourceMerger.merge(original, generated)
      assertEqStructure(merged, expected)
    }
    locally {
      // the first param loses its default while a new param is inserted
      val original = source""" case class Pet(id: Long, age: Int = 0, size: Int = 1) """
      val generated = source""" case class Pet(id: Long, age: Int, size: Int = 1, name: String) """
      val expected = source""" case class Pet(id: Long, age: Int, name: String, size: Int = 1) """
      val merged = sourceMerger.merge(original, generated)
      assertEqStructure(merged, expected)
    }
    locally {
      // all params have defaults
      val original = source""" case class Pet(age: Int = 0) """
      val generated = source""" case class Pet(age: Int = 0, name: String) """
      val expected = source""" case class Pet(name: String, age: Int = 0) """
      val merged = sourceMerger.merge(original, generated)
      assertEqStructure(merged, expected)
    }
  }

  test("should move an existing param that got a default after the params without one") {
    val original = source""" case class Order(id: Long, items: List[String], status: String, note: Option[String]) """
    val generated =
      source""" case class Order(id: Long, status: String, items: List[String] = Nil, note: Option[String] = None) """
    val merged = sourceMerger.merge(original, generated)
    assertEqStructure(merged, generated)
    assertEqStructure(sourceMerger.merge(merged.parse[Source].get, generated), generated)
  }

  test("should match quasiquoted defs, whose token positions are relative to each tree") {
    val params = List(param"id: Long", param"limit: Option[Int] = None")
    val generated = source"""
      class Client {
        def get(..$params): String = { "get" }
        def list(): List[String] = { Nil }
      }
    """
    val original = generated.syntax.parse[Source].get
    val merged = sourceMerger.merge(original, generated)
    assertEqStructure(merged, original)
  }

  test("should update the signature of a def that is not overloaded, keeping its body") {
    val original = source"""
      class Client {
        def list(status: Option[String], tag: Option[List[String]]): Int = { 42 }
      }
    """
    val params = List(param"tag: List[String] = Nil", param"status: Option[String] = None")
    val generated = source"""
      class Client {
        def list(..$params): Long = { ??? }
      }
    """
    val expected = source"""
      class Client {
        def list(tag: List[String] = Nil, status: Option[String] = None): Long = { 42 }
      }
    """
    val merged = sourceMerger.merge(original, generated)
    assertEqStructure(merged, expected)
  }

  test("should add a class parameter list") {
    val original = source""" case class Pet(id: Option[Long]) """
    val generated = source""" case class Pet(id: Option[Long], name: String)(email: String)  """
    val merged = sourceMerger.merge(original, generated)
    assertEqStructure(merged, generated)
  }

  test("should add a modifier") {
    val original = source""" final class Pet (id: Option[Long]) """
    val generated = source""" final class  Pet private(id: Option[Long]) """
    val merged = sourceMerger.merge(original, generated)
    assertEqStructure(merged, generated)
  }

  test("should add vals and vars to an empty body") {
    checkMerge(
      "object O",
      "object O { val a = 1; var b = 1; def c = 1 }",
      "object O { val a = 1; var b = 1; def c = 1 }"
    )
    checkMerge(
      "class P(x: Int) {}",
      "class P(x: Int) { val a = 1; var b = 1; def c = 1 }",
      "class P(x: Int) { val a = 1; var b = 1; def c = 1 }"
    )
  }
}
