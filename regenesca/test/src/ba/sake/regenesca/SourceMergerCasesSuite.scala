package ba.sake.regenesca

import scala.meta._
import scala.meta.dialects.Scala34

class SourceMergerCasesSuite extends BaseSuite {


  val sourceMerger = SourceMerger()

  test("should add new cases to partial function") {
    val first = source"""
package ba.sake.sharaf.petclinic.web.controllers
import ba.sake.sharaf.*, routing.*
class VetController() extends SharafController {
  override def routes = Routes {
      case GET() -> Path("vets") =>
        val pageReq = Request.current.queryParamsValidated[PageRequest]
        Response.withStatus(200).withBody("whatever")
  }
}
    """
    val generated = source"""
package ba.sake.sharaf.petclinic.web.controllers
import ba.sake.sharaf.*, routing.*
class VetController() extends SharafController {
  override def routes = Routes {
    case GET() -> Path("vets") =>
      val pageReq = Request.current.queryParamsValidated[NewQP]
      Response.withStatus(200)
    case GET() -> Path("newroute") =>
      val pageReq = Request.current.queryParamsValidated[PageRequest]
      Response.withStatus(200)
  }
}
    """
    val expected = source"""
package ba.sake.sharaf.petclinic.web.controllers
import ba.sake.sharaf.*, routing.*
class VetController() extends SharafController {
  override def routes = Routes {
    case GET() -> Path("vets") =>
      val pageReq = Request.current.queryParamsValidated[NewQP]
      Response.withStatus(200).withBody("whatever") // old expr should be preserved!
    case GET() -> Path("newroute") =>
      val pageReq = Request.current.queryParamsValidated[PageRequest]
      Response.withStatus(200)
  }
}
    """
    val result = sourceMerger.merge(first, generated)
    assertEqStructure(result, expected)
  }

  test("should match cases with the same pattern by their guards") {
    checkMerge(
      "def f = route { case x if a => mine(1); case x => mine(2) }",
      "def f = route { case x if a => gen(1); case x if b => gen(3); case x => gen(2) }",
      "def f = route { case x if a => mine(1); case x if b => gen(3); case x => mine(2) }"
    )
    checkMerge(
      "def f = route { case x if mine => mine(1) }",
      "def f = route { case x => gen(1) }",
      "def f = route { case x if mine => mine(1) }"
    )
  }

  test("should add new cases before a catch-all") {
    checkMerge(
      "def f = route { case A => mine(1); case _ => mine(2) }",
      "def f = route { case A => gen(1); case B => gen(3); case _ => gen(2) }",
      "def f = route { case A => mine(1); case B => gen(3); case _ => mine(2) }"
    )
    checkMerge(
      "def f = route { case A => mine(1); case other => mine(2) }",
      "def f = route { case A => gen(1); case B => gen(3) }",
      "def f = route { case A => mine(1); case B => gen(3); case other => mine(2) }"
    )
  }
}
