package ba.sake.regenesca

import java.nio.file.Files
import scala.meta._
import scala.meta.dialects.Scala34

class RegenescaGeneratorErrorsSuite extends BaseSuite {

  test("should tell which file can't be merged, and leave it as it is") {
    val directory = Files.createTempDirectory("regenesca-errors-")
    val file = directory.resolve("O.scala")
    val original = "object O {\n  // regenesca: kep\n  val a = 1\n}\n"
    val generated = source"object O { val a = 2 }"

    try {
      Files.writeString(file, original)
      val e = intercept[IllegalArgumentException] {
        RegenescaGenerator(SourceMerger()).generate(Seq(GeneratedFileSource(file, generated)))
      }
      assertEquals(
        e.getMessage,
        s"[regenesca] Can't merge $file: unknown directive 'kep' at line 2, expected 'regenesca: keep'"
      )
      assertEquals(Files.readString(file), original)
    } finally {
      Files.deleteIfExists(file)
      Files.deleteIfExists(directory)
    }
  }
}
