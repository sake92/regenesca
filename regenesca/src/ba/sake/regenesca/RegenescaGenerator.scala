package ba.sake.regenesca

import java.nio.file._
import scala.meta._

class RegenescaGenerator(merger: SourceMerger)(implicit dialect: Dialect) {

  def generate(generatedFileSources: Seq[GeneratedFileSource]): Unit =
    generatedFileSources.foreach { generatedFileSource =>
      val filePath = generatedFileSource.file
      Files.createDirectories(filePath.getParent)
      if (Files.exists(filePath)) {
        val fileSource = readFileSource(filePath)
        val regeneratedFileSource =
          try merger.merge(fileSource, generatedFileSource.source)
          catch {
            case e: IllegalArgumentException =>
              val reason = e.getMessage.stripPrefix("[regenesca] ")
              throw new IllegalArgumentException(s"[regenesca] Can't merge $filePath: $reason", e)
          }
        Files.writeString(filePath, withTrailingNewline(regeneratedFileSource))
      } else {
        Files.writeString(filePath, withTrailingNewline(ForComprehensionPrinter.syntax(generatedFileSource.source)))
      }
    }

  // POSIX text files end with a newline; git and many editors flag the last line otherwise
  private def withTrailingNewline(text: String): String =
    if (text.endsWith("\n")) text else text + "\n"

  private def readFileSource(filePath: Path): Source = {
    val bytes = Files.readAllBytes(filePath)
    val text = new String(bytes, "UTF-8")
    val input = Input.VirtualFile(filePath.toString, text)
    input.parse[Source].get
  }
}

object RegenescaGenerator {
  def apply(merger: SourceMerger)(implicit dialect: Dialect): RegenescaGenerator =
    new RegenescaGenerator(merger)
}
