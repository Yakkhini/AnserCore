/* SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 * SPDX-License-Identifier: MulanPSL-2.0
 * Based on XSCache utility FileRegisters.scala; generated files remain in the
 * caller's target directory. No mutable state from this helper enters RTL.
 */
package anserl2.debug

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable

object FileRegisters {
  private val files                                                     = mutable.LinkedHashMap.empty[String, () => String]
  def add(filename: String, contents: => String): Unit                  = files.update(filename, () => contents)
  def write(fileDir: String = "./build", filePrefix: String = ""): Unit = {
    Files.createDirectories(Paths.get(fileDir))
    files.foreach { case (filename, contents) =>
      Files.write(Paths.get(fileDir, filePrefix + filename), contents().getBytes(StandardCharsets.UTF_8))
    }
  }
}
