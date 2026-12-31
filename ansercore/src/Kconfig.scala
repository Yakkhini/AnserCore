// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore

import java.nio.file.{Files, Paths}
import java.util.Properties
import scala.util.Using

/** Shared hardware settings resolved by Kconfig before elaboration. */
object Kconfig {
  private val settings = new Properties
  Using.resource(Files.newInputStream(Paths.get("out/rtl.config")))(stream => settings.load(stream))

  // Kconfig hex values may omit the 0x prefix.
  private def address(key: String): Long =
    java.lang.Long.parseLong(settings.getProperty(key).stripPrefix("0x").stripPrefix("0X"), 16)

  val softBackend    = settings.getProperty("CONFIG_SOFT_BACKEND") == "y"
  val paBits         = settings.getProperty("CONFIG_PA_BITS").toInt
  val svMode         = settings.getProperty("CONFIG_SV_MODE").toInt
  val pmpEntries     = settings.getProperty("CONFIG_PMP_ENTRIES").toInt
  val cachelineBytes = settings.getProperty("CONFIG_CACHELINE_BYTES").toInt
  val ramBase        = address("CONFIG_SOC_RAM_BASE")
  val resetPC        = address("CONFIG_SOC_RESET_PC")
}
