/*
 * SPDX-FileCopyrightText: 2020-2021 Institute of Computing Technology, Chinese Academy of Sciences
 * SPDX-FileCopyrightText: 2020-2021 Peng Cheng Laboratory
 * SPDX-License-Identifier: MulanPSL-2.0
 *
 * Record/Vec flattening and the public table/file-generation API follow
 * XSCache utility@eb8e12b ChiselDB.scala. The standalone backend uses checked
 * prepared SQLite statements and has no Rocket/PerfCCT dependency.
 */
package anserl2.debug

import chisel3._
import chisel3.experimental.StringParam
import chisel3.util._

import scala.collection.mutable

/** Optional observation-only DPI/SQLite output. No writer has a hardware output. */
object ChiselDB {
  private var enabled = false
  private val tables  = mutable.LinkedHashMap.empty[String, Table[_ <: Record]]

  def init(enable: Boolean): Unit = {
    enabled = enable
    tables.clear()
  }
  def isEnabled: Boolean          = enabled

  private[debug] def identifier(name: String): String = {
    require(name.matches("[A-Za-z_][A-Za-z0-9_]*"), s"invalid ChiselDB identifier: $name")
    name
  }
  private[debug] def cString(value: String): String   =
    "\"" + value.replace("\\", "\\\\").replace("\"", "\\\"").replace("\n", "\\n") + "\""

  private[debug] case class Column(name: String, port: String, width: Int, low: Int, bits: Int, signed: Boolean) {
    def expression: String = {
      val slice = if (width == bits) port else s"$port[${low + bits - 1}:$low]"
      if (signed) s"64'($$signed($slice))" else s"64'($slice)"
    }
  }
  private[debug] def columns(data: Data, prefix: String = ""): Seq[Column] = data match {
    case r: Record =>
      r.elements.toSeq.flatMap { case (name, field) =>
        columns(field, if (prefix.isEmpty) name else s"${prefix}_$name")
      }
    case v: Vec[_] => v.zipWithIndex.flatMap { case (field, i) => columns(field, s"${prefix}_$i") }.toSeq
    case leaf      =>
      val width = leaf.getWidth
      require(width >= 0, s"unknown ChiselDB width: $prefix")
      identifier(prefix)
      (0 until width by 64).map { low =>
        Column(
          if (width <= 64) prefix else s"${prefix}_${low / 64}",
          s"data_$prefix",
          width,
          low,
          math.min(64, width - low),
          leaf.isInstanceOf[SInt] && width <= 64,
        )
      }
  }

  def createTable[T <: Record](name: String, hw: T, basicDB: Boolean = false): Table[T] = {
    identifier(name)
    val schema = columns(hw)
    require(
      schema.nonEmpty && schema.map(_.name).distinct.size == schema.size,
      s"empty or colliding ChiselDB fields in $name",
    )
    // Disabled observations have no generated backend or shared schema. Unit
    // tests may elaborate independent parameterizations in the same JVM.
    if (!enabled || !basicDB) return new Table[T](name, hw, schema, active = false)
    tables.get(name) match {
      case Some(old) =>
        require(old.schema == schema, s"incompatible ChiselDB table schema: $name")
        old.asInstanceOf[Table[T]]
      case None      =>
        val table = new Table[T](name, hw, schema, enabled && basicDB)
        tables += name -> table
        table
    }
  }

  def addToFileRegisters: Unit = {
    FileRegisters.add("chisel_db.h", header)
    FileRegisters.add("chisel_db.cpp", cpp)
  }

  def writeFiles(targetDir: String): Unit = {
    if (!enabled || tables.isEmpty) return
    addToFileRegisters
    FileRegisters.write(targetDir)
  }

  private def header: String = """#ifndef ANSERL2_CHISEL_DB_H
#include <cstdint>
#define ANSERL2_CHISEL_DB_H
extern "C" void init_db(bool enable, bool select_enable, const char* select_db);
extern "C" void save_db(const char* filename);
#endif
"""

  private def cpp: String = {
    val definitions = tables.values.map(_.cppDefinition).mkString("\n")
    val initCalls   = tables.values.filter(_.enabled).map(t => s"  init_${t.tableName}();").mkString("\n")
    s"""#include "chisel_db.h"
#include <cstdio>
#include <cstdlib>
#include <string>
#include <sstream>
#include <vector>
#include <sqlite3.h>

static sqlite3* db = nullptr;
static bool dumping = false;
static uint64_t sequence = 0, saved_sequence = UINT64_MAX;
static std::string saved_path;
static std::vector<std::string> selected_tables;
static bool selecting = false;
static bool selected(const char* name) {
  if (!selecting) return true;
  for (const auto& prefix : selected_tables)
    if (std::string(name).compare(0, prefix.size(), prefix) == 0) return true;
  return false;
}
static void check(int rc, const char* operation) {
  if (rc != SQLITE_OK && rc != SQLITE_DONE) {
    std::fprintf(stderr, "ChiselDB %s failed (%d): %s\\n", operation, rc, db ? sqlite3_errmsg(db) : "no database");
    std::abort();
  }
}
static void execute(const char* sql) { check(sqlite3_exec(db, sql, nullptr, nullptr, nullptr), sql); }
static void insert(sqlite3_stmt* statement) {
  check(sqlite3_step(statement), "insert");
  check(sqlite3_reset(statement), "reset statement");
  ++sequence;
}
$definitions
extern "C" void init_db(bool enable, bool select_enable, const char* select_db) {
  dumping = enable;
  if (!enable || db != nullptr) return;
  selecting = select_enable;
  if (select_enable && select_db != nullptr) {
    std::istringstream names(select_db);
    std::string name;
    while (names >> name) selected_tables.push_back(name);
  }
  check(sqlite3_open(":memory:", &db), "open memory database");
  execute("PRAGMA user_version=1; BEGIN TRANSACTION;");
$initCalls
}
extern "C" void save_db(const char* filename) {
  if (!dumping || db == nullptr) return;
  if (filename == nullptr || *filename == '\\0') { std::fputs("ChiselDB output path is empty\\n", stderr); std::abort(); }
  // Multiple table writers may finalize the same database; save each snapshot once.
  if (saved_sequence == sequence && saved_path == filename) return;
  execute("COMMIT;");
  sqlite3* disk = nullptr;
  check(sqlite3_open(filename, &disk), "open output database");
  sqlite3_backup* backup = sqlite3_backup_init(disk, "main", db, "main");
  if (backup == nullptr) check(sqlite3_errcode(disk), "start backup");
  check(sqlite3_backup_step(backup, -1), "backup");
  check(sqlite3_backup_finish(backup), "finish backup");
  check(sqlite3_close(disk), "close output database");
  saved_sequence = sequence; saved_path = filename;
  execute("BEGIN TRANSACTION;");
}
"""
  }
}

class Table[T <: Record] private[debug] (
  val tableName:             String,
  val hw:                    T,
  private[debug] val schema: Seq[ChiselDB.Column],
  active:                    Boolean,
) {
  import ChiselDB.cString

  val enabled: Boolean = active

  def log(data: Valid[T], site: String, clock: Clock, reset: Reset): Unit =
    log(data.bits, data.valid, site, clock, reset)

  def log(data: DecoupledIO[T], site: String, clock: Clock, reset: Reset): Unit =
    log(data.bits, data.fire, site, clock, reset)

  def log(data: T, enable: Bool, site: String = "", clock: Clock, reset: Reset): Unit = {
    if (active) {
      val writer = Module(new TableWriter(tableName, hw, schema, site))
      writer.io.clock  := clock
      writer.io.reset  := reset
      writer.io.enable := enable
      val stamp = RegInit(0.U(64.W))
      stamp           := stamp + 1.U
      writer.io.stamp := stamp
      writer.io.data  := data
    }
  }

  private[debug] def cppDefinition: String = {
    if (!active) return ""
    val fields   = schema.map(c => s"${if (c.signed) "int64_t" else "uint64_t"} ${c.name}").mkString(", ")
    val quoted   = schema.map(c => "\"" + c.name + "\"")
    val create   = s"CREATE TABLE \"$tableName\" (id INTEGER PRIMARY KEY AUTOINCREMENT, " +
      quoted.map(_ + " INTEGER NOT NULL").mkString(", ") + ", stamp INTEGER NOT NULL, site TEXT NOT NULL);"
    val sql      = s"INSERT INTO \"$tableName\" (" + quoted.mkString(",") +
      ",stamp,site) VALUES (" + Seq.fill(schema.size + 2)("?").mkString(",") + ");"
    val bindings = schema.zipWithIndex
      .map { case (column, i) =>
        s"  check(sqlite3_bind_int64(stmt_$tableName, ${i + 1}, static_cast<sqlite3_int64>(${column.name})), \"bind ${column.name}\");"
      }
      .mkString("\n")
    s"""static sqlite3_stmt* stmt_$tableName = nullptr;
static void init_$tableName() {
  if (!selected("$tableName")) return;
  execute(${cString(create)});
  check(sqlite3_prepare_v2(db, ${cString(sql)}, -1, &stmt_$tableName, nullptr), "prepare $tableName");
}
extern "C" void ${tableName}_write($fields, uint64_t stamp, const char* site) {
  if (!dumping || stmt_$tableName == nullptr) return;
$bindings
  check(sqlite3_bind_int64(stmt_$tableName, ${schema.size + 1}, static_cast<sqlite3_int64>(stamp)), "bind stamp");
  check(sqlite3_bind_text(stmt_$tableName, ${schema.size + 2}, site, -1, SQLITE_TRANSIENT), "bind site");
  insert(stmt_$tableName);
}
"""
  }
}

private class TableWriter[T <: Record](name: String, hw: T, columns: Seq[ChiselDB.Column], site: String)
    extends BlackBox(Map("site" -> StringParam(site)))
    with HasBlackBoxInline {
  val io                           = IO(new Bundle {
    val clock  = Input(Clock())
    val reset  = Input(Reset())
    val enable = Input(Bool())
    val stamp  = Input(UInt(64.W))
    val data   = Input(hw.cloneType)
  })
  val ports                        = columns
    .map(c => c.port -> c.width)
    .distinct
    .map { case (port, width) =>
      s"input [${width - 1}:0] $port"
    }
    .mkString(",\n  ")
  val arguments                    = columns.map(_.expression).mkString(", ")
  val declarations                 = columns.map(c => s"input longint ${c.name}").mkString(", ")
  setInline(
    s"${name}Writer.sv",
    s"""module ${name}Writer #(parameter string site = ${ChiselDB.cString(site)})(
  input clock, input reset, input enable,
  $ports,
  input [63:0] stamp
);
  import "DPI-C" function void ${name}_write($declarations, input longint stamp, input string site);
  import "DPI-C" function void init_db(input bit enable, input bit select_enable, input string select_db);
  import "DPI-C" function void save_db(input string filename);
  string db_path, selected_tables;
  initial begin
    if ($$value$$plusargs("CHISELDB_TABLES=%s", selected_tables)) init_db(1'b1, 1'b1, selected_tables);
    else if ($$value$$plusargs("CHISELDB_OUT=%s", db_path) || $$test$$plusargs("CHISELDB")) init_db(1'b1, 1'b0, "");
  end
  final begin
    if ($$value$$plusargs("CHISELDB_OUT=%s", db_path)) save_db(db_path);
  end
  always @(posedge clock) begin
    if (enable && !reset) ${name}_write($arguments, stamp, site);
  end
endmodule
""",
  )
  override def desiredName: String = s"${name}Writer"
}
