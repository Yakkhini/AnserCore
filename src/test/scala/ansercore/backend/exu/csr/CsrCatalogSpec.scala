package ansercore.backend.exu.csr

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class CsrCatalogSpec extends AnyFlatSpec with Matchers {
  behavior of "CsrCatalog"

  it should "keep named architectural addresses and access metadata in one catalog" in {
    CsrAddress.mstatus shouldBe 0x300
    CsrAddress.sstatus shouldBe 0x100
    CsrAddress.stimecmp shouldBe 0x14d
    CsrAddress.mhartid shouldBe 0xf14

    val mstatus = CsrCatalog.definition(CsrAddress.mstatus).get
    mstatus.minimumPrivilege shouldBe Privilege.M
    mstatus.readOnly shouldBe false
    mstatus.requiresRefetchOnWrite shouldBe true

    val sstatus = CsrCatalog.definition(CsrAddress.sstatus).get
    sstatus.minimumPrivilege shouldBe Privilege.S
    sstatus.readOnly shouldBe false

    val hartId = CsrCatalog.definition(CsrAddress.mhartid).get
    hartId.minimumPrivilege shouldBe Privilege.M
    hartId.readOnly shouldBe true

    CsrCatalog.definition(0x777) shouldBe None
    CsrCatalog.definitions.map(_.address).distinct should have size CsrCatalog.definitions.size
  }
  it should "cover the independent architectural address list and resolve aliases without duplicate owners" in {
    val golden = Set(0x001, 0x002, 0x003, 0x100, 0x104, 0x105, 0x106, 0x140, 0x141, 0x142, 0x143, 0x144, 0x14d, 0x300,
      0x301, 0x302, 0x303, 0x304, 0x305, 0x306, 0x30a, 0x320, 0x340, 0x341, 0x342, 0x343, 0x344, 0xb00, 0xb02, 0xc00,
      0xc01, 0xc02, 0xf11, 0xf12, 0xf13, 0xf14)
    CsrCatalog.definitions.map(_.address).toSet shouldBe golden
    CsrCatalog.required(0x002).alias.get.owner shouldBe 0x003
    CsrCatalog.required(0x002).fields.head.width shouldBe 3
    CsrCatalog.required(0x100).alias.get.owner shouldBe 0x300
    CsrCatalog.required(0xc02).readOnly shouldBe true
    CsrCatalog.required(0x301).readOnly shouldBe false
    CsrCatalog.required(0x304).fields.map(_.name) should contain("MTIE")
    CsrCatalog.required(0x344).fields.map(_.name) should contain("MTIP")
    // Mill runs tests inside out/.../sandbox; locate the manual without assuming the working directory.
    val root   = Iterator
      .iterate(java.nio.file.Paths.get(sys.props("user.dir")).toAbsolutePath)(_.getParent)
      .takeWhile(_ != null)
      .find(p => java.nio.file.Files.isRegularFile(p.resolve("manual/riscv-spec.html")))
      .getOrElse(fail("cannot locate manual/riscv-spec.html above the test working directory"))
    val spec   = java.nio.file.Files.readString(root.resolve("manual/riscv-spec.html"))
    withClue("manual version changed: review CSR references") {
      spec should include("version 20260917")
    }
    CsrCatalog.definitions.foreach { definition =>
      withClue(s"missing specification anchor for ${definition.name}: ") {
        spec should include(s"id=\"${definition.specSection}\"")
      }
    }
  }

}
