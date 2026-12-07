package ansercore.backend.exu.csr

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class AnsCsrCatalogSpec extends AnyFlatSpec with Matchers {
  behavior of "AnsCsrCatalog"

  it should "keep named architectural addresses and access metadata in one catalog" in {
    AnsCsrAddress.mstatus shouldBe 0x300
    AnsCsrAddress.sstatus shouldBe 0x100
    AnsCsrAddress.stimecmp shouldBe 0x14d
    AnsCsrAddress.mhartid shouldBe 0xf14

    val mstatus = AnsCsrCatalog.definition(AnsCsrAddress.mstatus).get
    mstatus.minimumPrivilege shouldBe AnsPrivilege.M
    mstatus.readOnly shouldBe false
    mstatus.requiresRefetchOnWrite shouldBe true

    val sstatus = AnsCsrCatalog.definition(AnsCsrAddress.sstatus).get
    sstatus.minimumPrivilege shouldBe AnsPrivilege.S
    sstatus.readOnly shouldBe false

    val hartId = AnsCsrCatalog.definition(AnsCsrAddress.mhartid).get
    hartId.minimumPrivilege shouldBe AnsPrivilege.M
    hartId.readOnly shouldBe true

    AnsCsrCatalog.definition(0x777) shouldBe None
    AnsCsrCatalog.definitions.map(_.address).distinct should have size AnsCsrCatalog.definitions.size
  }
  it should "cover the independent architectural address list and resolve aliases without duplicate owners" in {
    val golden = Set(0x001, 0x002, 0x003, 0x100, 0x104, 0x105, 0x106, 0x140, 0x141, 0x142, 0x143, 0x144, 0x14d, 0x300,
      0x301, 0x302, 0x303, 0x304, 0x305, 0x306, 0x30a, 0x320, 0x340, 0x341, 0x342, 0x343, 0x344, 0xb00, 0xb02, 0xc00,
      0xc01, 0xc02, 0xf11, 0xf12, 0xf13, 0xf14)
    AnsCsrCatalog.definitions.map(_.address).toSet shouldBe golden
    AnsCsrCatalog.required(0x002).alias.get.owner shouldBe 0x003
    AnsCsrCatalog.required(0x002).fields.head.width shouldBe 3
    AnsCsrCatalog.required(0x100).alias.get.owner shouldBe 0x300
    AnsCsrCatalog.required(0xc02).readOnly shouldBe true
    AnsCsrCatalog.required(0x301).readOnly shouldBe false
    AnsCsrCatalog.required(0x304).fields.map(_.name) should contain("MTIE")
    AnsCsrCatalog.required(0x344).fields.map(_.name) should contain("MTIP")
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
    AnsCsrCatalog.definitions.foreach { definition =>
      withClue(s"missing specification anchor for ${definition.name}: ") {
        spec should include(s"id=\"${definition.specSection}\"")
      }
    }
  }

}
