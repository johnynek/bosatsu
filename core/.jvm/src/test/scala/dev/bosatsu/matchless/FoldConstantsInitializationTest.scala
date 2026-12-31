package dev.bosatsu.matchless

import dev.bosatsu.Int64Intrinsics
import java.net.URLClassLoader
import munit.FunSuite
import scala.util.Using

class FoldConstantsInitializationTest extends FunSuite {
  test("the folder can initialize before Int64Intrinsics") {
    // Other suites usually initialize Int64Intrinsics while loading Predef.
    // Load these two objects and their nested classes afresh so test order
    // cannot hide an eager read of the partially initialized Intrinsic enum.
    val folder = classOf[FoldConstants.type]
    val intrinsics = classOf[Int64Intrinsics.type]
    val parent = new ClassLoader(folder.getClassLoader) {
      override protected def loadClass(name: String, resolve: Boolean) =
        if (
          name.startsWith(folder.getName) || name.startsWith(intrinsics.getName)
        )
          throw new ClassNotFoundException(name)
        else super.loadClass(name, resolve)
    }
    val location = folder.getProtectionDomain.getCodeSource.getLocation
    Using.resource(new URLClassLoader(Array(location), parent)) { loader =>
      val loaded = Class.forName(folder.getName, true, loader)
      assertEquals(loaded.getClassLoader, loader: ClassLoader)
    }
  }
}
