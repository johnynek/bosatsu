package dev.bosatsu

import java.net.URLClassLoader
import scala.util.{Try, Using}

/** The objects in Value.scala must initialize whichever one a program uses
  * first. An object that needs one that needs it back fails for some orders,
  * and can stop two threads forever that start at different ends.
  */
class ValueInitializationTest extends munit.FunSuite {
  private val prefix = "dev.bosatsu.Value$package$Value$"

  private val objects =
    prefix :: List(
      "Variant",
      "ProductValue",
      "SumValue",
      "FnValue",
      "ExternalValue",
      "VBool",
      "Tuple",
      "Comparison",
      "VInt",
      "VInt64",
      "Str",
      "VFloat",
      "VOption",
      "VList",
      "VDict"
    ).map(name => s"$prefix$name$$")

  objects.foreach { first =>
    test(s"$first can be initialized first") {
      val valueClass = Class.forName(prefix)
      val location = valueClass.getProtectionDomain.nn.getCodeSource.nn.getLocation.nn
      // The new loader reads the classes of Value.scala again, and so runs
      // their initializers again. Everything else comes from this one.
      val parent = new ClassLoader(valueClass.getClassLoader) {
        override protected def loadClass(name: String, resolve: Boolean) =
          if (name.startsWith("dev.bosatsu.Value$"))
            throw new ClassNotFoundException(name)
          else super.loadClass(name, resolve)
      }

      Using.resource(new URLClassLoader(Array(location), parent)) { loader =>
        (first :: objects).foreach { name =>
          val loaded = Try(Class.forName(name, true, loader))
          assert(loaded.isSuccess, s"$name after $first: $loaded")
          assertEquals(loaded.get.getClassLoader, loader: ClassLoader)
        }
      }
    }
  }
}
