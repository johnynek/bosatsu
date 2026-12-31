package dev.bosatsu

import java.net.URLClassLoader
import java.nio.file.{FileSystems, Files, Path}
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** An object must initialize whichever object a program uses first. If two
  * objects need each other to initialize, one of the two orders usually reads a
  * value that is still null, and two threads that start at opposite ends
  * deadlock. Other suites can pass for a long time before an order fails.
  */
class ObjectInitializationTest extends munit.FunSuite {
  private val coreClass = Class.forName("dev.bosatsu.Package$")
  private val location =
    coreClass.getProtectionDomain.nn.getCodeSource.nn.getLocation.nn

  // The names of all the classes in core's main code.
  private lazy val classNames: Set[String] = {
    def under(root: Path): Set[String] =
      Using.resource(Files.walk(root.resolve("dev/bosatsu"))) { files =>
        files.iterator.nn.asScala
          .map(file => root.relativize(file).iterator.nn.asScala.mkString("."))
          .collect { case s"$name.class" => name }
          .toSet
      }

    val path = Path.of(location.toURI)
    if (Files.isDirectory(path)) under(path)
    else
      Using.resource(FileSystems.newFileSystem(path)) { jar =>
        under(jar.getPath("/"))
      }
  }

  // Loads core's classes again, and so runs their initializers again. Any
  // other class comes from the usual loader.
  private def failsFirst(name: String): Option[LinkageError] = {
    val parent = new ClassLoader(coreClass.getClassLoader) {
      override protected def loadClass(name: String, resolve: Boolean) =
        if (classNames(name)) throw new ClassNotFoundException(name)
        else super.loadClass(name, resolve)
    }

    Using.resource(new URLClassLoader(Array(location), parent)) { loader =>
      try {
        val loaded = Class.forName(name, true, loader)
        assertEquals(loaded.getClassLoader, loader: ClassLoader)
        None
      } catch { case err: LinkageError => Some(err) }
    }
  }

  test("each object can be the first to initialize") {
    val objects = classNames.filter(_.endsWith("$")).toList.sorted
    // the test would pass if it found no objects
    assert(objects.contains("dev.bosatsu.rankn.Type$Tuple$"), objects.length)

    val failures =
      objects.flatMap(name =>
        failsFirst(name).map(err => s"$name: ${err.getCause}")
      )
    assertEquals(failures, Nil)
  }
}
