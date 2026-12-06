package dev.bosatsu.rankn

class RefSpaceTest extends munit.FunSuite {
  test("a fork distinguishes an inherited value, deletion, and stored null") {
    val parent = RefSpace.State.newEmpty()
    parent.put(1L, "parent")

    val fork: RefSpace.State = RefSpace.State.fork(parent)
    assertEquals(fork.get(1L), Some("parent"))

    fork.remove(1L)
    assertEquals(fork.get(1L), None)

    fork.put(1L, null)
    assertEquals(fork.get(1L), Some(null))
    assertEquals(parent.get(1L), Some("parent"))

    val nested: RefSpace.State = RefSpace.State.fork(fork)
    assertEquals(nested.get(1L), Some(null))
    nested.remove(1L)
    assertEquals(nested.get(1L), None)
    assertEquals(fork.get(1L), Some(null))
  }
}
