package treelog.direct

import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

class LoggedSpec extends munit.ScalaCheckSuite:
  private val label: Gen[String] = Gen.alphaStr.map(_.take(3))

  // Empty trees, leaves, branches and combined groups, nested to the given depth.
  private def successfulTree(depth: Int): Gen[Tree] =
    if depth == 0 then Gen.oneOf(Gen.const(Tree.empty), label.map(Tree.leaf(_)))
    else
      Gen.frequency(
        1 -> Gen.const(Tree.empty),
        2 -> label.map(Tree.leaf(_)),
        2 -> (for
          l     <- label
          child <- successfulTree(depth - 1)
        yield Tree.branch(l, child)),
        2 -> (for
          left  <- successfulTree(depth - 1)
          right <- successfulTree(depth - 1)
        yield Tree.combine(left, right))
      )

  private val step: Gen[Logged[String, Unit]] =
    Gen.frequency(
      4 -> successfulTree(3).map(tree => Logged(Right(()), tree)),
      1 -> (for
        history <- successfulTree(2)
        failed  <- label
        wrapper <- Gen.option(label)
        log      = Tree.combine(history, Tree.leaf(failed, success = false))
      yield Logged(Left(s"failed $failed"), wrapper.fold(log)(Tree.branch(_, log))))
    )

  property("tailRecM builds the same result and tree as recursive flatMap"):
    forAll(Gen.choose(1, 6).flatMap(Gen.listOfN(_, step)).map(_.toVector)): steps =>
      def recursive(index: Int): Logged[String, Int] =
        steps(index).flatMap: _ =>
          if index == steps.size - 1 then Logged.pure(index) else recursive(index + 1)

      val looped =
        Logged.tailRecM[String, Int, Int](0): index =>
          steps(index).map(_ => if index == steps.size - 1 then Right(index) else Left(index + 1))

      assertEquals(looped, recursive(0))

  test("constructs pure values without log lines"):
    val output = Logged.pure[String, Int](1)

    assertEquals(output.result, Right(1))
    assertEquals(output.tree.render, "")

  test("constructs logged values from either"):
    def logged(value: Either[String, Int]) =
      Logged.fromEither(value, one => s"Got $one", error => s"Could not get one: $error")

    assertEquals(logged(Right(1)).result, Right(1))
    assertEquals(logged(Right(1)).tree.render, "Got 1")
    assertEquals(logged(Left("No one")).result, Left("No one"))
    assertEquals(logged(Left("No one")).tree.render, "Could not get one: No one: Failed")

  test("rejects inconsistent result and tree states"):
    val _ = intercept[IllegalArgumentException]:
      Logged[String, Int](Left("boom"), Tree.empty)

    val _ = intercept[IllegalArgumentException]:
      Logged[String, Int](Right(1), Tree.leaf("failed", success = false))

  test("maps failures"):
    val output =
      Logged.failure("No two", "Could not get two").leftMap(_.length)

    assertEquals(output.result, Left(6))
    assertEquals(output.tree.render, "Could not get two: Failed")

  test("skips empty branch bodies"):
    val output =
      Logged.branch("Empty")(Logged.pure[String, Int](1))

    assertEquals(output.result, Right(1))
    assertEquals(output.tree.render, "")

  test("tailRecM logs like recursive flatMap"):
    def recursive(n: Int, total: Int): Logged[String, Int] =
      if n == 0 then success(total, s"total $total")
      else success(n, s"step $n").flatMap(value => recursive(n - 1, total + value))

    val looped =
      Logged.tailRecM[String, (Int, Int), Int]((3, 0)):
        case (0, total) => success(Right(total), s"total $total")
        case (n, total) => success(Left((n - 1, total + n)), s"step $n")

    assertEquals(looped, recursive(3, 0))
    assertEquals(looped.tree.render, "step 3\nstep 2\nstep 1\ntotal 6")

  test("tailRecM runs long loops without overflowing the stack"):
    val output =
      Logged.tailRecM[String, (Int, Long), Long]((100000, 0L)):
        case (0, total) => Logged.pure(Right(total))
        case (n, total) => success(Left((n - 1, total + n)), s"step $n")

    val lines = output.tree.render.linesIterator.toVector
    assertEquals(output.result, Right(5000050000L))
    assertEquals(lines.size, 100000)
    assertEquals(lines.head, "step 100000")
    assertEquals(lines.last, "step 1")

  test("tailRecM stops at the first failure and keeps the log"):
    var steps  = Vector.empty[Int]
    val output =
      Logged.tailRecM[String, Int, Int](1): n =>
        steps :+= n
        if n == 3 then failure(s"stopped at $n", s"step $n")
        else success(Left(n + 1), s"step $n")

    assertEquals(output.result, Left("stopped at 3"))
    assertEquals(output.tree.render, "step 1\nstep 2\nstep 3: Failed")
    assertEquals(steps, Vector(1, 2, 3))

  test("flatMap does not evaluate later steps after failure"):
    val output =
      Logged
        .failure("No two", "Could not get two")
        .flatMap: _ =>
          fail("flatMap evaluated the next step after failure")

    assertEquals(output.result, Left("No two"))
    assertEquals(output.tree.render, "Could not get two: Failed")
