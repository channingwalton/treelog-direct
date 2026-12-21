package treelog.direct

class LoggedSpec extends munit.FunSuite:
  test("constructs pure values without log lines"):
    val output = Logged.pure[String, Int](1)

    assertEquals(output.result, Right(1))
    assertEquals(output.tree.render, "")

  test("constructs logged values from either"):
    val success = Logged.fromEither[String, Int](Right(1), "Got one")
    val failure = Logged.fromEither[String, Int](Left("No one"), "Could not get one")

    assertEquals(success.result, Right(1))
    assertEquals(success.tree.render, "Got one")
    assertEquals(failure.result, Left("No one"))
    assertEquals(failure.tree.render, "Could not get one: Failed")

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
