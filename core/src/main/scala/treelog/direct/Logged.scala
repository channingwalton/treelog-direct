package treelog.direct

import scala.annotation.tailrec

final case class Logged[+E, +A](result: Either[E, A], tree: Tree):
  scala.Predef.require(
    result.isRight == tree.isSuccess,
    "Logged result and tree success must agree"
  )

  def map[B](f: A => B): Logged[E, B] =
    result match
      case Right(value) => Logged(Right(f(value)), tree)
      case Left(error)  => Logged(Left(error), tree)

  def leftMap[EE](f: E => EE): Logged[EE, A] =
    result match
      case Right(value) => Logged(Right(value), tree)
      case Left(error)  => Logged(Left(f(error)), tree)

  def flatMap[EE >: E, B](f: A => Logged[EE, B]): Logged[EE, B] =
    result match
      case Left(error)  =>
        Logged(Left(error), tree)
      case Right(value) =>
        val next = f(value)
        Logged(next.result, Tree.combine(tree, next.tree))

object Logged:
  def pure[E, A](value: A): Logged[E, A] =
    Logged(Right(value), Tree.empty)

  def fromEither[E, A](value: Either[E, A], successLabel: A => String, failureLabel: E => String): Logged[E, A] =
    value match
      case Right(successValue) => success(successValue, successLabel(successValue))
      case Left(error)         => failure(error, failureLabel(error))

  def success[A](value: A, label: String): Logged[Nothing, A] =
    Logged(Right(value), Tree.leaf(label, success = true))

  def success[A](value: A, label: A => String): Logged[Nothing, A] =
    success(value, label(value))

  def failure[E](error: E, label: String): Logged[E, Nothing] =
    Logged(Left(error), Tree.leaf(label, success = false))

  /** Wraps the body log under a branch.
    *
    * Exceptions thrown while evaluating `body` are not captured. Use typed failures when the partial tree must be preserved.
    */
  def branch[E, A](label: String)(body: => Logged[E, A]): Logged[E, A] =
    val out = body
    Logged(out.result, Tree.branch(label, out.tree))

  /** Repeats `f` until it returns `Right(Right(result))` or a failure, without growing the call stack.
    *
    * `Right(Left(next))` runs another step with `next`. Each step's log follows the previous one, as with `flatMap`. A failed step stops
    * the loop and keeps the log so far. Use this instead of recursive `flatMap` calls for loops that may run many steps.
    */
  def tailRecM[E, A, B](initial: A)(f: A => Logged[E, Either[A, B]]): Logged[E, B] =
    @tailrec
    def loop(current: A, tree: Tree): Logged[E, B] =
      val step = f(current)
      val log  = Tree.combine(tree, step.tree)
      step.result match
        case Left(error)         => Logged(Left(error), log)
        case Right(Left(next))   => loop(next, log)
        case Right(Right(value)) => Logged(Right(value), log)

    loop(initial, Tree.empty)

  /** Creates a logged requirement check.
    *
    * This is intentionally available as `Logged.require` but not exported by `treelog.direct.*`, so wildcard imports do not shadow
    * `scala.Predef.require`.
    */
  def require[E](
    condition: Boolean,
    error: => E,
    successLabel: => String,
    failureLabel: => String
  ): Logged[E, Unit] =
    if condition then success((), successLabel)
    else failure(error, failureLabel)

export Logged.{branch, failure, success}
