package wayland4s.cats.client

import cats.effect.Async
import cats.syntax.all.*
import wayland4s.core.client.Readiness
import wayland4s.core.client.Waker

private[client] def awaitReadiness[F[_], A](
    poll: Waker => Readiness[A]
)(using F: Async[F]): F[A] =
  F.asyncCheckAttempt[Option[A]] { resume =>
    // A wakeup resumes the fiber with None to check the condition again.
    F.delay {
      poll(() => resume(Right(None))) match {
        case Readiness.Ready(value) => Right(Some(value))
        case Readiness.Waiting(registration) =>
          Left(Some(F.delay(registration.close())))
      }
    }
  }.untilDefinedM
