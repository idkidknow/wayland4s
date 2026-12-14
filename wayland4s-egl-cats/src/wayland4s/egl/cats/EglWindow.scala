package wayland4s.egl.cats

import cats.effect.Resource
import cats.effect.Sync
import wayland4s.cats.client.Proxy
import wayland4s.cats.client.protocol.WlSurface
import wayland4s.egl as Inner

final class EglWindow[F[_]] private (val toInner: Inner.EglWindow)(using
    F: Sync[F]
) {

  /** Borrow the native `wl_egl_window *`. */
  def unsafeAddress: F[Long] = F.delay(toInner.unsafeAddress)

  /** Resize to positive dimensions. For `wl_surface` version 5 or later, prefer
   *  `wl_surface.offset`. When using that request, both `dx` and `dy` must be
   *  zero.
   */
  def resize(width: Int, height: Int, dx: Int = 0, dy: Int = 0): F[Unit] =
    F.delay(toInner.resize(width, height, dx, dy))

  /** Query the dimensions of the attached buffer. */
  def attachedSize: F[(width: Int, height: Int)] = F.delay(toInner.attachedSize)
}

object EglWindow {
  private def resource[F[_]: Sync](
      acquire: => Inner.EglWindow
  ): Resource[F, EglWindow[F]] =
    Resource
      .fromAutoCloseable(Sync[F].delay(acquire))
      .map(new EglWindow[F](_))

  /** Each acquisition borrows a live surface and creates a new window. Keep the
   *  surface and its connection alive throughout the resource scope.
   */
  def create[F[_]: Sync](
      surface: Proxy[F, WlSurface],
      width: Int,
      height: Int,
  ): Resource[F, EglWindow[F]] =
    resource(Inner.EglWindow.create(surface.toInner, width, height))

  /** Borrow a native `wl_surface *` from the same libwayland. Keep the pointer
   *  and its display valid throughout each resource scope.
   */
  def unsafeCreate[F[_]: Sync](
      surfaceAddress: Long,
      width: Int,
      height: Int,
  ): Resource[F, EglWindow[F]] =
    resource(Inner.EglWindow.unsafeCreate(surfaceAddress, width, height))
}
