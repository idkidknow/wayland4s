package wayland4s.client.protocol

import wayland4s.client.*

extension [F[_]](display: Proxy[F, WlDisplay])
  def getRegistry: F[Proxy[F, WlRegistry]] =
    ClientRequests.construct(display, 1, WlRegistry, None, RequestArg.NewId())

  def sync: F[Proxy[F, WlCallback]] =
    ClientRequests.construct(display, 0, WlCallback, None, RequestArg.NewId())
