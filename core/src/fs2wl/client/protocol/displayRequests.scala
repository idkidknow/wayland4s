package fs2wl.client.protocol

import fs2wl.client.*

extension [F[_]](display: Proxy[F, WlDisplay])
  def getRegistry: F[Proxy[F, WlRegistry]] =
    ClientRequests.construct(display, 1, WlRegistry, None, RequestArg.NewId())

  def sync: F[Proxy[F, WlCallback]] =
    ClientRequests.construct(display, 0, WlCallback, None, RequestArg.NewId())
