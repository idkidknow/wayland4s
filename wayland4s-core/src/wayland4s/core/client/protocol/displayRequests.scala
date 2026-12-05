package wayland4s.core.client.protocol

import wayland4s.core.client.*

extension (display: Proxy[WlDisplay])
  def getRegistry(): Proxy[WlRegistry] =
    ClientRequests.construct(display, 1, WlRegistry, None, RequestArg.NewId)

  def sync(): Proxy[WlCallback] =
    ClientRequests.construct(display, 0, WlCallback, None, RequestArg.NewId)
