package wayland4s.core.client.protocol

import wayland4s.core.client.ClientRequests
import wayland4s.core.client.CreationRequests
import wayland4s.core.client.Proxy
import wayland4s.core.client.RequestArg

extension (display: CreationRequests[WlDisplay])
  def getRegistry(): Proxy[WlRegistry] =
    ClientRequests.construct(display, 1, WlRegistry, None, RequestArg.NewId)

  def sync(): Proxy[WlCallback] =
    ClientRequests.construct(display, 0, WlCallback, None, RequestArg.NewId)
