package wayland4s.cats.protocol

import wayland4s.core.client.Proxy
import wayland4s.core.client.protocol
import wayland4s.core.client.protocol.*
import wayland4s.cats.Requests

extension [F[_]](display: Requests[F, WlDisplay])
  def getRegistry: F[Proxy[WlRegistry]] =
    display.run(p => protocol.getRegistry(p)())
  def sync: F[Proxy[WlCallback]] = display.run(p => protocol.sync(p)())
