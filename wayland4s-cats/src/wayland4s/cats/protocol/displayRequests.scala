package wayland4s.cats.protocol

import wayland4s.cats.CreationRequests
import wayland4s.core.client.Proxy
import wayland4s.core.client.protocol
import wayland4s.core.client.protocol.WlCallback
import wayland4s.core.client.protocol.WlDisplay
import wayland4s.core.client.protocol.WlRegistry

extension [F[_]](display: CreationRequests[F, WlDisplay])
  def getRegistry: F[Proxy[WlRegistry]] =
    display.runCreation(p => protocol.getRegistry(p)())
  def sync: F[Proxy[WlCallback]] =
    display.runCreation(p => protocol.sync(p)())
