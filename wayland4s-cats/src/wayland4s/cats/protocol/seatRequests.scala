package wayland4s.cats.protocol

import wayland4s.cats.CreationRequests
import wayland4s.core.client.Proxy
import wayland4s.core.client.protocol.WlKeyboard
import wayland4s.core.client.protocol.WlSeat

extension [F[_]](seat: CreationRequests[F, WlSeat])
  def getKeyboard: F[Proxy[WlKeyboard]] = seat.runCreation(WlSeat.getKeyboard)
