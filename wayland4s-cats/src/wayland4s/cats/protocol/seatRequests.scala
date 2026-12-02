package wayland4s.cats.protocol

import wayland4s.cats.Requests
import wayland4s.core.client.Proxy
import wayland4s.core.client.protocol.WlKeyboard
import wayland4s.core.client.protocol.WlSeat

extension [F[_]](seat: Requests[F, WlSeat])
  def getKeyboard: F[Proxy[WlKeyboard]] = seat.run(WlSeat.getKeyboard)
