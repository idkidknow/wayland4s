package wayland4s.cats.protocol

import wayland4s.cats.Requests
import wayland4s.core.client.Proxy
import wayland4s.core.client.protocol.WlRegistry
import wayland4s.core.client.protocol.WlSeat

extension [F[_]](registry: Requests[F, WlRegistry])
  def bindSeat(globalName: Int): F[Proxy[WlSeat]] =
    registry.run(p => WlSeat.bind(p, globalName))
