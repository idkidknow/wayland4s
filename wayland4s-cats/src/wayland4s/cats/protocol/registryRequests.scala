package wayland4s.cats.protocol

import wayland4s.cats.CreationRequests
import wayland4s.core.client.Proxy
import wayland4s.core.client.protocol.WlOutput
import wayland4s.core.client.protocol.WlRegistry
import wayland4s.core.client.protocol.WlSeat

extension [F[_]](registry: CreationRequests[F, WlRegistry])
  def bindOutput(globalName: Int, version: Int): F[Proxy[WlOutput]] =
    registry.runCreation(WlOutput.bind(_, globalName, version))

  def bindSeat(globalName: Int): F[Proxy[WlSeat]] =
    registry.runCreation(WlSeat.bind(_, globalName))
