package wayland4s.cats.protocol

import wayland4s.cats.Requests
import wayland4s.core.client.protocol.WlOutput

extension [F[_]](output: Requests[F, WlOutput])
  def release: F[Unit] = output.run(WlOutput.release)
