include Stdune
module A = Notty.A
module I = Notty.I
module Ui = Nottui.Ui
module Renderer = Nottui.Renderer

module Lwd_syntax = struct
  let ( let+ ) x f = Lwd.map x ~f
  let ( let* ) x f = Lwd.bind x ~f
  let ( and+ ) = Lwd.pair
  let ( >>| ) x f = Lwd.map x ~f
end
