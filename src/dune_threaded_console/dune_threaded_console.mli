open Stdune

(** Threaded variant of [Console.Backend.progress]. *)
val progress : frames_per_second:int -> Console.Backend.t

module For_tests : sig
  val make
    :  frames_per_second:int
    -> sleep:(Time.Span.t -> unit)
    -> Console.Backend.t
    -> Console.Backend.t
end
