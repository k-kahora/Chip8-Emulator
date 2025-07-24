type _ uint
module Uint8 : sig type t end
module Uint16 : sig type t end

val u8 : int -> Uint8.t uint
val u16 : int -> Uint16.t uint


type any_uint = Any : _ uint -> any_uint
(* I want add to have any return type like a Uint16 or a Uint8 or whatever, not a fan of this universal return type thing we have here *)
val add : _ uint -> _ uint -> any_uint

