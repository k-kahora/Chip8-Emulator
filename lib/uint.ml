[@@@ocaml.warning "-32-27-26-69"]

module type UINT = sig
  type t
  val of_int : int -> t
  val to_int : t -> int
  val max : int
  val add : t -> t -> t
  val sub : t -> t -> t
  val to_string : t -> string
end

module MakeUINT (Max : sig val max : int end) : UINT = struct
  type t = int
  let max = Max.max
  let of_int n = 
    if n < 0 || n > max then invalid_arg "UINT.of_int: out or range" else n
  let to_int n = n
  let add a b = of_int ((a + b) land max)
  let sub a b = of_int ((a - b) land max)
  let to_string = string_of_int
end

module Uint8 = MakeUINT(struct let max = 0xFF end)
module Uint16 = MakeUINT(struct let max = 0xFFFF end)

type _ uint = 
  | U8 : Uint8.t -> Uint8.t uint
  | U16 : Uint16.t -> Uint16.t uint

type any_uint = Any : _ uint -> any_uint
let any = (fun a -> Any a )

let add : type a b. a uint -> b uint -> a uint = 
  fun x y -> 
  match x, y with
    | U8 a, U8 b ->  U8 (Uint8.add a b)
    | U16 a, U8 b -> U16 (Uint16.add a (Uint8.to_int b |> Uint16.of_int)) 
    | _ -> invalid_arg "Uint.add: invalid types"

(* let eval : type a. any_uint -> a uint =  *)
(*   fun a -> *)
(*   match a with *)
(*     | Any (U8 a as t) -> a *)
(*     | Any (U16 a as t) -> U16 a *)


let u8 a = U8 (Uint8.of_int a)
let u16 a = U16 (Uint16.of_int a)
