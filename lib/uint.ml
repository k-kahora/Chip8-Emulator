[@@@ocaml.warning "-32-27-26-69"]
[@@@uint [8;32;64]]
(* generate the code to make the uints for these *)

type t = Int | Notint

module type UINT = sig
  type t
  val of_int : int -> t
  val to_int : t -> int
  val max : int
  val add : t -> t -> t
  val sub : t -> t -> t
  val mul : t -> t -> t
  val div : t -> t -> t
  val to_string : t -> string
  val ( / ) : t -> t -> t
  val ( * ) : t -> t -> t
  val ( - ) : t -> t -> t
  val ( + ) : t -> t -> t
end

module MakeUINT (Max : sig val max : int end) : UINT = struct
  type t = int
  let max = Max.max
  let of_int n = 
    if n < 0 || n > max then invalid_arg ( Printf.sprintf "UINT.of_int: out or range got: %d range is 0 -> %d" n Max.max) else n
  let to_int n = n
  let add a b = a + b |> of_int
  let ( + ) = add
  let sub a b = a - b |> of_int
  let ( - ) = sub
  let mul a b = a * b |> of_int
  let ( * ) = mul
  let div a b = a / b |> of_int
  let ( / ) = div
  let to_string = string_of_int
end

(* I will have ppx generate allt the code below *)

module Uint8 = MakeUINT(struct let max = 0xFF end)
module Uint16 = MakeUINT(struct let max = 0xFFFF end)

type _ uint =
  | U8 : Uint8.t -> Uint8.t uint
  | U16 : Uint16.t -> Uint16.t uint

(* (\* type any_uint = Any : _ uint -> any_uint *\) *)
(* (\* let any = (fun a -> Any a ) *\) *)

(* let add : type a b. a uint -> b uint -> a uint =  *)
(*   fun x y ->  *)
(*   match x, y with *)
(*     | U8 a, U8 b ->  U8 (Uint8.add a b) *)
(*     | U16 a, U8 b -> U16 (Uint16.add a (Uint8.to_int b |> Uint16.of_int))  *)
(*     | U16 a, U16 b -> U16 (Uint16.add a b)  *)
(*     | _ -> invalid_arg "Uint.add: invalid types" *)

(* let ( + ) = add *)

(* let sub : type a b. a uint -> b uint -> a uint =  *)
(*   fun x y ->  *)
(*   match x, y with *)
(*     | U8 a, U8 b ->  U8 (Uint8.sub a b) *)
(*     | U16 a, U8 b -> U16 (Uint16.sub a (Uint8.to_int b |> Uint16.of_int))  *)
(*     | U16 a, U16 b -> U16 (Uint16.sub a b)  *)
(*     | _ -> invalid_arg "Uint.sub: invalid types" *)

(* let ( - ) = sub *)

(* let mul : type a b. a uint -> b uint -> a uint =  *)
(*   fun x y ->  *)
(*   match x, y with *)
(*     | U8 a, U8 b ->  U8 (Uint8.mul a b) *)
(*     | U16 a, U8 b -> U16 (Uint16.mul a (Uint8.to_int b |> Uint16.of_int))  *)
(*     | U16 a, U16 b -> U16 (Uint16.mul a b)  *)
(*     | _ -> invalid_arg "Uint.mul: invalid types" *)

(* let ( * ) = mul *)

(* let div : type a b. a uint -> b uint -> a uint =  *)
(*   fun x y ->  *)
(*   match x, y with *)
(*     | U8 a, U8 b ->  U8 (Uint8.div a b) *)
(*     | U16 a, U8 b -> U16 (Uint16.div a (Uint8.to_int b |> Uint16.of_int))  *)
(*     | U16 a, U16 b -> U16 (Uint16.div a b)  *)
(*     | _ -> invalid_arg "Uint.div: invalid types" *)

(* let ( / ) = div *)

(* (\* let eval : type a. any_uint -> a uint =  *\) *)
(* (\*   fun a -> *\) *)
(* (\*   match a with *\) *)
(* (\*     | Any (U8 a as t) -> a *\) *)
(* (\*     | Any (U16 a as t) -> U16 a *\) *)

(* let eval : type a. a uint -> a = function *)
(*     | U8 x -> x *)
(*     | U16 x -> x *)

(* let u8 a = U8 (Uint8.of_int a) *)
(* let u16 a = U16 (Uint16.of_int a) *)

