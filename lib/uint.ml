[@@@ocaml.warning "-32-27-26-69"]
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
  (*  bitwise *)
  val logor : t -> t -> t
  val ( lor ) : t -> t -> t
  val logand : t -> t -> t
  val ( land) : t -> t -> t
  val loxor : t -> t -> t
  val ( lxor) : t -> t -> t
  val shift_right : int -> t -> t
  val ( lsr ) : t -> int -> t
  val shift_left : t -> int -> t
  val ( lsl ) : t -> int -> t
  val equal : t -> t -> bool 
  val ( = ) : t -> t -> bool 
  val not_equal : t -> t -> bool 
  val ( <> ) : t -> t -> bool 
end

module MakeUINT (Max : sig val max : int end) : UINT = struct
  type t = int
  let max = Max.max
  let of_int n = 
    (* if n < 0 || n > max then invalid_arg ( Printf.sprintf "UINT.of_int: out or range got: %d range is 0 -> %d" n Max.max) else n *)
    if n < 0 then invalid_arg ( Printf.sprintf "UINT.of_int: needs to be greater than -1: %d range is 0 -> %d" n Max.max);
    if  n > max then n land max else n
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
  let logor a b =
    let a = a |> to_int in
    let b = b |> to_int in
    a lor b |> of_int
  let ( lor ) = logor
  let logand a b =
    let a, b = a |> to_int, b |> to_int in 
    a land b |> of_int
  let ( land ) = logand
  let loxor a b =
    let a, b = a |> to_int, b |> to_int in 
    a lxor b |> of_int
  let ( lxor ) = logand
  let shift_right a shift =
    (to_int a) lsr shift |> of_int
  let ( lsr ) = shift_right
  let shift_left a shift =
    (to_int a) lsl shift |> of_int
  let ( lsl ) = shift_left
  let equal a b = to_int a = to_int b
  let ( = ) = equal
  let not_equal a b = to_int a <> to_int b
  let ( <> ) = not_equal
end

(* I will have ppx generate allt the code below *)

(* Uint4 -> a integer of 4 bits, whats the biggest number you can make with 4 bits it 0xF or 0b1111 *)
module Uint1 = MakeUINT(struct let max = 0x1 end)
module Uint4 = MakeUINT(struct let max = 0xF end)
module Uint8 = MakeUINT(struct let max = 0xFF end)
module Uint12 = MakeUINT(struct let max = 0xFFF end)
module Uint16 = MakeUINT(struct let max = 0xFFFF end)


let to_char (x : Uint8.t) =  
  Uint8.to_int x |> Char.chr
let of_char (c: char) : Uint8.t =  
  int_of_char c |> Uint8.of_int

module type UINT_WRAPPED = sig
  type t
  include UINT with type t := t
end

(* type _ uint = *)
(*   | U8 : (module UINT_WRAPPED with type t = Uint8.t) * Uint8.t -> Uint8.t uint *)
(*   | U16 : (module UINT_WRAPPED with type t = Uint16.t) * Uint16.t -> Uint16.t uint *)

(* let add : type a. a uint -> a uint -> a uint = fun x y -> *)
(*   match x, y with *)
(*   | U8 (modl, a), U8 (_, b) -> *)
(*       let module M = (val modl : UINT_WRAPPED with type t = a) in *)
(*       U8 (modl, M.add a b) *)
(*   | U16 (modl, a), U16 (_, b) -> *)
(*       let module M = (val modl : UINT_WRAPPED with type t = a) in *)
(*       U16 (modl, M.add a b) *)
(*   | _ -> failwith "no add for this type" *)

(* let promote : type a. a uint -> _ uint = function *)
(*     | U4 ((module M), value) ->  *)
(*        let i = M.to_int value in *)
(*        U8 ((module Uint16), Uint16.of_int i) *)
(*     | U8 ((module M), value) ->  *)
(*        let i = M.to_int value in *)
(*        U16 ((module Uint16), Uint16.of_int i) *)
(*     | U12 ((module M), value) ->  *)
(*        let i = M.to_int value in *)
(*        U16 ((module Uint16), Uint16.of_int i) *)
(*     | _ -> failwith "no promotion" *)



(* let add : type a. a uint_val -> a uint_val -> int = function *)
(*     fun (Uint ((module U1), x)) (Uint ((module U2), y)) ->  *)
(*     if U1.max *)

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

