[@@@ocaml.warning "-33"]

module Bytes_U8 : sig
  type t
  val make : int -> Uint.Uint8.t -> t
  val get : t -> int -> Uint.Uint8.t
  val set : t -> int -> Uint.Uint8.t -> unit
  val length : t -> int
end = struct
  include Bytes
  type t = Bytes.t
  let make n u8 =
    make n (Uint.to_char u8)
  let get t i =
    get t i |> Uint.of_char
  let set t i c =
    Uint.to_char c |> set t i
  let length t = length t

end

let memory = Bytes_U8.make 4096 [%u8 0]

type registers = {
    v : Bytes.t;
    opcode : Uint.Uint8.t;
    i : Uint.Uint8.t;
    pc : Uint.Uint12.t;
    sp : Uint.Uint8.t;
}

let font_set = List.init 80 (fun i -> [%u8 i]) 


let empty = 
  let gen_purpose_registers = 15 in
  {v=Bytes.create gen_purpose_registers;
   pc = [%u12 0x200]; (* Chip8 expects program to start at 200 *)
   opcode = [%u8 0x0];
   i = [%u8 0x0];
   sp = [%u8 0x0];
  }

(* Load the font into memory *)
let load_font font memory =  
  List.iteri (fun i typ -> Bytes_U8.set memory i typ ) font

(* Load program into memory *)
let load_program program memory =
  List.iteri (fun i code -> Bytes_U8.set memory (i + 0x200) code) program

let merge_opcodes b1 b2 = 
  let open Uint in
  let b2 = Uint8.to_int b2 |> Uint16.of_int in
  let opcode = Uint8.to_int b1 |> Uint16.of_int |> Uint16.shift_left 8 |> Uint16.logor b2 in
  opcode

type register = 
  I | V

type _ opcode = 
  | LD : register * Uint.Uint12.t -> (register * Uint.Uint8.t) opcode 

let convert b1 b2 =
  let open Uint in
  let opcode = merge_opcodes b1 b2 |> Uint16.to_int in
  match [%exp_u8 b1 land 0xF0] |> Uint8.to_int with
    | 0xA -> LD (I, [%u12 opcode land 0xFFF ])
    | _ -> failwith "not yet implemented" 


(* clear display *)
(* clear stack *)
(* clear registers V0-VF *)
(* clear memory *)

(* load fontset *)
