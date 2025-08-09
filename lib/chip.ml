[@@@ocaml.warning "-33-26-27"]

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



let font_set = 
[
  0xF0; 0x90; 0x90; 0x90; 0xF0; (* 0*)
  0x20; 0x60; 0x20; 0x20; 0x70; (* 1*)
  0xF0; 0x10; 0xF0; 0x80; 0xF0; (* 2*)
  0xF0; 0x10; 0xF0; 0x10; 0xF0; (* 3*)
  0x90; 0x90; 0xF0; 0x10; 0x10; (* 4*)
  0xF0; 0x80; 0xF0; 0x10; 0xF0; (* 5*)
  0xF0; 0x80; 0xF0; 0x90; 0xF0; (* 6*)
  0xF0; 0x10; 0x20; 0x40; 0x40; (* 7*)
  0xF0; 0x90; 0xF0; 0x90; 0xF0; (* 8*)
  0xF0; 0x90; 0xF0; 0x10; 0xF0; (* 9*)
  0xF0; 0x90; 0xF0; 0x90; 0x90; (* A*)
  0xE0; 0x90; 0xE0; 0x90; 0xE0; (* B*)
  0xF0; 0x80; 0x80; 0x80; 0xF0; (* C*)
  0xE0; 0x90; 0x90; 0x90; 0xE0; (* D*)
  0xF0; 0x80; 0xF0; 0x80; 0xF0; (* E*)
  0xF0; 0x80; 0xF0; 0x80; 0x80  (* F*)
] |> List.map (fun a -> [%u8 a])

(* Load the font into memory *)
let load_font ~font:tff ~memory:mem =  
  List.iteri (fun i typ -> mem.(i) <- typ ) tff

(* Load program into memory *)
let load_program program memory =
  List.iteri (fun i code -> Bytes_U8.set memory (i + 0x200) code) program

let merge_opcodes b1 b2 = 
  let open Uint in
  let b2 = Uint8.to_int b2 |> Uint16.of_int in
  let opcode = Uint8.to_int b1 |> Uint16.of_int |> Uint16.shift_left 8 |> Uint16.logor b2 in
  opcode


(* Starting Instructions *)
(* and then do the ibm logo test *)


open Uint

type register = 
  {v: Uint8.t array;
   i: Uint12.t;
   pc: Uint16.t;
   sp: Uint8.t;
   dt: Uint8.t;
   st: Uint8.t;
}

type _ opcode = 
  | LD_I : Uint12.t -> register opcode 
  | CLS : unit opcode
  | RET : Uint8.t opcode
  | SYS : Uint12.t -> unit opcode
  | JP : Uint12.t -> register opcode
  | ADD : Uint4.t * Uint4.t -> Uint4.t opcode
  | ADD_V : Uint4.t * Uint8.t -> unit opcode 
  | DRAW : Uint4.t * Uint4.t * int -> unit opcode
  | LD_VX_KK : Uint4.t * Uint8.t -> unit opcode
type any_opcode = Any : 'a opcode -> any_opcode

let convert_2byte_list (opcode: Uint.Uint16.t) = 
  let q = opcode |> Uint.Uint16.to_int in
  let a = [%u4 q land 0xF000 ] in
  let b = [%u4 q land 0xFF00 ] in
  let c = [%u4 q land 0xF0F0 ] in
  let d = [%u4 q land 0xF00F ] in
  [a;b;c;d] |> List.map (Uint.Uint4.to_int) 

let int_of_list lst = 
  match lst with
    | a :: b :: c :: d :: _-> a * 16 * 16 * 16 + b * 16 * 16 + c * 16 + d
    | a :: b :: c :: _ -> a * 16 * 16 + b * 16 + c 
    | a :: b :: _ -> a * 16 + b
    | a :: _ ->  a
    | _ -> failwith "invalid format"

let convert b1 b2 =
  let open Uint in
  let opcode = merge_opcodes b1 b2 |> convert_2byte_list in
  if List.length opcode <> 4 then failwith "asset list should be of size 4";
  match opcode with
    | 0xA :: rest -> Any (LD_I [%u12 int_of_list rest])
    | 0x0 :: 0x0 :: 0xE :: 0xE :: _-> Any RET
    | 0x0 :: 0x0 :: 0x0 :: 0x0 :: _ -> Any CLS
    | 0x0 :: n -> Any (SYS [%u12 int_of_list n])
    | 0x1 :: n -> Any (JP [%u12 int_of_list n])
    | 0x8 :: vx :: vy :: 0x4 :: _ -> Any (ADD ([%u4 vx], [%u4 vy]))
    | 0xD :: vx :: vy :: width :: _ -> Any (DRAW ([%u4 vx], [%u4 vy], width))
    | 0x7 :: vx :: kk -> Any (ADD_V ([%u4 vx], [%u8 int_of_list kk]))
    | 0x6 :: vx :: kk -> Any (LD_VX_KK ([%u4 vx], [%u8 int_of_list kk]))
    | _ -> failwith "not yet implemented" 

(* registers *)
let v = Bytes_U8.make 0xF [%u8 0x0]

let init_registers () = 
  {
    v = Array.make 0xF [%u8 0x0];
    i = [%u12 0x0];
    pc = [%u16 0x200];
    sp = [%u8 0x0];
    dt = [%u8 0x0];
    st = [%u8 0x0];
    }


type memory = Uint8.t array 

  
let draw_sprite vx vy width ~registers:reg ~memory:mem = 
  let x,y = [%exp_u8 reg.v.(vx |> Uint4.to_int) land 63], [%exp_u8 reg.v.(vy |> Uint4.to_int) land 32] in
  let range = List.init width (fun i -> i) in  
  let sprite = List.map (fun i -> mem.(i) ) range in
  ()

let eval : type a. a opcode -> register -> memory -> a = fun op registers memory ->
      match op with
      (* | CLS -> () *)
      (* | ADD (vx, vy) -> [%exp_u4 vx + vy] *)
      | LD_I addr -> {registers with i=addr}
      | JP addr -> {registers with pc=[%exp_u16 Uint12.to_int addr |> Uint16.of_int]}
      | LD_VX_KK (reg,value) -> 
         registers.v.(reg |> Uint4.to_int) <- value
      | ADD_V (reg, value) ->
         let r = reg |> Uint4.to_int in
         registers.v.(r) <- [%exp_u8 registers.v.(r) + value]
      | DRAW (vx, vy, width) as info -> draw_sprite vx vy width ~registers ~memory
      | _ -> failwith "no match"

(* let decode op registers =  *)
(*     let (Any _op) = convert [%u8 0x00] [%u8 0xE0] in *)
(*     match op with *)
(*       | CLS -> let _ = eval op in registers *)
(*       | JP _ ->  *)
(*       | LD_VX_KK (reg,_) -> {registers with Bytes_U8.set v (Uint4.to_int reg) } *)
(*       | _ -> failwith "filed" *)

(* clear display *)
(* clear stack *)
(* clear registers V0-VF *)
(* clear memory *)

(* load fontset *)
(* TODO *)

let init_memory () =
  let m = Array.make 4096 [%u8 0x0] in
  load_font ~font:font_set ~memory:m;
  m

let emulate_cycle () = 
  let m = init_memory () in
  let instructions = [ LD_VX_KK ([%u4 0],[%u8 10]); LD_VX_KK ([%u4 1],[%u8 40]); DRAW ([%u4 0], [%u4 1], 3) ] in
  let registers = init_registers () in
  ()

let scale = 15 
let width, height = 64, 32 
open Tsdl
let or_exit = function
  | Error (`Msg e) -> Sdl.log "%s" e; exit 1
  | Ok x -> x


let setup_graphics () = 
  let gfx = Array.init (64*32) (fun _ -> [%u1 0b0]) in
  Sdl.init Sdl.Init.(video + events) |> or_exit;
  let w = Sdl.create_window ~w:(width * scale) ~h:(height * scale) "chip8" Sdl.Window.opengl |> or_exit in
  let render = Sdl.create_renderer w ~index:(-1) |> or_exit in 
  (* Sdl.render_clear render |> or_exit; *)
  (* clear_graphics render; *)
  (* draw_rect render; *)
  (render, gfx)
let draw_flag = true


let clear_graphics render = 
  Sdl.set_render_draw_color render 0 0 0 0 |> or_exit;
  Sdl.render_clear render |> or_exit
let draw_screen render gfx = 
  Sdl.set_render_draw_color render 255 0 0 0 |> or_exit;
  gfx.(0) <- [%u1 0b1];
  gfx |> Array.iteri (fun i b -> 
      if (Uint1.to_int b = 0b1) then begin 
        let rect = Sdl.Rect.create ~x:(scale * (i mod 64)) ~y:(scale * (i / 64)) ~w:scale ~h:scale in
        Sdl.render_fill_rect render (Some rect) |> or_exit;
      end 
);
  Sdl.render_present render


let draw_rect render = 
  Sdl.set_render_draw_color render 255 0 0 0 |> or_exit;
  let rect = Sdl.Rect.create ~x:0 ~y:0 ~w:(10 * scale) ~h:(10 * scale) in 
  Sdl.render_fill_rect render (Some rect) |> or_exit;
  Sdl.render_present render

let draw_graphics renderer gfx = 
  clear_graphics renderer;
  draw_screen renderer gfx

