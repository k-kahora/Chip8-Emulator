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

type registers = 
  {v: Uint8.t array;
   i: Uint12.t;
   pc: Uint16.t;
   sp: Uint8.t;
   dt: Uint8.t;
   st: Uint8.t;
}

type _ arg = 
  | V : Uint4.t -> Uint8.t arg
  | Imm12 : Uint12.t -> Uint12.t arg
  | Imm4 : Uint4.t -> Uint4.t arg
  | Imm8 : Uint8.t -> Uint8.t arg

let eval_arg : type a. registers -> a arg -> a = fun reg arg ->
  match arg with
  | Imm12 a -> a
  | Imm4 a -> a
  | Imm8 a -> a
  | V hex -> reg.v.(hex |> Uint4.to_int) 

type opcode = 
  | CLS
  | JP of Uint12.t arg
  | LD_REG of Uint4.t arg * Uint8.t arg
  | ADD_REG of Uint4.t arg * Uint8.t arg * Uint8.t arg
  | LD_I of Uint12.t arg
  | DRAW of Uint8.t arg * Uint8.t arg * int

let eval opcode ~registers:reg = 
  match opcode with
  | DRAW (x, y, width) -> let x,y = eval_arg reg x, eval_arg reg y in let _ = (width,x,y) in reg
  | _ -> failwith "failed"

(* TODO restirct the type to things other than int *)
type view = {
    q : int;
    a : int;
    b : int;
    c : int;
    d : int;
    x : Uint4.t;
    y : Uint4.t;
    nnn : Uint12.t;
    kk : Uint8.t;
}

let create_opcode_view opcode = 
  let n1 q = q lsr 12 land 0xF in
  let n2 q = q lsr 8 land 0xF in
  let n3 q = q lsr 4 land 0xF in
  let n4 q = q land 0xF in
  let nnn q = [%u12 q land 0xFFF] in
  let kk q = [%u8 q land 0xFF] in
  opcode |> Uint16.to_int |> fun q -> {q; a = n1 q; b = n2 q; c = n3 q; d = n4 q; nnn = nnn q; kk = kk q; x = [%u4 n2 q]; y = [%u4 n3 q]}


let[@ocaml.warning "-9"] convert b1 b2 =
  let open Uint in
  (* let opcode = merge_opcodes b1 b2 |> convert_2byte_list in *)
  let opcode = merge_opcodes b1 b2 in
  let view = create_opcode_view opcode in
  match view with
    | {q=0x00E0;nnn} -> JP (Imm12 nnn)
    | {a=0x1;nnn} -> JP (Imm12 nnn)
    | {a=0x6; x; kk} ->  LD_REG (Imm4 x, Imm8 kk) 
    | {a=0x7; x; kk} -> ADD_REG (Imm4 x, V x, Imm8 kk )
    | {a=0xA; nnn} -> LD_I (Imm12 view.nnn)
    | {a=0xD; x;y;d} -> DRAW (V x, V y, d)
    | _ -> failwith "not yet implemented" 

  
(* let convert b1 b2 = *)
(*   let open Uint in *)
(*   (\* let opcode = merge_opcodes b1 b2 |> convert_2byte_list in *\) *)
(*   let opcode = merge_opcodes b1 b2 in *)
(*   let view = create_opcode_view opcode in *)
(*   match Uint4.(to_int view.a, to_int view.b, to_int view.c, to_int view.d) with *)
(*     | 0x0,0x0,0xE,0x0 -> JP (Imm12 view.nnn) *)
(*     | 0x1,_,_,_ -> JP (Imm12 view.nnn) *)
(*     | 0x6,_,_,_ ->  LD_REG (Imm4 view.x, Imm8 view.kk)  *)
(*     | 0x7,_,_,_ -> ADD_REG (Imm4 view.x, V [%u4 x], Imm8 view.kk ) *)
(*     | 0xA,_,_,_ -> LD_I (Imm12 view.nnn) *)
(*     | _ -> failwith "not yet implemented"  *)

(* registers *)
let v = Bytes_U8.make 0xF [%u8 0x0]

let init_registers () = 
  let v = Array.make 0xF [%u8 0x0] in
  v.(0) <- [%u8 5];
  v.(1) <- [%u8 6];
  {
    v;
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
  let registers = init_registers () in
  let (w,x,y) = eval (DRAW (V [%u4 0], V [%u4 1], 1000)) ~registers in
  
  Uint8.to_string x |> print_endline;
  Uint8.to_string y |> print_endline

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

