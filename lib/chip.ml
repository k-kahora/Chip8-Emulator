[@@@ocaml.warning "-33-26-27"]

let font_set = 
[
  0xF0; 0x90; 0x90; 0x90; 0xF0; (* 0 00 *)
  0x20; 0x60; 0x20; 0x20; 0x70; (* 1 05*)
  0xF0; 0x10; 0xF0; 0x80; 0xF0; (* 2 0A*)
  0xF0; 0x10; 0xF0; 0x10; 0xF0; (* 3 0F*)
  0x90; 0x90; 0xF0; 0x10; 0x10; (* 4 14*)
  0xF0; 0x80; 0xF0; 0x10; 0xF0; (* 5 19*)
  0xF0; 0x80; 0xF0; 0x90; 0xF0; (* 6 1D*)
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
(* let load_program program memory = *)
(*   List.iteri (fun i code -> Bytes_U8.set memory (i + 0x200) code) program *)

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
  | V : Uint4.t arg -> Uint8.t arg
  | Imm12 : int -> Uint12.t arg
  | Imm4 : int -> Uint4.t arg
  | Imm8 : int -> Uint8.t arg

let rec eval_arg : type a. r:registers -> a arg -> a = fun ~r -> function
  | Imm12 a -> [%u12 a]
  | Imm4 a -> [%u4 a]
  | Imm8 a -> [%u8 a]
  | V hex -> r.v.(eval_arg ~r hex |> Uint4.to_int )

(* some ppx so I can call these like functions not constructors *)
type opcode = 
  | CLS
  | JP of Uint12.t arg
  | LD_REG of Uint4.t arg * Uint8.t arg
  | ADD_REG of Uint4.t arg * Uint8.t arg * Uint8.t arg
  | LD_I of Uint12.t arg
  | DRAW of Uint8.t arg * Uint8.t arg * int

(* TODO restirct the type to things other than int *)
type view = {
    q : int;
    a : int;
    b : int;
    c : int;
    d : int;
    x : int;
    y : int;
    nnn : int;
    kk : int;
}

let create_opcode_view opcode = 
  let n1 q = q lsr 12 land 0xF in
  let n2 q = q lsr 8 land 0xF in
  let n3 q = q lsr 4 land 0xF in
  let n4 q = q land 0xF in
  let nnn q = q land 0xFFF in
  let kk q = q land 0xFF in
  opcode |> Uint16.to_int |> fun q -> {q; a = n1 q; b = n2 q; c = n3 q; d = n4 q; nnn = nnn q; kk = kk q; x = n2 q; y = n3 q}

let[@ocaml.warning "-9"] read memory pc =
  let open Uint in
  let b1,b2 = memory.(pc |> Uint16.to_int), memory.([%exp_u16 pc + 1] |> Uint16.to_int) in
  (* let opcode = merge_opcodes b1 b2 |> convert_2byte_list in *)
  let opcode = merge_opcodes b1 b2 in
  let view = create_opcode_view opcode in
  Printf.printf "opocde -> %X\n" (opcode |> Uint16.to_int);
  match view with
    | {q=0x00E0} -> CLS
    | {a=0x1;nnn} -> JP (Imm12 nnn)
    | {a=0x6; x; kk} ->  LD_REG (Imm4 x, Imm8 kk) 
    | {a=0x7; x; kk} -> ADD_REG (Imm4 x, V (Imm4 x), Imm8 kk )
    | {a=0xA; nnn} -> LD_I (Imm12 view.nnn)
    | {a=0xD; x;y;d} -> DRAW (V (Imm4 x), V (Imm4 y), d)
    | _ -> failwith "not yet implemented" 
(* registers *)

let init_registers () = 
  let v = Array.make 0xF [%u8 0x0] in
  {
    v;
    i = [%u12 75];
    pc = [%u16 0x200];
    sp = [%u8 0x0];
    dt = [%u8 0x0];
    st = [%u8 0x0];
    }

let draw_sprite x y width ~registers:r ~memory:mem ~graphics:gfx = 
  let x,y = eval_arg ~r x |> Uint8.to_int, eval_arg ~r y |> Uint8.to_int in
  let starting_adress = r.i |> Uint12.to_int in
  let range = List.init (width - 1) (fun i -> [%u12 i + starting_adress] |> Uint12.to_int) in
  let sprite = List.map (fun i -> mem.(i) ) range in
  sprite |> List.iteri (fun j row ->
    for bit = 0 to 8 do 
      if ((row |> Uint8.to_int) land (0x80 lsr bit) ) <> 0x0 then
        (*NOTE need to set carry register*)
        let position = x + bit + ((y + j) * 64) in
        gfx.(position) <- [%u1 (gfx.(position) |> Uint1.to_int) lxor 0b1]
        (* gfx.(position) <- [%u1 0b1] *)
    done
  );
  ()

let eval opcode ~registers:r ~memory ~graphics = 
  r.pc |> Uint16.to_int |> Printf.printf "pc -> %X";
  (* print_int 10; *)
  (* NOTE despartly need a ppx to print out instructions so I know which one I am missing in a match statement *)
  match opcode with
  | DRAW (x, y, width) -> draw_sprite x y width ~registers:r ~memory ~graphics; (r,`Next)
  | LD_REG (x, value) -> r.v.(eval_arg ~r x |> Uint4.to_int) <- eval_arg ~r value ; (r, `Next)
  | CLS -> (); (r, `Next) (* Set gfx to all 0 here *)
  | JP x -> let pc = [%u16 eval_arg ~r x |> Uint12.to_int] in ({r with pc}, `Skip)
  | LD_I addr -> ({r with i=(eval_arg ~r addr)}, `Next)
  | ADD_REG (a, b, c) -> 
     (
       let v_addr,v_value,value = eval_arg ~r a, eval_arg ~r b, eval_arg ~r c in
       r.v.(v_addr |> Uint4.to_int) <- [%exp_u8 v_value + value ];
       (r, `Next)
     )
  (* | _ -> failwith "Not yet implemnted" *)
(* TODO *)

let init_memory () =
  let m = Array.make 4096 [%u8 0x0] in
  load_font ~font:font_set ~memory:m;
  m

open Tsdl
let scale = 15 
let width, height = 64, 32 

let or_exit = function
  | Error (`Msg e) -> Sdl.log "%s" e; exit 1
  | Ok x -> x

let draw_flag = true

let load_program rom memory = 
  let rom_length = Array.length rom in
  Array.blit rom 0 memory 0x200 rom_length;
  memory

let instructions = [LD_REG ( Imm4 0x0, Imm8 5); LD_REG (Imm4 0x1, Imm8 5); DRAW (V (Imm4 0x0), V (Imm4 0x0), 6) ] 
let rom = Read_rom.rr "/home/malcolm/Downloads/ibm.ch8"
let m = init_memory () |> load_program rom
(* let () = Array.iter (fun b -> Uint8.to_int b |> Printf.printf "%#2.2X\n" ) m *)
let registers = init_registers () 


let setup_graphics () = 
  let gfx = Array.init (64*32) (fun _ -> [%u1 0b0]) in
  Sdl.init Sdl.Init.(video + events) |> or_exit;
  let w = Sdl.create_window ~w:(width * scale) ~h:(height * scale) "chip8" Sdl.Window.opengl |> or_exit in
  let render = Sdl.create_renderer w ~index:(-1) |> or_exit in 
  (* Sdl.render_clear render |> or_exit; *)
  (* clear_graphics render; *)
  (* draw_rect render; *)
  (render, gfx, registers)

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
let increment_pc (reg, instruction) = 
    match instruction with
    | `Next -> {reg with pc=[%exp_u16 reg.pc + 2]}
    | `Skip -> {reg with pc=[%exp_u16 reg.pc]}

let tick graphics registers  = 
  let instruction = read m registers.pc in 
  let r = eval instruction ~registers ~graphics ~memory:m |> increment_pc in
  (graphics,r)


let draw_rect render = 
  Sdl.set_render_draw_color render 255 0 0 0 |> or_exit;
  let rect = Sdl.Rect.create ~x:0 ~y:0 ~w:(10 * scale) ~h:(10 * scale) in 
  Sdl.render_fill_rect render (Some rect) |> or_exit;
  Sdl.render_present render

let draw_graphics renderer gfx = 
  clear_graphics renderer;
  draw_screen renderer gfx

