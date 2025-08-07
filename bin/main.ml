(* open Ppxlib *)
[@@@ocaml.warning "-32-27-37-34-69"]

let last_tick = ref 0.

let scale = 15
let width = 64
let height = 32

open Tsdl

let or_exit = function
  | Error (`Msg e) -> Sdl.log "%s" e; exit 1
  | Ok x -> x

let clear_graphics render = 
  Sdl.set_render_draw_color render 0 0 0 0 |> or_exit;
  Sdl.render_clear render |> or_exit

let draw_rect render = 
  Sdl.set_render_draw_color render 255 0 0 0 |> or_exit;
  let rect = Sdl.Rect.create ~x:0 ~y:0 ~w:(10 * scale) ~h:(10 * scale) in 
  Sdl.render_fill_rect render (Some rect) |> or_exit


let init_graphics () = 
  let open Tsdl in
  Sdl.init Sdl.Init.(video + events) |> or_exit;
  let w = Sdl.create_window ~w:(width * scale) ~h:(height * scale) "chip8" Sdl.Window.opengl |> or_exit in
  let render = Sdl.create_renderer w ~index:(-1) |> or_exit in 
  (* Sdl.render_clear render |> or_exit; *)
  clear_graphics render;
  draw_rect render;
  render

let _ = 
let render = init_graphics () in
Sdl.render_present render;
Sdl.delay 3000l


(* Chip8 begins here *)

let memory_size = 4096
(*
Memory map -> 0x000 - 0x1FF -> Chip8 interpretre (in our case font set in emu) 
Memory map -> 0x050 - 0x0A0 -> Built in 4x5 pixel font set (0-F)
Memory map -> 0x200 - 0xFFF -> Program ROM and work ROM
*)

let memory = Bytes.create memory_size 
let reg = Bytes.create 15 

type chip8 = 
{
    v: Bytes.t;
    i: Chip8.Uint.Uint12.t;
    pc: Chip8.Uint.Uint12.t;
    delay_timer: Chip8.Uint.Uint8.t;
    sound_time: Chip8.Uint.Uint8.t;
}

let height, width = 32,64
let stack = Stack.create ()
let sp = 0 (* 0-15 *)
let key = 0 (* 0-15 *)

(* let game_loop () =  *)
(*   let _ = setup_graphics () in *)
(*   let _ = setup_input () in *)
(*   let chip8 = Chip8.setup () |> load_game "pong" in *)
(*   while true do *)
(*     chip8.emulate_cycle (); *)
(*     if chip8.draw_flag then *)
(*       chip8.draw_graphics; *)
(*     else *)
(*       () *)
(*     chip8.set_keys () *)
(*   done *)




let gfx = Array.init (width * height) (fun i -> 0)
