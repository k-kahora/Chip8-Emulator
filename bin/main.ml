(* open Ppxlib *)
[@@@ocaml.warning "-32-27-37-34-69"]
open Chip8

let last_tick = ref 0.
let tick_speed = 1./.360.

let scale = 15
let width = 64
let height = 32

(* open Tsdl *)

(* let or_exit = function *)
(*   | Error (`Msg e) -> Sdl.log "%s" e; exit 1 *)
(*   | Ok x -> x *)

(* let clear_graphics render =  *)
(*   Sdl.set_render_draw_color render 0 0 0 0 |> or_exit; *)
(*   Sdl.render_clear render |> or_exit *)

(* let draw_rect render =  *)
(*   Sdl.set_render_draw_color render 255 0 0 0 |> or_exit; *)
(*   let rect = Sdl.Rect.create ~x:0 ~y:0 ~w:(10 * scale) ~h:(10 * scale) in  *)
(*   Sdl.render_fill_rect render (Some rect) |> or_exit *)


(* let init_graphics () =  *)
(*   let open Tsdl in *)
(*   Sdl.init Sdl.Init.(video + events) |> or_exit; *)
(*   let w = Sdl.create_window ~w:(width * scale) ~h:(height * scale) "chip8" Sdl.Window.opengl |> or_exit in *)
(*   let render = Sdl.create_renderer w ~index:(-1) |> or_exit in  *)
(*   (\* Sdl.render_clear render |> or_exit; *\) *)
(*   clear_graphics render; *)
(*   draw_rect render; *)
(*   render *)

(* let _ =  *)
(* let render = init_graphics () in *)
(* Sdl.render_present render; *)
(* Sdl.delay 3000l *)


(* Chip8 begins here *)
(* (\* let game_loop () =  *\) *)
(* (\*   let _ = setup_graphics () in *\) *)
(* (\*   let _ = setup_input () in *\) *)
(* (\*   let chip8 = Chip8.setup () |> load_game "pong" in *\) *)
(* (\*   while true do *\) *)
(* (\*     chip8.emulate_cycle (); *\) *)
(* (\*     if chip8.draw_flag then *\) *)
(* (\*       chip8.draw_graphics; *\) *)
(* (\*     else *\) *)
(* (\*       () *\) *)
(* (\*     chip8.set_keys () *\) *)
(* (\*   done *\) *)
let[@ocaml.warning "-26"] game_loop () = 
  let render,gfx,registers = Chip.setup_graphics () in
  let ibm = Read_rom.rr "/home/malcolm/Projects/ocaml/chip8/chip8/roms/ibm.ch8" in
  let splash = Read_rom.rr "/home/malcolm/Projects/ocaml/chip8/chip8/roms/splash_screen.ch8" in
  let happy = Read_rom.rr "/home/malcolm/Projects/ocaml/chip8/chip8/roms/happy.ch8" in
  let corax = Read_rom.rr "/home/malcolm/Projects/ocaml/chip8/chip8/roms/3-corax+.ch8" in
  let keypad = Read_rom.rr "/home/malcolm/Projects/ocaml/chip8/chip8/roms/keypad.ch8" in
  let opcode_test = Read_rom.rr "/home/malcolm/Projects/ocaml/chip8/chip8/roms/test_opcode.ch8" in
  let tetris = Read_rom.rr "/home/malcolm/Projects/ocaml/chip8/chip8/roms/tetris.ch8" in
  let pong = Read_rom.rr "/home/malcolm/Projects/ocaml/chip8/chip8/roms/pong.ch8" in
  let memory = Memory.load_program pong in
  let rec game_loop' gfx registers =  
    Chip.handle_event (); 
    Instruction.update_timers registers;
    if Unix.gettimeofday () -. !last_tick >= tick_speed then (
    let gfx, registers = Chip.tick gfx registers memory in
    last_tick := Unix.gettimeofday ();
    if Chip.draw_flag then 
      (Chip.draw_graphics render gfx;
      game_loop' gfx registers)
    else
      game_loop' gfx registers
    ) else
      game_loop' gfx registers
  in
  game_loop' gfx registers 

let _ = game_loop ()

let corax = Read_rom.rr "/home/malcolm/Downloads/3-corax+.ch8"
    
let print_rom rom =
  Array.iteri (fun i a -> Uint.Uint8.to_int a |> if i mod 2 <> 0 then Printf.printf "%2.2X\n" else Printf.printf "%2.2X") rom

let () = print_rom corax
