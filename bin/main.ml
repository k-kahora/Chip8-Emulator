(* open Ppxlib *)

[@@@ocaml.warning "-32-27-37-34-69"]

open Chip8

let last_tick = ref 0.
let tick_speed = 1. /. 360.
let scale = 15
let width = 64
let height = 32

let[@ocaml.warning "-26"] game_loop () =
  let render, gfx, registers = Chip.setup_graphics () in
  let ibm = Read_rom.rr "/home/malcolm/Projects/ocaml/chip8/chip8/roms/ibm.ch8" in
  let splash =
    Read_rom.rr "/home/malcolm/Projects/ocaml/chip8/chip8/roms/splash_screen.ch8"
  in
  let happy = Read_rom.rr "/home/malcolm/Projects/ocaml/chip8/chip8/roms/happy.ch8" in
  let corax = Read_rom.rr "/home/malcolm/Projects/ocaml/chip8/chip8/roms/3-corax+.ch8" in
  let keypad = Read_rom.rr "/home/malcolm/Projects/ocaml/chip8/chip8/roms/keypad.ch8" in
  let opcode_test =
    Read_rom.rr "/home/malcolm/Projects/ocaml/chip8/chip8/roms/test_opcode.ch8"
  in
  let tetris = Read_rom.rr "/home/malcolm/Projects/ocaml/chip8/chip8/roms/tetris.ch8" in
  let pong = Read_rom.rr "/home/malcolm/Projects/ocaml/chip8/chip8/roms/pong.ch8" in
  let rockto =
    Read_rom.rr "/home/malcolm/Projects/ocaml/chip8/chip8/roms/random_number_test.ch8"
  in
  let memory = Memory.load_program tetris in
  let rec game_loop' gfx registers =
    Chip.handle_event ();
    Instruction.update_timers registers;
    if Unix.gettimeofday () -. !last_tick >= tick_speed
    then (
      let gfx, registers = Chip.tick gfx registers memory in
      last_tick := Unix.gettimeofday ();
      if Chip.draw_flag
      then (
        Chip.draw_graphics render gfx;
        game_loop' gfx registers)
      else game_loop' gfx registers)
    else game_loop' gfx registers
  in
  game_loop' gfx registers
;;

let _ = game_loop ()

let print_rom rom =
  Array.iteri
    (fun i a ->
       Uint.Uint8.to_int a
       |> if i mod 2 <> 0 then Printf.printf "%2.2X\n" else Printf.printf "%2.2X")
    rom
;;
