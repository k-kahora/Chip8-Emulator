[@@@ocaml.warning "-33-26-27"]

(* Load the font into memory *)

(* Load program into memory *)
(* let load_program program memory = *)
(*   List.iteri (fun i code -> Bytes_U8.set memory (i + 0x200) code) program *)

(* Starting Instructions *)
(* and then do the ibm logo test *)

open Uint
open Registers
open Tsdl

let scale = 15

let width, height = (64, 32)

let or_exit = function Error (`Msg e) -> Sdl.log "%s" e ; exit 1 | Ok x -> x

let draw_flag = true

let registers = init_registers ()

let setup_graphics () =
  let gfx = Array.init (64 * 32) (fun _ -> [%u1 0b0]) in
  Sdl.init Sdl.Init.(video + events) |> or_exit ;
  let w =
    Sdl.create_window ~w:(width * scale) ~h:(height * scale) "chip8"
      Sdl.Window.opengl
    |> or_exit
  in
  let render = Sdl.create_renderer w ~index:(-1) |> or_exit in
  (* Sdl.render_clear render |> or_exit; *)
  (* clear_graphics render; *)
  (* draw_rect render; *)
  (render, gfx, registers)

let clear_graphics render =
  Sdl.set_render_draw_color render 0 0 0 0 |> or_exit ;
  Sdl.render_clear render |> or_exit

let draw_screen render gfx =
  Sdl.set_render_draw_color render 255 0 0 0 |> or_exit ;
  gfx
  |> Array.iteri (fun i b ->
         if Uint1.to_int b = 0b1 then
           let rect =
             Sdl.Rect.create
               ~x:(scale * (i mod 64))
               ~y:(scale * (i / 64))
               ~w:scale ~h:scale
           in
           Sdl.render_fill_rect render (Some rect) |> or_exit ) ;
  Sdl.render_present render

let handle_event () =
  let event = Sdl.Event.create () in
  let set_code_some = fun a -> Instruction.set_keycode (Some a) in
  let set_code_none () = Instruction.set_keycode None in
  let print_current_key () =
    Instruction.current_key.state
    |> Option.value ~default:[%u4 7]
    |> Uint4.to_int |> Printf.printf "%1X"
  in
  if Sdl.poll_event (Some event) then
    match Sdl.Event.(get event typ |> enum) with
    | `Key_down -> (
        let scancode = Sdl.Event.(get event keyboard_scancode) in
        print_endline "key_down" ;
        match Sdl.Scancode.enum scancode with
        | `K1 ->
            set_code_some [%u4 0x1]
        | `K2 ->
            set_code_some [%u4 0x2]
        | `K3 ->
            set_code_some [%u4 0x3]
        | `K4 ->
            set_code_some [%u4 0xC]
        | `Q ->
            set_code_some [%u4 0x4]
        | `W ->
            set_code_some [%u4 0x5]
        | `E ->
            set_code_some [%u4 0x6]
        | `R ->
            set_code_some [%u4 0xD]
        | `A ->
            set_code_some [%u4 0x7]
        | `S ->
            set_code_some [%u4 0x8]
        | `D ->
            set_code_some [%u4 0x9]
        | `F ->
            set_code_some [%u4 0xE]
        | `Z ->
            set_code_some [%u4 0xA]
        | `X ->
            set_code_some [%u4 0x0]
        | `C ->
            set_code_some [%u4 0xB]
        | `V ->
            set_code_some [%u4 0xF]
        | `Escape ->
            exit 0
        | _ ->
            () )
    | `Key_up ->
        print_endline "\n" ; set_code_none () ; print_endline "key_up"
    | `Quit ->
        ()
    | _ ->
        ()

let increment_pc (reg, instruction) =
  match instruction with
  | `Next ->
      {reg with pc= [%exp_u16 reg.pc + 2]}
  | `Skip ->
      {reg with pc= [%exp_u16 reg.pc + 4]}
  | `Nothing ->
      reg

let tick graphics registers memory =
  let instruction = Instruction.read memory registers.pc in
  let r = Eval.eval instruction ~registers ~graphics ~memory |> increment_pc in
  (graphics, r)

let draw_rect render =
  Sdl.set_render_draw_color render 0 0 255 0 |> or_exit ;
  let rect =
    Sdl.Rect.create ~x:(63 * scale) ~y:(31 * scale) ~w:(5 * scale) ~h:(5 * scale)
  in
  Sdl.render_fill_rect render (Some rect) |> or_exit ;
  Sdl.render_present render

let draw_graphics renderer gfx =
  clear_graphics renderer ; draw_screen renderer gfx
(* draw_rect renderer *)
