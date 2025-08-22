[@@@ocaml.warning "-27-69-32"]

open Uint
include Opcode_types

(* some ppx so I can call these like functions not constructors *)

let merge_opcodes b1 b2 =
  let open Uint in
  let u8_to_u16 = fun a -> Uint8.to_int a |> Uint16.of_int in
  let b1, b2, eight = (u8_to_u16 b1, u8_to_u16 b2, 8) in
  [%exp_u16 (b1 lsl eight) lor b2]

(* TODO restirct the type to things other than int *)
type view =
  {q: int; a: int; b: int; c: int; d: int; x: int; y: int; nnn: int; kk: int}

let create_opcode_view opcode =
  let n1 q = (q lsr 12) land 0xF in
  let n2 q = (q lsr 8) land 0xF in
  let n3 q = (q lsr 4) land 0xF in
  let n4 q = q land 0xF in
  let nnn q = q land 0xFFF in
  let kk q = q land 0xFF in
  opcode |> Uint16.to_int
  |> fun q ->
  {q; a= n1 q; b= n2 q; c= n3 q; d= n4 q; nnn= nnn q; kk= kk q; x= n2 q; y= n3 q}

let[@ocaml.warning "-9"] read memory pc =
  let open Uint in
  let b1, b2 =
    (memory.(pc |> Uint16.to_int), memory.([%exp_u16 pc + 1] |> Uint16.to_int))
  in
  (* let opcode = merge_opcodes b1 b2 |> convert_2byte_list in *)
  let opcode = merge_opcodes b1 b2 in
  let view = create_opcode_view opcode in
  match view with
  | {q= 0x00E0} ->
      CLS
  | {q= 0x00EE} ->
      RET
  | {a= 0x1; nnn} ->
      JP (Imm12 nnn)
  | {a= 0x6; x; kk} ->
      LD_REG (Imm4 x, Imm8 kk)
  | {a= 0x7; x; kk} ->
      ADD_REG (Imm4 x, V (Imm4 x), Imm8 kk)
  | {a= 0xA; nnn} ->
      LD_I (Imm12 view.nnn)
  | {a= 0xD; x; y; d} ->
      DRAW (V (Imm4 x), V (Imm4 y), d)
  | {a= 0x3; x; kk} ->
      SE (V (Imm4 x), Imm8 kk)
  | {a= 0x4; x; kk} ->
      SNE (V (Imm4 x), Imm8 kk)
  | {a= 0x5; x; y} ->
      SE_X_Y (V (Imm4 x), V (Imm4 y))
  | {a= 0x9; x; y} ->
      SNE_X_Y (V (Imm4 x), V (Imm4 y))
  | {a= 0x2; nnn} ->
      CALL (Imm16 nnn)
  | {a= 0x8; x; y; d= 0x0} ->
      LD_X_Y (Imm4 x, V (Imm4 y))
  | {a= 0x8; x; y; d= 0x1} ->
      OR (Imm4 x, V (Imm4 x), V (Imm4 y))
  | {a= 0x8; x; y; d= 0x2} ->
      AND (Imm4 x, V (Imm4 x), V (Imm4 y))
  | {a= 0x8; x; y; d= 0x3} ->
      XOR (Imm4 x, V (Imm4 x), V (Imm4 y))
  | {a= 0x8; x; y; d= 0x4} ->
      ADD (Imm4 x, V (Imm4 x), V (Imm4 y))
  | {a= 0x8; x; y; d= 0x5} ->
      SUB (Imm4 x, V (Imm4 x), V (Imm4 y))
  | {a= 0x8; x; d= 0x6} ->
      SHR (Imm4 x, V (Imm4 x))
  | {a= 0x8; x; y; d= 0x7} ->
      SUBN (Imm4 x, V (Imm4 x), V (Imm4 y))
  | {a= 0x8; x; y; d= 0xE} ->
      SHL (Imm4 x, V (Imm4 x))
  | {a= 0xF; b; kk= 0x65} ->
      LD_I_MEM (Imm4 b)
  | {a= 0xF; b; kk= 0x55} ->
      LD_MEM_I (Imm4 b)
  | {a= 0xF; b; kk= 0x33} ->
      BINARY_I (V (Imm4 b))
  | {a= 0xF; x; kk= 0x1E} ->
      ADD_I (V (Imm4 x))
  | {a= 0xF; x; kk= 0x15} ->
      LD_DT (V (Imm4 x))
  | {a= 0xF; x; d= 0x0A} ->
      LD_KEY (Imm4 x)
  | {a= 0xF; x; kk= 0x07} ->
      LD_VX_DT (Imm4 x)
  | {a= 0xE; x; kk= 0x9E} ->
      SKP (V (Imm4 x))
  | {a= 0xE; x; kk= 0xA1} ->
      SKPNP (V (Imm4 x))
  | {a= 0xC; x; kk} ->
      RAND (Imm4 x, Imm8 kk)
  | {a= 0xF; x; kk= 0x29} ->
      FONT (Imm4 x)
  | {a= 0xF; x; kk= 0x18} ->
      LD_ST (Imm4 x)
  | {q} ->
      failwith (Printf.sprintf "not yet implemented: %4.4X" q)
(* registers *)

let last_timer_tick = ref (Tsdl.Sdl.get_ticks ())

type key_state = {mutable state: Uint4.t option}

let current_key = {state= None}

let set_keycode keycode = current_key.state <- keycode

let update_timers (registers : Registers.registers) =
  let now = Tsdl.Sdl.get_ticks () in
  if Int32.sub now !last_timer_tick >= 16l then (
    (* implemnte comparable for Uint *)
    if registers.dt |> Uint8.to_int > 0 then
      registers.dt <- [%exp_u8 registers.dt - 1] ;
    if registers.st |> Uint8.to_int > 0 then
      registers.st <- [%exp_u8 registers.st - 1] ;
    last_timer_tick := now )
