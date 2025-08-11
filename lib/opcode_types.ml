open Uint

type _ arg = 
  | V : Uint4.t arg -> Uint8.t arg
  | Imm12 : int -> Uint12.t arg
  | Imm4 : int -> Uint4.t arg
  | Imm8 : int -> Uint8.t arg

type opcode = 
  | CLS
  | JP of Uint12.t arg
  | LD_REG of Uint4.t arg * Uint8.t arg
  | ADD_REG of Uint4.t arg * Uint8.t arg * Uint8.t arg
  | LD_I of Uint12.t arg
  | DRAW of Uint8.t arg * Uint8.t arg * int
  | SE of Uint8.t arg * Uint8.t arg
  | SNE of Uint8.t arg * Uint8.t arg
  | SE_X_Y of Uint8.t arg * Uint8.t arg
