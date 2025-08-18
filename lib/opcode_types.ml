open Uint

type _ arg = 
  | V : Uint4.t arg -> Uint8.t arg
  | Imm16 : int -> Uint16.t arg
  | Imm12 : int -> Uint12.t arg
  | Imm4 : int -> Uint4.t arg
  | Imm8 : int -> Uint8.t arg

type opcode = 
  | CLS
  | RET
  | CALL of Uint16.t arg (* NOTE shoulb be 12 but pc is a u16 *)
  | JP of Uint12.t arg
  | LD_REG of Uint4.t arg * Uint8.t arg
  | ADD_REG of Uint4.t arg * Uint8.t arg * Uint8.t arg
  | LD_I of Uint12.t arg
  | DRAW of Uint8.t arg * Uint8.t arg * int
  | SE of Uint8.t arg * Uint8.t arg
  | SNE of Uint8.t arg * Uint8.t arg
  | SE_X_Y of Uint8.t arg * Uint8.t arg
  | SNE_X_Y of Uint8.t arg * Uint8.t arg
  | LD_X_Y of Uint4.t arg * Uint8.t arg
  | OR of Uint4.t arg * Uint8.t arg * Uint8.t arg
  | AND of Uint4.t arg * Uint8.t arg * Uint8.t arg
  | XOR of Uint4.t arg * Uint8.t arg * Uint8.t arg
  | ADD of Uint4.t arg * Uint8.t arg * Uint8.t arg
  | SUB of Uint4.t arg * Uint8.t arg * Uint8.t arg
  | SHR of Uint4.t arg * Uint8.t arg 
  | SHL of Uint4.t arg * Uint8.t arg 
  | SUBN of Uint4.t arg * Uint8.t arg * Uint8.t arg
  | LD_I_MEM of Uint4.t arg
  | LD_MEM_I of Uint4.t arg
  | BINARY_I of Uint8.t arg
  | ADD_I of Uint8.t arg
  | LD_DT of Uint8.t arg
  | LD_VX_DT of Uint4.t arg
  | SKP of Uint8.t arg
  | SKPNP of Uint8.t arg
  | LD_KEY of Uint4.t arg
  | RAND of Uint4.t arg * Uint8.t arg
  | FONT of Uint4.t arg
  | LD_ST of Uint4.t arg

