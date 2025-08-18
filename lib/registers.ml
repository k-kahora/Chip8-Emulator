open Uint

type registers = 
  {v: Uint8.t array;
   i: Uint12.t;
   pc: Uint16.t;
   sp: Uint8.t;
   mutable dt: Uint8.t;
   mutable st: Uint8.t;
}

let init_registers () = 
  let v = Array.make 16 [%u8 0x0] in
  {
    v;
    i = [%u12 0];
    pc = [%u16 0x200];
    sp = [%u8 0x0];
    dt = [%u8 0x0];
    st = [%u8 0x0];
    }
