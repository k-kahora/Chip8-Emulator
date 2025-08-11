open Uint

type registers = 
  {v: Uint8.t array;
   i: Uint12.t;
   pc: Uint16.t;
   sp: Uint8.t;
   dt: Uint8.t;
   st: Uint8.t;
}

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
