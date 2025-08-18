include module type of Opcode_types

val read : Uint.Uint8.t array -> Uint.Uint16.t -> opcode

type key_state = {mutable state: Uint.Uint4.t option}

val update_timers : Registers.registers -> unit

val current_key : key_state

val set_keycode : Uint.Uint4.t option -> unit
