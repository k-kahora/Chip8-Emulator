val load_program : Uint.Uint8.t array -> Uint.Uint8.t array

val memory : Uint.Uint8.t array


module MutableStack : sig
  type 'a t
  val empty : unit -> 'a t
  val push : 'a t -> 'a -> unit
  val pop : 'a t -> unit
  val peek : 'a t -> 'a
end

val stack : Uint.Uint16.t MutableStack.t
