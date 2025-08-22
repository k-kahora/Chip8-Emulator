let font_set =
  [ 0xF0
  ; 0x90
  ; 0x90
  ; 0x90
  ; 0xF0
  ; (* 0 00 *)
    0x20
  ; 0x60
  ; 0x20
  ; 0x20
  ; 0x70
  ; (* 1 05*)
    0xF0
  ; 0x10
  ; 0xF0
  ; 0x80
  ; 0xF0
  ; (* 2 0A*)
    0xF0
  ; 0x10
  ; 0xF0
  ; 0x10
  ; 0xF0
  ; (* 3 0F*)
    0x90
  ; 0x90
  ; 0xF0
  ; 0x10
  ; 0x10
  ; (* 4 14*)
    0xF0
  ; 0x80
  ; 0xF0
  ; 0x10
  ; 0xF0
  ; (* 5 19*)
    0xF0
  ; 0x80
  ; 0xF0
  ; 0x90
  ; 0xF0
  ; (* 6 1D*)
    0xF0
  ; 0x10
  ; 0x20
  ; 0x40
  ; 0x40
  ; (* 7*)
    0xF0
  ; 0x90
  ; 0xF0
  ; 0x90
  ; 0xF0
  ; (* 8*)
    0xF0
  ; 0x90
  ; 0xF0
  ; 0x10
  ; 0xF0
  ; (* 9*)
    0xF0
  ; 0x90
  ; 0xF0
  ; 0x90
  ; 0x90
  ; (* A*)
    0xE0
  ; 0x90
  ; 0xE0
  ; 0x90
  ; 0xE0
  ; (* B*)
    0xF0
  ; 0x80
  ; 0x80
  ; 0x80
  ; 0xF0
  ; (* C*)
    0xE0
  ; 0x90
  ; 0x90
  ; 0x90
  ; 0xE0
  ; (* D*)
    0xF0
  ; 0x80
  ; 0xF0
  ; 0x80
  ; 0xF0
  ; (* E*)
    0xF0
  ; 0x80
  ; 0xF0
  ; 0x80
  ; 0x80 (* F*)
  ]
  |> List.map (fun a -> [%u8 a])
;;

let load_font ~font:tff memory =
  List.iteri (fun i typ -> memory.(i) <- typ) tff;
  memory
;;

let memory = Array.make 4096 [%u8 0x0] |> load_font ~font:font_set

let load_program rom =
  let rom_length = Array.length rom in
  Array.blit rom 0 memory 0x200 rom_length;
  memory
;;

module [@ocaml.warning "-9-32"] MutableStack : sig
  type 'a t

  val empty : unit -> 'a t
  val push : 'a t -> 'a -> unit
  val pop : 'a t -> unit
  val peek : 'a t -> 'a
end = struct
  type 'a node =
    { value : 'a
    ; next : 'a node option
    }

  exception Empty

  type 'a t = { mutable top : 'a node option }

  let empty () = { top = None }
  let push stack item = stack.top <- Some { value = item; next = stack.top }

  let pop stack =
    match stack.top with
    | Some { next } -> stack.top <- next
    | None -> raise Empty
  ;;

  let peek stack =
    match stack.top with
    | Some { value } -> value
    | None -> raise Empty
  ;;
end

let stack : Uint.Uint16.t MutableStack.t = MutableStack.empty ()
