(* open Chip8 *)
let _ = "second binary" |> print_endline
(* let rr path =   *)
(*   let ic = open_in_bin path in *)
(*   let process_bytes () =  *)
(*     let len = in_channel_length ic in *)
(*     let bytes = really_input_string ic len |> Bytes.of_string in *)
(*     let memory = Array.init (Bytes.length bytes) (fun i -> [%u8 Bytes.get bytes i]) in *)
(*     memory *)
(*   in *)
(*   Fun.protect ~finally:(fun () -> close_in_noerr ic) *)
(*   process_bytes *)
  
(* (fun () -> let len = in_channel_length ic in really_input_string ic len |> Bytes.of_string |> Bytes.fold_left (Array.init) ) *)



