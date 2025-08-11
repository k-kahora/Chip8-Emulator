(* open Uint *)
let rr path =  
  (* let open Uint in *)
  (* let _ = Uint8.(+) in (\* NOTE change this to a warning ignore *\) *)
  let ic = open_in_bin path in
  let process_bytes () = 
    let len = in_channel_length ic in
    let _ = [%u8 10] in
    let bytes = really_input_string ic len |> Bytes.of_string in
    let memory = Array.init (Bytes.length bytes) (fun i -> [%u8 Bytes.get bytes i |> int_of_char ]) in
    memory
  in
  Fun.protect ~finally:(fun () -> close_in_noerr ic)
  process_bytes
  
(* (fun () -> let len = in_channel_length ic in really_input_string ic len |> Bytes.of_string |> Bytes.fold_left (Array.init) ) *)



(* let _ = rr "/home/malcolm/Downloads/ibm.ch8" |> Bytes.iter (fun a -> int_of_char a |> Printf.printf "%2.2X\n") *)

