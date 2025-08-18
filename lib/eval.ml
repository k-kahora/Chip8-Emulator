open Instruction
open Uint
open Registers

let released = ref false 

let rec eval_arg : type a. r:registers -> a arg -> a = fun ~r -> function
                                                              | Imm12 a -> [%u12 a]
                                                              | Imm16 a -> [%u16 a]
                                                              | Imm4 a -> [%u4 a]
                                                              | Imm8 a -> [%u8 a]
                                                              | V hex -> r.v.(eval_arg ~r hex |> Uint4.to_int )

let draw_sprite x y width ~registers:r ~memory:mem ~graphics:gfx = 
  let x,y = eval_arg ~r x |> Uint8.to_int, eval_arg ~r y |> Uint8.to_int in
  let starting_adress = r.i |> Uint12.to_int in
  let range = List.init width (fun i -> [%u12 i + starting_adress] |> Uint12.to_int) in
  let sprite = List.map (fun i -> mem.(i) ) range in
  r.v.(0xF) <- [%u8 0b0];
  sprite |> List.iteri (fun j row ->
                for bit = 0 to 8 do 
                  if ((row |> Uint8.to_int) land (0b10000000 lsr bit) ) <> 0x0 then begin
                    (*NOTE need to set carry register*)
                    let position = (x + bit + ((y + j) * 64)) mod 2048 in
                    gfx.(position) <- [%u1 (gfx.(position) |> Uint1.to_int) lxor 0b1];
                                        (* gfx.(position) <- [%u1 0b1] *)
                    if gfx.(position) |> Uint1.to_int = 0b0 then r.v.(0xF) <- [%u8 0b1 ];
                    ()
                  end
                done
              )


let eval opcode ~registers:r ~memory ~graphics = 
  (* print_int 10; *)
  (* NOTE despartly need a ppx to print out instructions so I know which one I am missing in a match statement *)
  match opcode with
  | DRAW (x, y, width) -> draw_sprite x y width ~registers:r ~memory ~graphics; (r,`Next)
  | LD_REG (x, value) -> r.v.(eval_arg ~r x |> Uint4.to_int) <- eval_arg ~r value ; (r, `Next)
  | CLS -> Array.fill graphics 0 (Array.length graphics) [%u1 0b0] ; (r, `Next) (* Set gfx to all 0 here *)
  | RET -> let stack = Memory.stack in 
           let pc = Memory.MutableStack.peek stack in 
           Memory.MutableStack.pop stack;
           let one = [%u8 1] in
           ({r with sp=[%exp_u8 r.sp + one]; pc}, `Nothing)
  | JP x -> let pc = [%u16 eval_arg ~r x |> Uint12.to_int] in ({r with pc}, `Nothing)
  | LD_I addr -> ({r with i=(eval_arg ~r addr)}, `Next)
  | ADD_REG (a, b, c) -> 
     (
       let v_addr,v_value,value = eval_arg ~r a, eval_arg ~r b, eval_arg ~r c in
       r.v.(v_addr |> Uint4.to_int) <- [%exp_u8 v_value + value ];
       (r, `Next)
     )
  (* | _ -> failwith "Not yet implemnted" *)
  | SE (a,b) -> let vx, value = eval_arg ~r a, eval_arg ~r b in
                if Uint8.(vx = value) then (r,`Skip) else (r,`Next)
  | SNE (a,b) -> let vx, value = eval_arg ~r a, eval_arg ~r b in
                 if Uint8.(vx <> value) then (r,`Skip) else (r,`Next)
  | SE_X_Y (a,b) -> let vx, vy = eval_arg ~r a, eval_arg ~r b in
                    if Uint8.(vx = vy) then (r, `Skip) else (r, `Next)
  | SNE_X_Y (a,b) -> let vx, vy = eval_arg ~r a, eval_arg ~r b in
                     if Uint8.(vx <> vy) then (r, `Skip) else (r, `Next)
  | CALL a -> 
     let jump_addr = eval_arg ~r a in
     let one = [%u8 1] in
     let one16 = [%u16 2] in
     Memory.MutableStack.push Memory.stack [%exp_u16 r.pc + one16];
     ({r with sp=[%exp_u8 r.sp + one]; pc=jump_addr}, `Nothing)
  | LD_X_Y (a,b) -> let vx,vy_value = eval_arg ~r a, eval_arg ~r b in 
                    r.v.(vx |> Uint4.to_int) <- vy_value;
                    (r,`Next)
  | OR (a,b,c) -> let vx,vx_value,vy_value = eval_arg ~r a, eval_arg ~r b, eval_arg ~r c in 
                  (* let _del = Printf.printf "%X" (vx |> Uint4.to_int) in *)
                  r.v.(vx |> Uint4.to_int) <- [%exp_u8 vy_value lor vx_value];
                  (r,`Next)
  | AND (a,b,c) -> let vx,vx_value,vy_value = eval_arg ~r a, eval_arg ~r b, eval_arg ~r c in 
                   r.v.(vx |> Uint4.to_int) <- [%exp_u8 vy_value land vx_value];
                   (r,`Next)
  | XOR (a,b,c) -> let vx,vx_value,vy_value = eval_arg ~r a, eval_arg ~r b, eval_arg ~r c in 
                   r.v.(vx |> Uint4.to_int) <- [%exp_u8 vy_value lxor vx_value];
                   (r,`Next)
  | ADD (a,b,c) -> let vx,vx_value,vy_value = eval_arg ~r a, eval_arg ~r b |> Uint8.to_int, eval_arg ~r c |> Uint8.to_int in 
                   let result = vx_value + vy_value in
                   r.v.(vx |> Uint4.to_int) <- [%u8 result land 0xFF ];
                   let carry = if result > 0xFF then 0b1 else 0b0 in
                   r.v.(0xF) <- [%u8 carry];
                   (r,`Next)
  | SUB (a,b,c) -> let vx,vx_value,vy_value = eval_arg ~r a, eval_arg ~r b |> Uint8.to_int, eval_arg ~r c |> Uint8.to_int in 
                   let result = vx_value - vy_value in
                   r.v.(vx |> Uint4.to_int) <- [%u8 result]; 
                   r.v.(0xF) <- if result >= 0 then [%u8 0b1] else [%u8 0b0];
                   (r,`Next)
  | SUBN (a,b,c) -> let vx,vx_value,vy_value = eval_arg ~r a, eval_arg ~r b |> Uint8.to_int, eval_arg ~r c |> Uint8.to_int in 
                    let result = vy_value - vx_value in
                    r.v.(vx |> Uint4.to_int) <- [%u8 result]; 
                    r.v.(0xF) <- if result >= 0 then [%u8 0b1] else [%u8 0b0];
                    (r,`Next)

  | SHR (a, b) ->
     let vx_idx = eval_arg ~r a |> Uint4.to_int in
     let vx_src = eval_arg ~r b in
     let x = Uint8.to_int vx_src in
     (* carry = LSB before shift *)
     r.v.(0xF) <- Uint8.of_int (x land 0x1);
     (* result = x >> 1 *)
     r.v.(vx_idx) <- Uint8.of_int (x lsr 1);
     (r, `Next)

  | SHL (a, b) ->
     let vx_idx = eval_arg ~r a |> Uint4.to_int in
     let vx_src = eval_arg ~r b in
     let x = Uint8.to_int vx_src in
     (* carry = MSB before shift *)
     r.v.(0xF) <- Uint8.of_int ((x land 0x80) lsr 7);
     (* result = (x << 1) & 0xFF to stay 8-bit *)
     r.v.(vx_idx) <- Uint8.of_int ((x lsl 1) land 0xFF);
     (r, `Next)  
  | LD_I_MEM a -> let vx = eval_arg ~r a |> Uint4.to_int in List.iteri (fun register value -> r.v.(register) <- [%u8 value] ) (List.init (vx + 1) (fun i -> r.i |> Uint12.to_int |> ( + ) i |> fun a -> memory.(a) |> Uint8.to_int)); (r, `Next)


  | LD_MEM_I a -> let vx = eval_arg ~r a |> Uint4.to_int in 
                  let one = [%u12 1] in
                  let register_range = Array.sub r.v 0 (vx + 1) in
                  Array.fold_left (fun addr register -> memory.(addr |> Uint12.to_int) <- register; [%exp_u12 addr + one] ) r.i register_range |> ignore;
                  (r, `Next)
  | BINARY_I a -> let vx = eval_arg ~r a |> Uint8.to_int in 
                  let rec _bcd_list acc = function
                    | x when x = 0 -> acc
                    | x -> _bcd_list (x mod 10 :: acc) (x / 10)
                  in
                  let digits = [vx / 100; vx / 10 mod 10; vx mod 10] in
                  let one = [%u12 1] in
                  List.fold_left (fun addr digit -> memory.(addr |> Uint12.to_int) <- [%u8 digit]; [%exp_u12 one + addr]) r.i digits |> ignore;
                  (r, `Next)
  | ADD_I a -> let vx_value = eval_arg ~r a |> Uint8.to_int |> Uint12.of_int in
               ({r with i=[%exp_u12 r.i + vx_value]}, `Next)
  | LD_DT a -> let vx_value = eval_arg ~r a in ({r with dt=vx_value},`Next)

  | LD_VX_DT a -> let vx = eval_arg ~r a in
                  r.v.(vx |> Uint4.to_int) <- r.dt;
                  (r,`Next)
  | SKP x -> let check_key = eval_arg ~r x |> Uint8.to_int in (match Instruction.current_key.state with
                                                               | Some key when (key |> Uint4.to_int = check_key) -> (r, `Skip)  
                                                               | _ -> (r, `Next))

  | SKPNP x -> let check_key = eval_arg ~r x |> Uint8.to_int in (match Instruction.current_key.state with
                                                                | Some key when ((key |> Uint4.to_int) = check_key) -> (r, `Next)  
                                                                | _ -> (r, `Skip)

                                                                 )

  | LD_KEY x -> let v_reg = eval_arg ~r x |> Uint4.to_int in 
                let loop () = 
                          let cur_key = Instruction.current_key.state in
                          match cur_key with
                            | None when !released -> released := false; (r, `Next)
                            | None -> (r, `Nothing)
                            | Some key  -> r.v.(v_reg) <- key |> Uint4.to_int |> Uint8.of_int; released := true; (r, `Nothing)
in
loop ()
| RAND (v, kk) -> let v_reg = eval_arg ~r v |> Uint4.to_int in let kk = eval_arg ~r kk |> Uint8.to_int in
                                                            Random.self_init ();
                                                            r.v.(v_reg) <- [%u8 Random.int 256 land kk];
                                                            (r, `Next)

| FONT a -> let font = eval_arg a ~r |> Uint4.to_int in  
            ({r with i = [%u12 font * 5] }, `Next)

| LD_ST _ -> (r, `Next)

