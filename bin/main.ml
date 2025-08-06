(* open Ppxlib *)
[@@@ocaml.warning "-32-27"]

let last_tick = ref 0.

(* let loc = Location.none *)

(* let zero ~loc : Ppxlib_ast.Ast.expression = *)
(*   { *)
(*     pexp_desc = Pexp_constant (Pconst_integer ("0", None)); *)
(*     pexp_loc = loc; *)
(*     pexp_loc_stack = []; *)
(*     pexp_attributes = []; *)
(*   } *)

(* let _ = *)
(*   print_endline *)
(*     ("\nAST with AST pure tree build: " *)
(*     ^ Astlib.Pprintast.string_of_expression (zero ~loc)) *)

(* let one ~loc =  *)
(*   Ast_builder.Default.pexp_constant ~loc (Parsetree.Pconst_integer ("1", None)) *)

(* let _ = *)
(*   print_endline *)
(*     ("\nAST with AST build pexp_constant: " *)
(*     ^ Astlib.Pprintast.string_of_expression (one ~loc)) *)

(* let three ~loc = [%expr 3] *)

(* let _ = *)
(*   print_endline *)
(*     ("\nAST with AST build eint: " *)
(*     ^ Astlib.Pprintast.string_of_expression (three ~loc)) *)

(* let anti_quotation_expr expr = [%expr 1 + [%e expr]] *)

(* let _ = *)
(*   print_endline *)
(*     ("\nLet expression with metaquot and anti-quotation: " *)
(*     ^ Astlib.Pprintast.string_of_expression (anti_quotation_expr (one ~loc))) *)

(* let let_expression = *)
(*   let expression = *)
(*     Ast_builder.Default.pexp_constant ~loc:Location.none *)
(*       (Pconst_integer ("3", None)) *)
(*   in *)
(*   let pattern = *)
(*     Ast_builder.Default.ppat_var ~loc:Location.none *)
(*       (Ast_builder.Default.Located.mk ~loc:Location.none "foo") *)
(*   in *)
(*   let let_binding = *)
(*     Ast_builder.Default.value_binding ~loc:Location.none ~pat:pattern *)
(*       ~expr:expression *)
(*   in *)
(*   Ast_builder.Default.pexp_let ~loc:Location.none Nonrecursive [ let_binding ] *)
(*     (Ast_builder.Default.eunit ~loc:Location.none) *)

(* let _ = *)
(*   print_endline *)
(*     ("\nLet expression with Ast_builder: " *)
(*     ^ Astlib.Pprintast.string_of_expression let_expression) *)

(* let let_expression =  *)
(*   [%expr  *)
(*    let foo = 3 in *)
(*        () *)
(* ] *)

(* let _ = *)
(*   print_endline *)
(*     ("\nLet expression with Ast_metaquot: " *)
(*     ^ Astlib.Pprintast.string_of_expression let_expression) *)
(* (\* let[@ocaml.warning "-33"] x = [%u16 30] *\) *)

(* let _op2 = [%u16 250 + 6] *)



(* type vec = {x: float; y: float; z: float} [@@deriving accessors] *)

(* let _ = {x=0.0; y=0.0; z=1.0} |> z |> print_float *)



(* open Tsdl *)

(* let or_exit = function *)
(*   | Error (`Msg e) -> Sdl.log "%s" e; Stdlib.exit 1 *)
(*   | Ok x -> x *)

(* let init_graphics () = *)
(*   Sdl.init Sdl.Init.video |> or_exit; *)
(*   let w = Sdl.create_window ~w:640 ~h:320 "Caml8" Sdl.Window.opengl |> or_exit in *)
(*   let renderer = Sdl.create_renderer w ~index:(-1) |> or_exit in *)
(*   Sdl.set_render_draw_color renderer 0xFF 0xFF 0xFF 0xFF |> or_exit; *)
(*   renderer *)

(* let clear_graphics renderer = *)
(*   Sdl.set_render_draw_color renderer 0x00 0x00 0x00 0xFF |> or_exit; *)
(*   Sdl.render_clear renderer |> or_exit *)

(* let draw_graphics renderer = *)
(*   Sdl.set_render_draw_color renderer 0xFF 0xFF 0xFF 0xFF |> or_exit *)

(* let _ = init_graphics () *)
(* let renderer = init_graphics ()  *)
(* let () =  *)
(* while true do *)
(*     if Float.((Unix.gettimeofday() -. !last_tick) >= 1./.360.) then begin *)
(*         clear_graphics renderer; *)
(*         draw_graphics  renderer; *)
(*         last_tick := Unix.gettimeofday(); *)
(*     end *)
(* done *)


(* Source *)

(*     Package index *)
(*     Tsdl v1.1.0 *)

(* Tsdl v1.1.0 *)

(* Tsdl is an OCaml library providing thin bindings to the cross-platform SDL library. *)

(* See the quick start. *)
(* Library tsdl *)

(*     Tsdl SDL thin bindings. *)

(* Quick start *)
(* Toplevel *)

(* To use Tsdl in the toplevel with just issue: *)


let () =
  let open Tsdl in
  match Sdl.init Sdl.Init.(video + events) with
  | Error (`Msg e) -> Sdl.log "Init error: %s" e; exit 1
  | Ok () ->
    match Sdl.create_window ~w:640 ~h:480 "SDL OpenGL" Sdl.Window.opengl with
    | Error (`Msg e) -> Sdl.log "Create window error: %s" e; exit 1
    | Ok w ->
        ignore (Sdl.gl_create_context w);
        Sdl.gl_swap_window w; (* Forces compositor to show window *)
        Sdl.delay 3000l;
        Sdl.destroy_window w;
        Sdl.quit ();
        exit 0
