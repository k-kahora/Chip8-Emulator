[@@@ocaml.warning "-39-27-26-32"]

(* Step one a ppx to convert a singel int *)
open Ppxlib
let wrap_integers =
  object
    inherit Ast_traverse.map as super

    method! expression expr =
      match expr.pexp_desc with
      | Pexp_constant (Pconst_integer (s, _)) ->
          let loc = expr.pexp_loc in
          let n = int_of_string s in
          [%expr Chip8.Uint.Uint16.of_int [%e Ast_builder.Default.eint ~loc n]]
      | _ -> super#expression expr
  end


let expand ~ctxt expr = 
  let loc = Expansion_context.Extension.extension_point_loc ctxt in
  match expr.pexp_desc with
  | Pexp_constant (Pconst_integer (label,_)) -> let n = int_of_string label in[%expr Chip8.Uint.Uint16.of_int [%e Ast_builder.Default.eint ~loc n] ]
  | _ -> Location.raise_errorf ~loc "Expected a integer"

let expand ~ctxt expr =
  let loc = Expansion_context.Extension.extension_point_loc ctxt in
  let ex = wrap_integers#expression expr in
  [%expr Chip8.Uint.Uint16.( [%e ex] )]

let my_extension = Extension.V3.declare "u16" Extension.Context.expression Ast_pattern.(single_expr_payload __) expand
let rule = Ppxlib.Context_free.Rule.extension my_extension
let () = Driver.register_transformation ~rules:[rule] "u16"


(* let kind = Context_free.Rule.Constant_kind.Integer *)
(* let rewriter loc s = Ast_builder.Default.eint ~loc (Chip8.Uint.Uint8.of_int s) *)
(* let rule = Context_free.Rule.constant kind 'u' rewriter *)
(* let _ = Driver.register_transformation ~rules:[ rule ] "constant" *)
