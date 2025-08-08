[@@@ocaml.warning "-39-27-26-32"]

(* Step one a ppx to convert a singel int *)
open Ppxlib

let defined_uints = [1;4;8;12;16] |> List.map string_of_int
let gen_extension int_size postfix = String.(cat (cat "Uint.Uint" int_size) postfix)

let wrap_integers int_size =
  object
    inherit Ast_traverse.map as super

    method! expression expr =
      match expr.pexp_desc with
      | Pexp_constant (Pconst_integer (s, _)) ->
          let loc = expr.pexp_loc in
          let n = int_of_string s in
          (* let qualified_name = gen_extension int_size ".of_int" |> Longident.parse in  *)
          (* let fn = Ast_builder.Default.pexp_ident ~loc {loc; txt = qualified_name} in *)
          [%expr of_int [%e Ast_builder.Default.eint ~loc n]]
      | _ -> super#expression expr
  end


let expand_wrap int_size ~ctxt expr =
  let loc = Expansion_context.Extension.extension_point_loc ctxt in
  let mod_name = Longident.parse ("Uint.Uint" ^ int_size) in
  let fn = Ast_builder.Default.pexp_ident ~loc (Loc.make ~loc (Longident.Ldot (mod_name, "of_int"))) in
  let result = 
  [%expr [%e fn] [%e expr] ]
in
  Format.eprintf "Expanded %%u%s:\n%a@." int_size
  Pprintast.expression result;
  result
  (* [%expr ( [%e ex] )] *)


let expand int_size ~ctxt expr =
  let loc = Expansion_context.Extension.extension_point_loc ctxt in
  let wi = wrap_integers int_size in
  let ex = wi#expression expr in
  let qualified_name = gen_extension int_size "" |> Longident.parse in 
  let fn = Ast_builder.Default.pmod_ident ~loc {loc; txt = qualified_name} in
  let result = 
  [%expr let open [%m fn] in [%e ex] ]
in
  Format.eprintf "Expanded %%u%s:\n%a@." int_size
  Pprintast.expression result;
  result
  (* [%expr ( [%e ex] )] *)

let () = 
  List.iter 
(fun int_size -> 
  let extension_name = int_size |> String.cat "exp_u" in
    let my_extension = Extension.V3.declare extension_name Extension.Context.expression Ast_pattern.(single_expr_payload __) (expand int_size) in
    let rule = Ppxlib.Context_free.Rule.extension my_extension in
    Driver.register_transformation ~rules:[rule] extension_name) defined_uints

let () = 
  List.iter 
(fun int_size -> 
  let extension_name = int_size |> String.cat "u" in
    let my_extension = Extension.V3.declare extension_name Extension.Context.expression Ast_pattern.(single_expr_payload __) (expand_wrap int_size) in
    let rule = Ppxlib.Context_free.Rule.extension my_extension in
    Driver.register_transformation ~rules:[rule] extension_name) defined_uints

module List = ListLabels
open Ast_builder.Default

let accessor_impl (ld : label_declaration) =
  let loc = ld.pld_loc in
  pstr_value ~loc Nonrecursive
    [
      {
        pvb_pat = ppat_var ~loc ld.pld_name;
        pvb_expr =
          pexp_fun ~loc Nolabel None
            (ppat_var ~loc { loc; txt = "x" })
            (pexp_field ~loc
               (pexp_ident ~loc { loc; txt = lident "x" })
               { loc; txt = lident ld.pld_name.txt });
        pvb_attributes = [];
        pvb_loc = loc;
      };
    ]

let accessor_intf ~ptype_name (ld : label_declaration) =
  let loc = ld.pld_loc in
  psig_value ~loc
    {
      pval_name = ld.pld_name;
      pval_type =
        ptyp_arrow ~loc Nolabel
          (ptyp_constr ~loc { loc; txt = lident ptype_name.txt } [])
          ld.pld_type;
      pval_attributes = [];
      pval_loc = loc;
      pval_prim = [];
    }

let generate_impl ~ctxt (_rec_flag, type_declarations) =
  let loc = Expansion_context.Deriver.derived_item_loc ctxt in
  List.map type_declarations ~f:(fun (td : type_declaration) ->
      match td with
      | {
       ptype_kind = Ptype_abstract | Ptype_variant _ | Ptype_open;
       ptype_loc;
       _;
      } ->
          let ext =
            Location.error_extensionf ~loc:ptype_loc
              "Cannot derive accessors for non record types"
          in
          [ Ast_builder.Default.pstr_extension ~loc ext [] ]
      | { ptype_kind = Ptype_record fields; _ } ->
          List.map fields ~f:accessor_impl)
  |> List.concat

let generate_intf ~ctxt (_rec_flag, type_declarations) =
  let loc = Expansion_context.Deriver.derived_item_loc ctxt in
  List.map type_declarations ~f:(fun (td : type_declaration) ->
      match td with
      | {
       ptype_kind = Ptype_abstract | Ptype_variant _ | Ptype_open;
       ptype_loc;
       _;
      } ->
          let ext =
            Location.error_extensionf ~loc:ptype_loc
              "Cannot derive accessors for non record types"
          in
          [ Ast_builder.Default.psig_extension ~loc ext [] ]
      | { ptype_kind = Ptype_record fields; ptype_name; _ } ->
          List.map fields ~f:(accessor_intf ~ptype_name))
  |> List.concat

let impl_generator = Deriving.Generator.V2.make_noarg generate_impl
let intf_generator = Deriving.Generator.V2.make_noarg generate_intf

let my_deriver =
  Deriving.add "accessors" ~str_type_decl:impl_generator
    ~sig_type_decl:intf_generator

(* let kind = Context_free.Rule.Constant_kind.Integer *)
(* let rewriter loc s = Ast_builder.Default.eint ~loc (Chip8.Uint.Uint8.of_int s) *)
(* let rule = Context_free.Rule.constant kind 'u' rewriter *)
(* let _ = Driver.register_transformation ~rules:[ rule ] "constant" *)
