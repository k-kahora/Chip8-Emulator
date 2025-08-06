open Ppxlib

let loc = Location.none

let zero ~loc : Ppxlib_ast.Ast.expression =
  {
    pexp_desc = Pexp_constant (Pconst_integer ("0", None));
    pexp_loc = loc;
    pexp_loc_stack = [];
    pexp_attributes = [];
  }

let _ =
  print_endline
    ("\nAST with AST pure tree build: "
    ^ Astlib.Pprintast.string_of_expression (zero ~loc))

let one ~loc = 
  Ast_builder.Default.pexp_constant ~loc (Parsetree.Pconst_integer ("1", None))

let _ =
  print_endline
    ("\nAST with AST build pexp_constant: "
    ^ Astlib.Pprintast.string_of_expression (one ~loc))

let three ~loc = [%expr 3]

let _ =
  print_endline
    ("\nAST with AST build eint: "
    ^ Astlib.Pprintast.string_of_expression (three ~loc))

let anti_quotation_expr expr = [%expr 1 + [%e expr]]

let _ =
  print_endline
    ("\nLet expression with metaquot and anti-quotation: "
    ^ Astlib.Pprintast.string_of_expression (anti_quotation_expr (one ~loc)))

let let_expression =
  let expression =
    Ast_builder.Default.pexp_constant ~loc:Location.none
      (Pconst_integer ("3", None))
  in
  let pattern =
    Ast_builder.Default.ppat_var ~loc:Location.none
      (Ast_builder.Default.Located.mk ~loc:Location.none "foo")
  in
  let let_binding =
    Ast_builder.Default.value_binding ~loc:Location.none ~pat:pattern
      ~expr:expression
  in
  Ast_builder.Default.pexp_let ~loc:Location.none Nonrecursive [ let_binding ]
    (Ast_builder.Default.eunit ~loc:Location.none)

let _ =
  print_endline
    ("\nLet expression with Ast_builder: "
    ^ Astlib.Pprintast.string_of_expression let_expression)

let let_expression = 
  [%expr 
   let foo = 3 in
       ()
]

let _ =
  print_endline
    ("\nLet expression with Ast_metaquot: "
    ^ Astlib.Pprintast.string_of_expression let_expression)
(* let[@ocaml.warning "-33"] x = [%u16 30] *)

let _op2 = [%u16 250 + 6]
let _op = [%u8 250 + 6]



type vec = {x: float; y: float; z: float} [@@deriving accessors]

let _ = {x=0.0; y=0.0; z=1.0} |> z |> print_float
