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


type i_list = int list list [@@deriving stringify]
type b_list = bool list [@@deriving stringify]

let _ = i_list_stringify [[10;30;40];[20;30]] |> print_endline

let _ = b_list_stringify [true;false] |> print_endline

let _ = print_int 15g
