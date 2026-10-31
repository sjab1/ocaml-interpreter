open Microcaml.Types
open Microcaml.Lexer
open Microcaml.Parser
open Microcaml.Typeinference
open Microcaml.Eval

module A = Alcotest
let assert_true b = A.check A.bool "assert_true" true b
let assert_false b = A.check A.bool "assert_false" false b
let assert_succeed () = assert_true true

let rec alpha_type ty c =
  match ty with
  |TInt -> TInt, c
  |TBool -> TBool, c
  |TString -> TString, c
  |TArrow (t1, t2) ->
      let t1', c = alpha_type t1 c in
      let t2', c = alpha_type t2 c in
      TArrow (t1', t2'), c
  |TTick x ->
      (match List.assoc_opt x c with
       |Some n -> TTick n, c
       |None ->
           let n = List.length c in
           TTick n, c @ [(x, n)])
  |TRec kvs ->
      let kvs =
        List.sort
          (fun (k1, _) (k2, _) -> compare k1 k2)
          kvs
      in
      let kvs', c =
        List.fold_left
          (fun (acc, c) (k, v) ->
            let v', c = alpha_type v c in
            (acc @ [(k, v')], c))
          ([], c)
          kvs
      in
      TRec kvs', c
  |TBlank -> TBlank, c

let rec alpha_expr expr c = match expr with
  |Fun (x, ty, body) ->
      let ty', c = alpha_type ty c in
      let body', c = alpha_expr body c in
      Fun (x, ty', body'), c
  |Let (x, ty, is_rec, e1, e2) ->
      let ty', c = alpha_type ty c in
      let e1', c = alpha_expr e1 c in
      let e2', c = alpha_expr e2 c in
      Let (x, ty', is_rec, e1', e2'), c
  |App (e1, e2) ->
      let e1', c = alpha_expr e1 c in
      let e2', c = alpha_expr e2 c in
      App (e1', e2'), c
  |If (e1, e2, e3) ->
      let e1', c = alpha_expr e1 c in
      let e2', c = alpha_expr e2 c in
      let e3', c = alpha_expr e3 c in
      If (e1', e2', e3'), c
  |Binop (op, e1, e2) ->
      let e1', c = alpha_expr e1 c in
      let e2', c = alpha_expr e2 c in
      Binop (op, e1', e2'), c
  |Not e ->
      let e', c = alpha_expr e c in
      Not e', c
  |Record kvs ->
      let kvs', c =
        List.fold_left
          (fun (acc, c) (k, v) ->
            let v', c = alpha_expr v c in
            (acc @ [(k, v')], c))
          ([], c)
          kvs
      in
      Record kvs', c
  |Select (l, e) ->
      let e', c = alpha_expr e c in
      Select (l, e'), c
  |e -> e, c

let rec alpha_mutop mutop c = match mutop with
  |Seq(m1,m2) -> let m1',c = alpha_mutop m1 c in
                 let m2',c = alpha_mutop m2 c in
                 Seq(m1',m2'),c

  | Def(var,ty,expr) -> let ty',c = alpha_type ty c in
                        let expr',c = alpha_expr expr c in
                        Def(var,ty',expr'),c
  | Expr(ty,expr) -> let ty',c = alpha_type ty c in
                     let expr',c = alpha_expr expr c in
                     Expr(ty',expr'),c
  | NoOp -> NoOp,c

let eq_expr e1 e2 =
  let e1', _ = alpha_expr e1 [] in
  let e2', _ = alpha_expr e2 [] in
  e1' = e2'

let eq_mutop e1 e2 =
  let e1', _ = alpha_mutop e1 [] in
  let e2', _ = alpha_mutop e2 [] in
  e1' = e2'

let eq_exprtype e1 e2 =
  let e1', _ = alpha_type e1 [] in
  let e2', _ = alpha_type e2 [] in
  e1' = e2'

type run_test_mode = Lexer | Parser | Typer | Eval

let lexer_output = A.testable pp_token_list (=)
let parser_output = A.testable pp_expr (=)
let mutop_parser_output = A.testable pp_mutop (=)
let typed_expr_ast = A.testable pp_expr eq_expr
let typed_mutop_ast = A.testable pp_mutop eq_mutop
let exprtype_output = A.testable pp_exprtype eq_exprtype

let input_handler f =
  try
    let _ = f () in
    A.fail "Expected InvalidInputException, none received"
  with
  | InvalidInputException _ -> assert_succeed ()
  | ex ->
      A.fail ("Got " ^ Printexc.to_string ex ^ ", expected InvalidInputException")

let div_by_zero_ex_handler f =
  try
    let _ = f () in
    A.fail "Expected DivByZeroError, none received"
  with
  | DivByZeroError -> assert_succeed ()
  | ex ->
      A.fail ("Got " ^ Printexc.to_string ex ^ ", expected DivByZeroError")

let declare_error_ex_handler f =
  try
    let _ = f () in
    A.fail "Expected DeclareError, none received"
  with
  | DeclareError _ -> assert_succeed ()
  | ex ->
      A.fail ("Got " ^ Printexc.to_string ex ^ ", expected DeclareError")

let type_error_ex_handler f =
  try
    let _ = f () in
    A.fail "Expected TypeError, none received"
  with
  | TypeError _ -> assert_succeed ()
  | ex ->
      A.fail ("Got " ^ Printexc.to_string ex ^ ", expected TypeError")

let test_lexer input tokens _ = 
  let student = input |> tokenize in
  A.(check lexer_output) "" tokens student 

let test_expr_parser tokens ast _ = 
  let student = tokens |> parse_expr in
  A.(check parser_output) "" ast student

let test_mutop_parser tokens ast _ = 
  let student = tokens |> parse_mutop in
  A.(check mutop_parser_output) "" ast student 

let test_expr_typer ast typed_ast _ =
  let student = ast |> infer in 
  A.(check typed_expr_ast) "" typed_ast student 

let test_mutop_typer ast typed_ast _ =
  let student = ast |> infer_mutop [] in 
  A.(check typed_mutop_ast) "" typed_ast student

let test_expr_eval typed_ast result _ = 
  let student = eval_expr [] typed_ast in
  A.(check typed_expr_ast) "" result student 

let test_mutop_eval typed_ast (ty,result) _ = 
  let (_,student_exprtype,student_expr) = eval_mutop [] typed_ast in
  A.(check exprtype_output) "" ty student_exprtype;
  match student_expr,result with
  Some(x),Some(y) -> A.(check typed_expr_ast) "" y x
  |None,None -> assert_succeed () 
  |_ -> A.fail ("Got result when should not or vice versa")


let test_microcaml_expr mode (input,tokens,ast,typed_ast,result) _ =
  match mode with
     Lexer -> test_lexer input tokens ()
    |Parser -> test_expr_parser tokens ast ()
    |Typer -> test_expr_typer ast typed_ast ()
    |Eval -> test_expr_eval typed_ast result ()

let test_mutop mode (input,tokens,ast,_typed_ast,_result) _ =
  match mode with
  Lexer -> test_lexer input tokens ()
  |Parser -> test_mutop_parser tokens ast ()
  |_ -> A.(check bool) "" true false
