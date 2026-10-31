open TestUtils
open Microcaml.Lexer
open Microcaml.Parser
open Microcaml.Eval
open Microcaml.Types

let test_expr_add1 =
  let input = "let add1 = fun x -> x + 1 in add1 1" in
  let tokens = [Tok_Let;Tok_ID("add1");Tok_Equal;Tok_Fun;Tok_ID("x");Tok_Arrow;
                Tok_ID("x"); Tok_Add;Tok_Int(1); Tok_In;Tok_ID("add1");Tok_Int(1)] in
  let ast = (Let ("add1", TBlank, false, 
              Fun ("x", TBlank, Binop (Add, ID "x", (Int 1))), 
                    App (ID "add1", (Int 1)))) in
  let typed_ast = (Let ("add1",TArrow(TInt,TInt), false, 
              Fun ("x", TInt, Binop (Add, ID "x", (Int 1))), 
                    App (ID "add1", (Int 1)))) in
  let result = (Int(2)) in
  (input,tokens,ast,typed_ast,result)
  
let test_expr_apply =
  let input = "let apply = fun x -> fun y -> x y in let add1 = fun z -> z + 1 in (apply add1) 5" in
  let tokens = [Tok_Let; Tok_ID "apply"; Tok_Equal; Tok_Fun; Tok_ID "x"; Tok_Arrow; Tok_Fun;
                Tok_ID "y"; Tok_Arrow; Tok_ID "x"; Tok_ID "y"; Tok_In; Tok_Let; Tok_ID "add1";
                Tok_Equal; Tok_Fun; Tok_ID "z"; Tok_Arrow; Tok_ID "z"; Tok_Add; Tok_Int 1;
                Tok_In; Tok_LParen; Tok_ID "apply"; Tok_ID "add1"; Tok_RParen; Tok_Int 5] in
  let ast = Let ("apply", TBlank, false,Fun ("x", TBlank, Fun ("y", TBlank, App (ID "x", ID "y"))),
            Let ("add1", TBlank, false, Fun ("z", TBlank, Binop (Add, ID "z", Int 1)),
            App (App (ID "apply", ID "add1"), Int 5))) in  
  let typed_ast = Let ("apply", TArrow (TArrow (TInt, TInt), TArrow (TInt, TInt)), false,
                  Fun ("x", TArrow (TInt, TInt), Fun ("y", TInt, App (ID "x", ID "y"))),
                  Let ("add1", TArrow (TInt, TInt), false,
                  Fun ("z", TInt, Binop (Add, ID "z", Int 1)),
                  App (App (ID "apply", ID "add1"), Int 5))) in 
  let result = (Int(6)) in 
  (input,tokens,ast,typed_ast,result)

let test_expr_double_fun =
  let input = "((fun x -> fun y -> x + y) 5) 2" in
  let tokens = [Tok_LParen; Tok_LParen; Tok_Fun; Tok_ID "x"; Tok_Arrow; Tok_Fun; Tok_ID "y";
                Tok_Arrow; Tok_ID "x"; Tok_Add; Tok_ID "y"; Tok_RParen; Tok_Int 5; Tok_RParen;
                Tok_Int 2] in
  let ast = App (App (Fun ("x", TBlank, Fun ("y", TBlank, Binop (Add, ID "x", ID "y"))),Int 5),Int 2) in
  let typed_ast = App (App (Fun ("x", TInt, Fun ("y", TInt, Binop (Add, ID "x", ID "y"))),Int 5),Int 2) in
  let result = (Int 7) in
  (input,tokens,ast,typed_ast,result)

let test_expr_let_if =
  let input = "let sanity = if 1 = 1 then true else false in sanity" in
  let tokens = [Tok_Let; Tok_ID "sanity"; Tok_Equal; Tok_If; Tok_Int 1; Tok_Equal; Tok_Int 1;
 Tok_Then; Tok_Bool true; Tok_Else; Tok_Bool false; Tok_In; Tok_ID "sanity"] in
  let ast = Let ("sanity", TBlank, false,
 If (Binop (Equal, Int 1, Int 1), Bool true, Bool false), ID "sanity") in
  let typed_ast = Let ("sanity", TBool, false,
 If (Binop (Equal, Int 1, Int 1), Bool true, Bool false), ID "sanity") in 
  let result = Bool(true) in
  (input,tokens,ast,typed_ast,result)

let test_expr_simple_equal = 
  let input = "1 = 1" in
  let tokens = [Tok_Int 1; Tok_Equal; Tok_Int 1] in
  let ast = (Binop (Equal, (Int 1), (Int 1))) in
  let typed_ast = ast in
  let result = Bool true in
  (input,tokens,ast,typed_ast,result)

let test_expr_simple_concat = 
  let input = "\"Hello\" ^ \" World!\"" in
  let tokens = [Tok_String "Hello"; Tok_Concat; Tok_String " World!"] in
  let ast = (Binop (Concat, (String "Hello"), (String " World!"))) in
  let typed_ast = ast in
  let result = String "Hello World!" in
  (input,tokens,ast,typed_ast,result)

let test_expr_simple_div =  
  let input = "15 / 3" in
  let tokens = [Tok_Int 15; Tok_Div; Tok_Int 3] in
  let ast = (Binop (Div , (Int 15), (Int 3))) in
  let typed_ast = ast in
  let result = Int 5 in
  (input,tokens,ast,typed_ast,result)
 
let test_expr_simple_mult = 
  let input = "5 * 3" in 
  let tokens = [Tok_Int 5; Tok_Mult; Tok_Int 3] in
  let ast = (Binop (Mult, (Int 5), (Int 3))) in
  let typed_ast = ast in
  let result = Int 15 in
  (input,tokens,ast,typed_ast,result)

let test_expr_simple_sub = 
  let input = "3 - 2" in
  let tokens = [Tok_Int 3; Tok_Sub; Tok_Int 2] in
  let ast = (Binop (Sub, (Int 3), (Int 2))) in
  let typed_ast = ast in
  let result = Int 1 in
  (input,tokens,ast,typed_ast,result)

let test_expr_simple_sum = 
  let input = "1 + 2" in
  let tokens = [Tok_Int 1; Tok_Add; Tok_Int 2] in
  let ast = (Binop (Add, (Int 1), (Int 2))) in
  let typed_ast = ast in
  let result = Int 3 in
  (input,tokens,ast,typed_ast,result)
  
let test_expr_single_and = 
  let input = "true && true" in
  let tokens = [Tok_Bool true; Tok_And; Tok_Bool true] in
  let ast = (Binop (And, (Bool true), (Bool true))) in
  let typed_ast = ast in
  let result = Bool true in
  (input,tokens,ast,typed_ast,result)
 
let test_expr_single_bool = 
  let input = "false" in
  let tokens = [Tok_Bool false] in 
  let ast = ((Bool false)) in
  let typed_ast = ast in 
  let result = Bool false in 
  (input,tokens,ast,typed_ast,result)
 
let test_expr_single_fun = 
  let input = "(fun x -> x + 1) 1" in
  let tokens = [Tok_LParen; Tok_Fun; Tok_ID "x"; Tok_Arrow; Tok_ID "x"; Tok_Add; Tok_Int 1;
 Tok_RParen; Tok_Int 1] in
  let ast = (App (Fun ("x", TBlank, Binop (Add, ID "x", (Int 1))), (Int 1))) in
  let typed_ast = (App (Fun ("x", TInt, Binop (Add, ID "x", (Int 1))), (Int 1))) in
  let result = Int 2 in
  (input,tokens,ast,typed_ast,result)

let test_expr_single_if = 
  let input = "if 1 = 2 then false else true" in
  let tokens = [Tok_If; Tok_Int 1; Tok_Equal; Tok_Int 2; Tok_Then; Tok_Bool false; Tok_Else;
 Tok_Bool true] in
  let ast = (If (Binop (Equal, (Int 1), (Int 2)), (Bool false), (Bool true))) in
  let typed_ast = ast in
  let result = Bool true in
  (input,tokens,ast,typed_ast,result)

let test_expr_single_let = 
  let input = "let x = 42 in x" in
  let tokens = [Tok_Let; Tok_ID "x"; Tok_Equal; Tok_Int 42; Tok_In; Tok_ID "x"] in
  let ast = (Let ("x", TBlank, false, (Int 42), ID "x")) in
  let typed_ast = (Let ("x", TInt, false, (Int 42), ID "x")) in 
  let result = Int 42 in
  (input,tokens,ast,typed_ast,result)

let test_expr_single_notequal = 
  let input = "1 <> 2" in
  let tokens = [Tok_Int 1; Tok_NotEqual; Tok_Int 2] in
  let ast = (Binop (NotEqual, (Int 1), (Int 2))) in
  let typed_ast = ast in
  let result = Bool true in
  (input,tokens,ast,typed_ast,result)

let test_expr_single_not = 
  let input = "not true" in
  let tokens = [Tok_Not; Tok_Bool true] in
  let ast = (Not ((Bool true))) in
  let typed_ast = ast in
  let result = Bool false in
  (input,tokens,ast,typed_ast,result)

let test_expr_single_number = 
  let input = "42" in
  let tokens = [Tok_Int 42] in
  let ast = ((Int 42)) in
  let typed_ast = ((Int 42)) in
  let result = Int 42 in
  (input,tokens,ast,typed_ast,result)
 
let test_expr_single_or = 
  let input = "true || false" in
  let tokens = [Tok_Bool true; Tok_Or; Tok_Bool false] in
  let ast = (Binop (Or, (Bool true), (Bool false))) in
  let typed_ast = ast in
  let result = Bool true in
  (input,tokens,ast,typed_ast,result)
 
let test_expr_single_string = 
  let input = "\"Hello World!\"" in
  let tokens = [Tok_String "Hello World!"] in
  let ast = ((String "Hello World!")) in
  let typed_ast = ast in
  let result = String "Hello World!" in
  (input,tokens,ast,typed_ast,result)

let test_expr_record_empty = 
  let input = "{}" in
  let tokens = [Tok_LCurly; Tok_RCurly] in
  let ast = (Record []) in
  let typed_ast = ast in
  let result = Record [] in
  (input,tokens,ast,typed_ast,result)

let test_expr_record1 = 
  let input = "{length=18}" in
  let tokens = [Tok_LCurly; Tok_ID "length"; Tok_Equal; Tok_Int 18; Tok_RCurly] in
  let ast = (Record [ (Lab "length", Int 18) ]) in
  let typed_ast = ast in
  let result = Record [ (Lab "length", Int 18) ] in
  (input,tokens,ast,typed_ast,result)

let test_expr_record_select = 
  let input = "{length=7; height=255}.length" in
  let tokens = [Tok_LCurly; Tok_ID "length"; Tok_Equal; Tok_Int 7; Tok_Semi; Tok_ID "height";
 Tok_Equal; Tok_Int 255; Tok_RCurly; Tok_Dot; Tok_ID "length"] in
  let ast = (Select (Lab "length", Record [ (Lab "length", Int 7); (Lab "height", Int 255) ])) in
  let typed_ast = ast in
  let result = Int 7  in
  (input,tokens,ast,typed_ast,result)

let test_expr_record_select_let = 
  let input = "let x = {length=7; height=255; color=\"Red\"} in x.color" in
  let tokens = [Tok_Let; Tok_ID "x"; Tok_Equal; Tok_LCurly; Tok_ID "length"; Tok_Equal;
 Tok_Int 7; Tok_Semi; Tok_ID "height"; Tok_Equal; Tok_Int 255; Tok_Semi;
 Tok_ID "color"; Tok_Equal; Tok_String "Red"; Tok_RCurly; Tok_In; Tok_ID "x";
 Tok_Dot; Tok_ID "color"] in
  let ast = (Let ( "x", TBlank, false, Record [
    (Lab "length", Int 7);
    (Lab "height", Int 255);
    (Lab "color", String "Red"); ],
  Select (Lab "color", ID "x"))) in
  let typed_ast = (Let ( "x", (TRec
                    [((Lab "color"), TString); ((Lab "height"), TInt);
                      ((Lab "length"), TInt)]), false, Record [
    (Lab "length", Int 7);
    (Lab "height", Int 255);
    (Lab "color", String "Red"); ],
  Select (Lab "color", ID "x"))) in
  let result = String "Red"  in
  (input,tokens,ast,typed_ast,result)

(* error / misc tests *)
let public_err_div_by_zero _ =
  let ast = (Let ("x", TInt, false, Binop (Div, (Int 1), (Int 0)), ID "x")) in
  div_by_zero_ex_handler (fun () -> eval_expr [] ast)

let public_err_def_not_top_level _ = 
  input_handler (fun () -> "let x = 5 in let y = 3 in def z = 33;;" |> tokenize |> parse_mutop) 

let () = 
  let open Alcotest in
  let test_expr_cases = [
    ("add1",test_expr_add1);
    ("apply",test_expr_apply);
    ("double_fun",test_expr_double_fun);
    ("let_if",test_expr_let_if);
    ("equals",test_expr_simple_equal);
    ("concat",test_expr_simple_concat);
    ("div",test_expr_simple_div);
    ("sum",test_expr_simple_sum);
    ("sub",test_expr_simple_sub);
    ("and",test_expr_single_and);
    ("bool",test_expr_single_bool);
    ("mult",test_expr_simple_mult);
    ("fun",test_expr_single_fun);
    ("if",test_expr_single_if);
    ("let",test_expr_single_let);
    ("not",test_expr_single_not);
    ("not_equal",test_expr_single_notequal);
    ("number",test_expr_single_number);
    ("or",test_expr_single_or);
    ("string",test_expr_single_string);
    ("empty_record",test_expr_record_empty);
    ("record",test_expr_record1);
    ("select",test_expr_record_select);
    ("select_let",test_expr_record_select_let);
  ] in
  let lexing_tests = List.map (fun (name,data) -> 
      test_case ("public_lexer_" ^ name) `Quick (test_microcaml_expr Lexer data)) test_expr_cases in
  let parsing_tests = List.map (fun (name,data) -> 
      test_case ("public_parser_" ^ name) `Quick (test_microcaml_expr Parser data)) test_expr_cases in
  let typing_tests = List.map (fun (name,data) -> 
      test_case ("public_infer_" ^ name) `Quick (test_microcaml_expr Typer data)) test_expr_cases in
  let eval_tests = List.map (fun (name,data) -> 
      test_case ("public_eval_" ^ name) `Quick (test_microcaml_expr Eval data)) test_expr_cases in
  run
  "public"
  [
    "lexer", lexing_tests;
    "parser", parsing_tests;
    "type inference", typing_tests;
    "eval", eval_tests;
    "Errors",
            [
    test_case "public_err_div_by_zero" `Quick public_err_div_by_zero;
    test_case "public_err_def_not_top_level" `Quick public_err_def_not_top_level;
            ]
  ]
