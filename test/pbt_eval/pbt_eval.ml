open QCheck
open Microcaml.Types
open Microcaml.Lexer
open Microcaml.Parser

let test_simple_def = 
  Test.make
  ~name:"test_simple_def"
  ~count:1000
  (nat_small)
  (fun x ->
    let def_string = "def " ^ "validstring" ^ " = " ^ string_of_int x ^ ";;" in
    let ast = def_string |> tokenize |> parse_mutop in
    ast = (Def ("validstring", TBlank, (Int x)))
  )

let test_simple_let = 
  Test.make
  ~name:"test_simple_let"
  ~count:1000
  (quad nat_small bool nat_small nat_small)
  (fun (w, x, y, z) ->
    let let_string_1 = "let validstring1 = " ^ (string_of_int w) ^ " in" in 
    let let_string_2 = let_string_1 ^ " let validstring2 = if " ^ (string_of_bool x) in
    let let_string_3 = let_string_2 ^ " then " ^ (string_of_int y) ^ " else " ^ (string_of_int z) ^ " in validstring2" in
    let ast = let_string_3 |> tokenize |> parse_expr in
    ast = (Let ("validstring1", TBlank, false, (Int w),
      Let ("validstring2", TBlank, false,
      If ((Bool x), (Int y), (Int z)), ID "validstring2")))
  )

let test_sum_nat_smalls = 
  Test.make
  ~name:"test_sum_nat_smalls"
  ~count:1000 
  (pair nat_small nat_small) 
  (fun (x, y) ->
    let sum = (string_of_int x) ^ " + " ^ (string_of_int y) in
    let ast = sum |> tokenize |> parse_expr in
    ast = (Binop (Add, (Int x), (Int y)))
  )

let test_operator_precedence = 
  Test.make
  ~name:"test_operator_precedence"
  ~count:1000
  (triple nat_small nat_small nat_small)
  (fun (x, y, z) ->
    let lower_precedence = [(" + ", Add); (" - ", Sub)] in
    let higher_precedence = [(" * ", Mult); (" / ", Div)] in
    let lower_str, lower_tok = List.nth lower_precedence (x mod 2) in
    let higher_str, higher_tok = List.nth higher_precedence (y mod 2) in
    let generated = (string_of_int x) ^ higher_str ^ (string_of_int y) ^ lower_str ^ (string_of_int z) in
    let ast = generated |> tokenize |> parse_expr in
    ast = (Binop (lower_tok, Binop(higher_tok, (Int x), (Int y)), (Int z)))
  )

let () =
  QCheck_runner.run_tests_main ([
    test_simple_def;
    test_simple_let;
    test_sum_nat_smalls;
    test_operator_precedence;
  ]) 
