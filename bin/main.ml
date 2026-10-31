open Microcaml.Lexer
open Microcaml.Parser
open Microcaml.Typeinference
open Microcaml.Eval
open Microcaml.Types
open Microcaml.Utils

let mkcompile s = Re.compile (Re.Perl.re s)

let quit_re = mkcompile "#quit;;"
(*let open_re = mkcompile "#use ([a-z0-9/.]+);;" *)
let help_re = mkcompile "#help;;"

let rec convert_base n =
  if n < 0 then 
    "_" ^ convert_base (-n)
  else if n < 26 then
    String.make 1 (Char.chr (n + 97))
  else
    let q = n / 26 in
    let r = n mod 26 in
    convert_base q ^ String.make 1 (Char.chr (r + 97))

let rec mod_show_exprtype t = match t with
  | TInt -> "int"
  | TBool -> "bool"
  | TString -> "string"
  | TTick(i) -> "'" ^ (if i > 26 then convert_base i else String.make 1 (char_of_int (97+i)))
  | TArrow(t1,t2) -> (mod_show_exprtype t1) ^ " -> " ^ (mod_show_exprtype t2)
  | TRec(labels) -> "{ " ^ (List.fold_left (fun a (Lab(x),ty) -> (a ^ x ^ " : " ^ (mod_show_exprtype ty)^"; ")) "" labels) ^ "}"
  (* | TScheme of (int list * exprtype) *) (*needed if let polymorphism is needed*)
  | TBlank -> "_Blank"

let rec mod_show_expr expr = match expr with
  | Int(i) -> string_of_int i
  | Bool(b) -> string_of_bool b
  | String(s) -> "\"" ^ s ^ "\""
  | Closure(_) -> "<fun>"
  | Record(labels) -> "{ " ^ (List.fold_left (fun a (Lab(x),ty) -> (a ^ x ^ "=" ^ (mod_show_expr ty)^"; ")) "" labels) ^ "}"
  | _ -> ""

let rec repl env =   
  print_string "# ";flush stdout;
  let command = read_line () in 

  if Re.execp quit_re command then
    exit 0

  else if Re.execp help_re command then
    let _ = print_endline 
      ("Commands:\n" ^ 
       "#help - Print this message\n" ^ 
       "#quit - Quit the program\n" ^
       (*"#open <file> - Open and evaluate the file\n" ^ *)
       "<expr> - evaluate the expression expr\n"
      ) in
    flush stdout;
    repl env

  (*
  else if Re.execp open_re command then
    let groups = Re.exec open_re command in
    let filename = Re.Group.get groups 1 in 
    let c = open_in filename in
    let s = string_of_in_channel c in
    close_in c;
    let env',t,_e = try (s |> tokenize |> parse_mutop |> infer_mutop (mutop_env_to_ctx env) |> eval_mutop env) with _ -> (env,TBlank,None)
    in let _ = print_endline (show_exprtype t) in
    repl env'
  *)
  else
    let input = command in
    let env',t,e = try (input |> tokenize |> parse_mutop |> infer_mutop (mutop_env_to_ctx env) |> eval_mutop env) with _ -> (env,TBlank,None)
    in
    let v = (if env' <> env then
              (match env' with
             |(var,_,_)::_ -> "val " ^ var
             |_ -> "-")
            else "-") ^ " : "
    in
    (match t,e with
    |TBlank,_
    |_,None -> let _ = print_endline "Error" in repl env'
    |t,Some(e) -> let _ = print_endline (v ^ (mod_show_exprtype t) ^ " = " ^ mod_show_expr e)
    in repl env')

let () = 
  print_endline "Welcome to Microcaml!\nEnter #help;; for help.";
  flush stdout;
  repl []
