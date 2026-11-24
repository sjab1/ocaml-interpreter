open Types
open Utils

let eval_binop op l r =
  match l, r with
  | Int a, Int b ->
    (match op with
     | Add -> Int (a+b)
     | Sub -> Int (a-b)
     | Mult -> Int (a * b)
     | Div -> if b=0 then raise DivByZeroError else Int (a/b)
     | Greater -> Bool (a > b)
     | Less -> Bool (a<b)
     | GreaterEqual -> Bool (a >= b)
     | LessEqual -> Bool (a<=b)
     | Equal -> Bool (a = b)
     | NotEqual -> Bool (a <> b)
     | _ -> raise (TypeError "Invalid operand types"))
  | Bool a, Bool b -> (match op with
    | And -> Bool (a && b)
    | Or -> Bool (a||b)
    | Equal -> Bool (a = b)
    | NotEqual -> Bool (a <> b)
    | _ -> raise (TypeError "bad operands"))
  | String a, String b ->
      (match op with
       | Concat -> String (a ^ b)
       | Equal ->   Bool (a = b)
       | NotEqual -> Bool (a <> b)
       | _ -> raise (TypeError "bad operands"))
  | _ -> raise (TypeError "Invalid operand types")

let rec eval_expr env e =
  match e with
  | Int _ | Bool _ | String _ | Closure _ -> e
  | ID x -> (match List.assoc_opt x env with
             | Some v -> v
             | None -> raise (DeclareError ("Unbound variable " ^ x)))
  | Not e1 ->
    (match eval_expr env e1 with
    | Bool b -> Bool (not b)
    | _ -> raise (TypeError "Expected bool"))
  | Binop (op, l, r) ->
    let lv = eval_expr env l in let rv = eval_expr env r in
    eval_binop op lv rv
  | If (c, a, b) ->
    (match eval_expr env c with
     | Bool true -> eval_expr env a
     | Bool false ->   eval_expr env b
     | _ -> raise (TypeError "Expected bool condition"))

  | Let (x, _, true, Fun (p, _, fbody), body) ->
      let rec f = Closure ((x, f) :: env, p, fbody) in eval_expr ((x, f) :: env) body
  | Let (x, _, _, e1, body) -> let v = eval_expr env e1 in eval_expr ((x,v)::env) body
  | Fun (p, _, body) -> Closure (env, p, body)
  | App (f, arg) ->
    (match eval_expr env f with
     | Closure (cenv, p, body) ->
       let v = eval_expr env arg in eval_expr ((p, v) :: cenv) body
     | _ -> raise (TypeError "Not a function"))
  | Record fields -> Record (List.map (fun (l, ex) -> (l, eval_expr env ex)) fields)
  | Select (l, e1) ->
    match eval_expr env e1 with
    | Record fs ->
      (match List.assoc_opt l fs with
        | Some v -> v
        | None -> raise (SelectError "Label not found"))
    | _ -> raise (TypeError "Not a record")

let rec eval_mutop env m =
  let strip () = List.map (fun (n, v, _) -> (n, v)) env in
  match m with
  | NoOp -> (env, TBlank, None)
  | Def (name, ty, e) ->
      let v = eval_expr (strip ()) e in
      ((name, v, ty) :: env, ty, Some v)
  | Expr (ty, e) ->
    let v = eval_expr (strip ()) e in (env, ty, Some v)
  | Seq (a, b) ->
    let (env2, _, _) = eval_mutop env a in
    eval_mutop env2 b
