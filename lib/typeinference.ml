open Types
open Utils



let rec substitute constr tyT =
  match tyT with
  | TTick _ ->
      (match List.assoc_opt tyT constr with
       | Some t when t <> tyT -> substitute constr t
       | _ -> tyT)
  | TArrow (a, b) -> TArrow (substitute constr a, substitute constr b)
  | TRec fields ->
      TRec (List.map (fun (label, t) -> (label, substitute constr t)) fields)
  | TInt | TBool | TString | TBlank -> tyT

let rec occurs variable tyT =
  match tyT with
  | TTick n -> n = variable
  | TArrow (a, b) -> occurs variable a || occurs variable b
  | TRec fields -> List.exists (fun (_, t) -> occurs variable t) fields
  | TInt | TBool | TString | TBlank -> false

let rec unify constr =
  match constr with
  | [] -> []
  | (a, b)::rest when a = b -> unify rest
  | (TTick n, t)::rest | (t, TTick n)::rest ->
      if occurs n t then failwith "Infinite type"
      else
        let binding = [(TTick n, t)] in let remaining = List.map(fun (a, b) -> (substitute binding a, substitute binding b)) rest
        in let solved = unify remaining in (TTick n, substitute solved t) :: solved
  | (TArrow (a, b), TArrow (c, d))::rest -> unify ((a, c) :: (b, d) :: rest)
  | (TRec fields1, TRec fields2)::rest ->
      if List.length fields1 <> List.length fields2 then
        failwith "Record types have different fields"
      else
        let pairs = List.map
          (fun (label, t) ->
            match List.assoc_opt label fields2 with
            | Some other -> (t, other)
            | None -> failwith "Record types have different fields")
          fields1
        in unify (pairs @ rest)
  | _ -> failwith "Types do not match"


let rec recon ctx expr =
  match expr with
  | Int _ -> (TInt, [], expr)
  | Bool _ -> (TBool, [], expr)
  | String _ -> (TString, [], expr)
  | ID name ->
      (match List.assoc_opt name ctx with
       | Some t -> (t, [], expr)
       | None -> failwith ("Unbound variable " ^ name))

  | Not body ->
      let t, constr, body = recon ctx body in
      (TBool, (t, TBool) :: constr, Not body)

  | Binop (op, left, right) ->
      let lt, lc, left = recon ctx left in
      let rt, rc, right = recon ctx right in
      let result, required =
        match op with
        | Add | Sub | Mult | Div -> (TInt, [(lt, TInt); (rt, TInt)])
        | And | Or -> (TBool, [(lt, TBool); (rt, TBool)])
        | Concat -> (TString, [(lt, TString); (rt, TString)])
        | Greater | Less | GreaterEqual | LessEqual | Equal | NotEqual ->
            (TBool, [(lt, rt)])
      in (result, required @ lc @ rc, Binop (op, left, right))

  | If (cond, yes, no) ->
      let cond_type, c1, cond = recon ctx cond in
      let yes_type, c2, yes = recon ctx yes in
      let no_type, c3, no = recon ctx no in
      let required = [(cond_type, TBool); (yes_type, no_type)] in (yes_type, required @ c1 @ c2 @ c3, If (cond, yes, no))

  | Fun (name, _, body) ->
      let param = TTick (fresh ()) in
      let body_type, constr, body = recon ((name, param) :: ctx) body in (TArrow (param, body_type), constr, Fun (name, param, body))

  | App (fn, arg) -> let fn_type, c1, fn = recon ctx fn in
      let arg_type, c2, arg = recon ctx arg in
      let result = TTick (fresh ()) in
      let required = (fn_type, TArrow (arg_type, result)) in (result, required :: (c1 @ c2), App (fn, arg))

  | Let (name, _, recursive, value, body) -> let value_type, c1, value = recon ctx value in
      let body_type, c2, body = recon ((name, value_type) :: ctx) body in (body_type, c1 @ c2, Let (name, value_type, recursive, value, body))

  | Record fields ->
      let rec helper fields =
        match fields with
        | [] -> ([], [], [])
        | (label, value)::rest ->
            let t, constr, value = recon ctx value in
            let types, remaining, values = helper rest in
            ((label, t) :: types, constr @ remaining, (label, value) :: values)
      in let types, constr, values = helper fields in (TRec types, constr, Record values)

  | Select (label, record) -> let t, constr, record = recon ctx record in
      (match t with
       | TRec fields ->
           (match List.assoc_opt label fields with
            | Some field_type -> (field_type, constr, Select (label, record))
            | None -> failwith "Record label not found")
       | _ -> failwith "Selection requires a record")

  | Closure _ -> failwith "Cannot infer a runtime closure"

let rec annotate constr expr =
  let walk = annotate constr in
  match expr with
  | Int _ | Bool _ | String _ | ID _ -> expr
  | Fun (name, t, body) -> Fun (name, substitute constr t, walk body)
  | Let (name, t, recursive, value, body) ->
      Let (name, substitute constr t, recursive, walk value, walk body)
  | Not body -> Not (walk body)
  | Binop (op, left, right) -> Binop (op, walk left, walk right)
  | If (cond, yes, no) -> If (walk cond, walk yes, walk no)
  | App (fn, arg) -> App (walk fn, walk arg)
  | Record fields ->
      Record (List.map (fun (label, value) -> (label, walk value)) fields)
  | Select (label, record) -> Select (label, walk record)
  | Closure _ -> failwith "Cannot annotate a runtime closure"

let infer expr = let _, constr, expr = recon [] expr in annotate (unify constr) expr;;



let rec collect_mutop ctx directive =
  match directive with
  | NoOp -> (ctx, [], NoOp)
  | Def (name, _, expr) -> let t, constr, expr = recon ctx expr in ((name, t) :: ctx, constr, Def (name, t, expr))
  | Expr (_, expr) -> let t, constr, expr = recon ctx expr in (ctx, constr,Expr (t, expr))
  | Seq (first, second) -> let ctx, c1, first = collect_mutop ctx first in
      let ctx, c2, second = collect_mutop ctx second in (ctx, c1 @ c2, Seq (first, second))

let rec annotate_mutop constr directive =
  match directive with
  | NoOp -> NoOp
  | Def (name, t, expr) -> Def (name, substitute constr t, annotate constr expr)
  | Expr (t, expr) ->Expr (substitute constr t, annotate constr expr)
  | Seq (first, second) -> Seq (annotate_mutop constr first, annotate_mutop constr second)

let infer_mutop ctx directive = let _, constr, directive = collect_mutop ctx directive in  annotate_mutop (unify constr) directive
