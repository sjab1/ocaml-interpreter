open Types
open Utils

let expect t toks =
  match toks with
  | h :: r when h = t -> r
  | _ -> raise (InvalidInputException "expected different token")

let rec parse_expression toks =
  match toks with
  | Tok_Let :: r ->
        let isrec, r2=
            match r with
            | Tok_Rec :: rest -> (true, rest)
            | _ -> (false, r)
          in
        (match r2 with
       | Tok_ID x :: Tok_Equal :: r3 ->
           let (v, r4) = parse_expression r3 in
           let (b, r5) = parse_expression (expect Tok_In r4) in (Let (x, TBlank, isrec, v, b), r5)
       | _ -> raise (InvalidInputException "bad let"))
  | Tok_If :: r ->
      let (c, r) = parse_expression r in
      let r = expect Tok_Then r  in
      let (a, r) = parse_expression r in
      let (b, r) = parse_expression (expect Tok_Else r) in (If (c, a, b), r)
  | Tok_Fun :: Tok_ID x :: Tok_Arrow :: r ->
let (b, r') = parse_expression r in (Fun (x, TBlank, b), r')
  | _ -> parse_or toks



and parse_or toks =
  let (l, r) = parse_and toks in
  match r with
  | Tok_Or :: t ->
      let (rhs, t2) = parse_or t in (Binop (Or, l, rhs), t2)
  | _ -> (l, r)


and parse_and toks =
  let (l, r) = parse_equality toks in
  match r with
  | Tok_And :: t ->
      let (rhs, t2) = parse_and t in (Binop (And, l, rhs), t2)
  | _ -> (l, r)

and parse_equality toks =
  let (l, r) = parse_relational toks in
  match r with
  | Tok_Equal :: t ->
      let (rhs, t2) = parse_equality t in (Binop (Equal, l, rhs), t2)
  | Tok_NotEqual :: t -> let (rhs, t2) = parse_equality t in (Binop (NotEqual, l, rhs), t2)
  | _ -> (l, r)

and parse_relational toks =
  let (l, r) = parse_additive toks in let go op t = let (rhs, t2) = parse_relational t in
    (Binop (op, l, rhs), t2) in
  match r with
  | Tok_Less :: t -> go Less t
  | Tok_Greater :: t -> go Greater t
  | Tok_LessEqual :: t -> go LessEqual t
  | Tok_GreaterEqual :: t -> go GreaterEqual t
  | _ -> (l, r)

and parse_additive toks =
  let (l, r) = parse_mult toks in
  match r with
  | Tok_Add :: t ->
    let (rhs, t2) = parse_additive t in (Binop (Add, l, rhs), t2)
  | Tok_Sub :: t ->
      let (rhs, t2) = parse_additive t in (Binop (Sub, l, rhs), t2)
  | _ -> (l, r)

and parse_mult toks =
  let (l, r) = parse_concat toks in
  match r with
  | Tok_Mult :: t ->
      let (rhs, t2) = parse_mult t in (Binop (Mult, l, rhs), t2)
  | Tok_Div :: t ->
      let (rhs, t2) = parse_mult t in (Binop (Div, l, rhs), t2)
  | _ -> (l, r)

and parse_concat toks =
  let (l, r) = parse_unary toks in
  match r with
  | Tok_Concat :: t ->
      let (rhs, t2) = parse_concat t in (Binop (Concat, l, rhs), t2)
  | _ -> (l, r)

and parse_unary toks =
  match toks with
  | Tok_Not :: t ->
      let (e, t2) = parse_unary t in (Not e, t2)
  | _ -> parse_application toks

and parse_application toks =
  let (f, r) = parse_selection toks in
  match r with
  | Tok_Int _ :: _ | Tok_Bool _ :: _ | Tok_String _ :: _ | Tok_ID _ :: _
  | Tok_LParen :: _ | Tok_LCurly :: _ ->
      let (a, r2) = parse_primary r in  (App (f, a), r2)
  | _ -> (f, r)

and parse_selection toks =
  let (e, r) = parse_primary toks in
  match r with
  | Tok_Dot :: Tok_ID x :: t -> (Select (Lab x, e), t)
  | _ -> (e, r)

and parse_primary toks =
  match toks with
  | Tok_Int n :: t -> (Int n, t)
  | Tok_Bool b :: t -> (Bool b, t)
  | Tok_String s :: t -> (String s, t)
  | Tok_ID x :: t -> (ID x, t)
  | Tok_LParen :: t ->
      let (e, t2) = parse_expression t in (e, expect Tok_RParen t2)
  | Tok_LCurly :: Tok_RCurly :: t -> (Record [], t)
  | Tok_LCurly :: t ->
      let (fs, t2) = parse_fields t in (Record fs, t2)
  | _ -> raise (InvalidInputException "unexpected token in primary")

and parse_fields toks =
  match toks with
  | Tok_ID x :: Tok_Equal :: t ->
      let (v, t2) = parse_expression t in
      (match t2 with
       | Tok_Semi :: t3 ->
           let (more, t4) = parse_fields t3 in ((Lab x, v) :: more, t4)
       | Tok_RCurly :: t3 -> ([(Lab x, v)], t3)
       | _ -> raise (InvalidInputException "bad record"))
  | _ -> raise (InvalidInputException "bad record field")

let parse_expr toks =
  let (e, r) = parse_expression toks in if r <> [] then
  raise (InvalidInputException "leftover tokens") else e

let rec parse_mutop toks =
  if toks = [Tok_DoubleSemi] then NoOp
  else if toks = [] then raise (InvalidInputException "empty input")
  else
    let (m, rest) =
      match toks with
      | Tok_Def :: Tok_ID x :: Tok_Equal :: r ->
          let (e, r2) = parse_expression r in (Def (x, TBlank, e), expect Tok_DoubleSemi r2)
      | _ -> let (e, r2) = parse_expression toks in (Expr (TBlank, e), expect Tok_DoubleSemi r2)
    in if rest = [] then
    m else Seq (m, parse_mutop rest)
