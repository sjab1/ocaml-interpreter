open Types

let explode s =
  List.init (String.length s) (String.get s)

let implode chars = List.fold_left (fun acc c -> acc ^ String.make 1 c) "" chars ;;

let is_digit c =
  match c with
  | '0' .. '9' -> true
  | _ -> false

let is_letter = function
  | 'a' .. 'z' | 'A'..'Z' -> true
  |_ -> false

let rec conditional_list p l =
 match l with
 | x :: xs when p x ->
   let (a,b) = conditional_list p xs in  (x :: a, b)
 | _ -> ([] , l)

let word_token w =
  match w with
  | "if" -> Tok_If
  | "then"-> Tok_Then
  | "else" ->   Tok_Else
  | "not" -> Tok_Not
  | "let" -> Tok_Let
    | "rec" -> Tok_Rec
  | "in"  -> Tok_In
  | "def" -> Tok_Def
  | "fun" ->Tok_Fun
  | "true" -> Tok_Bool true
  | "false"-> Tok_Bool false
  | _ -> Tok_ID w


let int_token l =
    match int_of_string_opt (implode l) with
    | Some n -> Tok_Int n
    | None -> raise (InvalidInputException "bad int")

let tokenize input =
  let rec scan l =
    match l with
    | [] -> []
    | (' '|'\t'|'\n') :: t -> scan t
    | '>' :: '=' :: t -> Tok_GreaterEqual :: scan t
    | '<' :: '=' :: t ->   Tok_LessEqual :: scan t
    | '<' :: '>' :: t -> Tok_NotEqual::scan t
    | '|' :: '|' :: t -> Tok_Or :: scan t
    | '&' :: '&' :: t -> Tok_And ::scan t
    | '-' :: '>' :: t -> Tok_Arrow :: scan t
    | ';' :: ';' :: t -> Tok_DoubleSemi :: scan t
    | '(' :: ('-' :: after as rest) ->
      let (ds,tl) = conditional_list is_digit after in
        (match ds, tl with
          | _ :: _, ')' :: tl2 -> int_token ('-' :: ds) :: scan tl2
          | _ -> Tok_LParen :: scan rest)
    | '(' :: t -> Tok_LParen :: scan t
    | ')' :: t -> Tok_RParen :: scan t
    | '{' :: t -> Tok_LCurly :: scan t
    | '}' :: t-> Tok_RCurly :: scan t
    | '.' :: t -> Tok_Dot :: scan t
    | '=' :: t ->  Tok_Equal :: scan t
    | '>' :: t -> Tok_Greater :: scan t
    | '<' :: t -> Tok_Less :: scan t
    | '+' :: t -> Tok_Add :: scan t
    | '-' :: t -> Tok_Sub :: scan t
    | '*' :: t -> Tok_Mult :: scan t
    | '/' :: t -> Tok_Div :: scan t
    | '^' :: t -> Tok_Concat :: scan t
    | ';' :: t -> Tok_Semi :: scan t
    | '"' :: t ->
        let (s, tl) = conditional_list (fun c -> c <> '"') t in
      if tl = [] || List.hd tl <> '"' then raise (InvalidInputException "Unterminated string")
      else Tok_String (implode s) :: scan (List.tl tl)
    | c :: t when is_digit c ->
        let (ds,tl) = conditional_list is_digit t in
        int_token (c :: ds) :: scan tl
    | c :: t when is_letter c ->
       let (cs, tl) = conditional_list (fun x -> is_letter x || is_digit x) t in  word_token (implode (c :: cs)) :: scan tl
    | _ -> raise (InvalidInputException "Invalid input")
  in scan (explode input);;
