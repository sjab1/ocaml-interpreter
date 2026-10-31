open Types

let fresh = 
  let count = ref 0 in
  fun () -> let x = !count in count := !count + 1; x

let mutop_env_to_ctx env = List.map (fun (s,_e,t) -> (s,t)) env

(**********************************
 * BEGIN ACTUAL PARSE HELPER CODE *
 **********************************)

(*
let string_of_in_channel (ic : in_channel) : string =
  let lines : string list =
    let try_read () =
      try Some (input_line ic ^ "\n") with End_of_file -> None
    in
    let rec loop acc =
      match try_read () with Some s -> loop (s :: acc) | None -> List.rev acc
    in
    loop []
  in

  List.fold_left (fun a e -> a ^ e) "" @@ lines

let tokenize_from_channel (c : in_channel) : token list =
  Lexer.tokenize @@ string_of_in_channel c

let tokenize_from_file (filename : string) : token list =
  let c = open_in filename in
  let s = tokenize_from_channel c in
  close_in c;
  s
*)
