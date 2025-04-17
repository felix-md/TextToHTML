
open Parser

let lexbuf = Lexing.from_channel stdin 


let to_string = function
   WORD s -> Printf.sprintf "WORD(%s)" s
  | ITEM -> "ITEM"
  | TITLE -> "TITLE"
  | SUBTITLE -> "SUBTITLE"
  | HEAVY_STAR -> "HEAVY_STAR"
  | ITALIC_STAR -> "ITALIC_STAR"
  | LBRACKET -> "LBRACKET"
  | RBRACKET -> "RBRACKET"
  | LPAREN -> "LPAREN"
  | RPAREN -> "RPAREN"
  | D_EOL -> "D_EOL"
  | EOL -> "EOL"
  | EOF -> "EOF"


let rec print_all_tokens lexbuf =
  let token = Lexer.main lexbuf in 
  Printf.printf "%s\n" (to_string token);
  if token <> EOF then
    print_all_tokens lexbuf


let pretty_print_all_tokens lexbuf =
  let rec aux lexbuf nb_tab =
    let token = Lexer.main lexbuf in
    let tabs = String.make nb_tab '\t' in
    match token with
    | EOF -> Printf.printf "%sEOF\n" tabs
    | TITLE -> Printf.printf "%sTITLE\n" tabs; aux lexbuf (nb_tab + 1)
    | SUBTITLE -> Printf.printf "%sSUBTITLE\n" tabs; aux lexbuf (nb_tab + 1)
    | ITEM -> Printf.printf "%sITEM\n%s- " tabs tabs; aux lexbuf nb_tab
    | HEAVY_STAR -> Printf.printf "%sHEAVY_STAR\n" tabs; aux lexbuf nb_tab
    | ITALIC_STAR -> Printf.printf "%sITALIC_STAR\n" tabs; aux lexbuf nb_tab
    | LBRACKET -> Printf.printf "%sLBRACKET\n" tabs; aux lexbuf nb_tab
    | RBRACKET -> Printf.printf "%sRBRACKET\n" tabs; aux lexbuf nb_tab
    | LPAREN -> Printf.printf "%sLPAREN\n" tabs; aux lexbuf nb_tab
    | RPAREN -> Printf.printf "%sRPAREN\n" tabs; aux lexbuf nb_tab
    | D_EOL -> Printf.printf "%sD_EOL\n" tabs; aux lexbuf nb_tab
    | EOL -> Printf.printf "%sEOL\n" tabs; aux lexbuf (if nb_tab - 1 < 0 then 0 else nb_tab - 1)
    | _ -> Printf.printf "%s%s" tabs (to_string token); aux lexbuf nb_tab
  in
  aux lexbuf


(* !Ça test bien notre Lexer *)
let _ = pretty_print_all_tokens lexbuf 0
(* ?Notre Lexer ne fonctionne pas encore *)
