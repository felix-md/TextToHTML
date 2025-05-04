
open Parser
open Ast


let lexbuf = Lexing.from_channel stdin 


let  to_string = function
  | WORD s -> Printf.sprintf "WORD(%s)" s
  | ITEM -> "ITEM"
  | TITLE -> "TITLE"
  | SUBTITLE -> "SUBTITLE"
  | HEAVY_STAR -> "HEAVY_STAR"
  | ITALIC_STAR -> "ITALIC_STAR"
  | LBRACKET -> "LBRACKET"
  | RBRACKET -> "RBRACKET"
  | LPAREN -> "LPAREN"
  | RPAREN -> "RPAREN"
  | COLOR -> "COLOR"
  | LBRACE -> "LBRACE"
  | RBRACE -> "RBRACE"
  | D_EOL -> "D_EOL"
  | EOF -> "EOF"
  | DEFINE -> "DEFINE"
  | B_DOC -> "B_DOC"
  | E_DOC -> "E_DOC"
  | MACRO s -> Printf.sprintf "MACRO(%s)" s
  | RANGE -> "RANGE"
  | IN -> "IN"
  | FOR -> "FOR"
  | NUMBER n -> Printf.sprintf "NUMBER(%d)" n
  | COMMA -> "COMMA"
  | TRUE -> "TRUE"
  | FALSE -> "FALSE"
  | BOOLEAN -> "BOOLEAN"
  | IF -> "IF"
  | ELSE -> "ELSE"
  | PARAM_NUM n -> Printf.sprintf "PARAM_NUM(%d)" n





  
let rec print_all_tokens lexbuf =
  let token = Lexer.main lexbuf in 
  Printf.printf "%s\n\n" (to_string token);
  if token <> EOF then
    print_all_tokens lexbuf


  (** 
    [read_all ic] lit l'intégralité du contenu du canal [ic] et le retourne sous forme de chaîne de caractères.
    @param ic Le canal d'entrée à lire.
    @return Une chaîne de caractères contenant tout le contenu de [ic].
  *)
    let read_all ic =
    let buf = Buffer.create 4096 in
    (try
       while true do
         Buffer.add_char buf (input_char ic)
       done
     with End_of_file -> ());
    Buffer.contents buf
  


let () =
  let file = ref "" in
  (* TODO: bien gérer les nombres d'arguments *)
  (* Vérifier si un fichier a été passé en argument *)
  if Array.length Sys.argv > 1 then
    file := Sys.argv.(1) ;
    Printf.printf "Nom du fichier : %s\n" !file;



  (* Lire l'entrée standard jusqu'à la fin de fichier *)
  let input = read_all stdin in

  (* Copie de deux lexbuf pour pouvoir afficher les token  et l'ast *)
  let lexbuf1 = Lexing.from_string input in
  let lexbuf2 = Lexing.from_string input in
  Printf.printf "Tokens : \n\n";
  (* Afficher tous les tokens*)
  print_all_tokens lexbuf1;

  Printf.printf "AST : \n\n";
  (* Analyser l'entrée et construire l'AST *)
  let ast = Parser.input Lexer.main lexbuf2 in
  match ast with
  |Document (h,e) ->
      (Printf.printf "Header : \n";
      Printf.printf "%s\n" (Ast.as_string e);
      if String.equal !file "" then
          (* Créer le fichier HTML par défaut *)
          (Interpreteur.createFile h e)
      else
        (* Créer le fichier HTML *)
        (Interpreteur.createFile ~file:!file h e))
        

