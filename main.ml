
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
  | TRIPLE_STAR -> "TRIPLE_STAR"
 





  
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
  (* Créer un lexbuf à partir de l'entrée *)
  let lexbuf = Lexing.from_string input in

 try

  (* Analyser l'entrée et construire l'AST *)
  let ast = Parser.input Lexer.main lexbuf in
  match ast with
  |Document (h,e) ->
      (
      if String.equal !file "" then
          (* Créer le fichier HTML par défaut *)
          (Interpreteur.createFile h e)
      else
        (* Créer le fichier HTML *)
        (Interpreteur.createFile ~file:!file h e))
     
  with Parser.Error ->
    (* Gérer les erreurs de syntaxe en utilisant uniquement les positions définies dans le lexer *)
    let (nb_line, nb_col) = Lexer.get_nb () in
    
 
    let error_context =
      try
        (* Diviser le texte en lignes *)
        let lines = String.split_on_char '\n' input in
        let max_line = List.length lines in
        
        (* Obtenir la ligne d'erreur *)
        if nb_col = 1 && nb_line > 1 then
          (* Fonction récursive pour trouver la première ligne non vide en remontant *)
          let rec find_previous_non_empty_line current_line =
            if current_line < 1 then
              (* Aucune ligne non vide trouvée *)
              Printf.sprintf "\nErreur de syntaxe à la ligne %d, colonne %d" nb_line nb_col
            else
              (* Vérifier si cette ligne n'est pas vide *)
              let line_content = List.nth lines (current_line - 1) in
              if String.trim line_content = "" then
                (* Ligne vide, continuer à remonter *)
                find_previous_non_empty_line (current_line - 1)
              else
                (* Ligne non vide trouvée *)
                let pointer = String.make (String.length line_content) ' ' ^ "^" in
                Printf.sprintf "\nErreur de syntaxe: probablement ],} ou ) manquant à la ligne %d\n%s\n%s" 
                  current_line line_content pointer
          in
          (* Commencer la recherche à partir de la ligne précédente *)
          find_previous_non_empty_line (nb_line - 1)
        else
          (* Erreur standard *)
          if nb_line >= 1 && nb_line <= max_line then
            let error_line = List.nth lines (nb_line - 1) in
            let pointer = String.make (max 0 (nb_col - 1)) ' ' ^ "^" in
            Printf.sprintf "\nErreur de syntaxe à la ligne %d, colonne %d\n%s\n%s" 
              nb_line nb_col error_line pointer
          else
            Printf.sprintf "\nErreur de syntaxe à la ligne %d, colonne %d" nb_line nb_col
      with _ ->
        (* En cas d'erreur dans la détection, afficher simplement la position *)
        Printf.sprintf "\nErreur de syntaxe à la ligne %d, colonne %d" nb_line nb_col
    in
    
    Printf.printf "%s\n" error_context;
  
  exit 1
