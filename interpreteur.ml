
open Ast

open Utils




(* TODO: gérer le fait de mettre ou non les balises *)
(* ?mettre un argument `in` pour savoir dans quel balise on est *)

let find_macro (macros: Ast.header list )s = 
  try
    let macro = 
      List.find (function
        | Ast.Header (name, _) -> name = s
       ) macros    in
    macro
  with Not_found -> 
    Printf.printf "Macro %s not defined\n" s;
    let closest_macro = hamming macros s  in
    match closest_macro with
    | Some header  -> 
      let Ast.Header (name, _) = header in
      Printf.printf "Did you mean %s ?\n" name;
      (* If we want to suggest but not use the closest macro, still fail *)
      failwith (Printf.sprintf "Macro not defined")
    | None ->
      Printf.printf "No similar macro found\n";
      
    
      (* Si aucune macro n'est trouvée, on lève une exception *)
    
      failwith (Printf.sprintf "Macro not defined")


(** [toHTML elements] convertis une list d'element en une chaine de caractère.
  @param elements La liste des elements a convertir.
  @return une chaine de caractère représentant leur représentation HTML *)
let rec toHTML (macros : Ast.header list) = function
  | [] -> ""
  | Ast.Title t :: rest -> Printf.sprintf "<h1>%s</h1>\n%s" (List.fold_right (fun elt str -> toHTML_text_element macros elt ^ str) t "") (toHTML macros rest)
  | SubTitle t :: rest -> Printf.sprintf "<h2>%s</h2>\n%s" (List.fold_right (fun elt str -> toHTML_text_element macros elt ^ str) t "") (toHTML macros rest)
  | Paragraph t :: rest -> Printf.sprintf "<p>%s</p>\n%s" (List.fold_right (fun elt str -> toHTML_text_element macros elt ^ str) t "") (toHTML macros rest)
  | BulletList items :: rest -> Printf.sprintf "<ul>\n%s</ul>\n%s" (String.concat "\n" (List.map (toHTML_list_item macros) items)) (toHTML macros rest)
  | ForLoop (s, r, items) :: rest -> 
    begin
    match r with
    | Range (n_start,n_end) ->
     Printf.sprintf "%s\n%s" (toHTML_Range macros (s, n_start, n_end, items)) (toHTML macros rest)
    | Data lst -> 
      Printf.sprintf "%s\n%s" (toHTML_Data macros (s,lst,items)) (toHTML macros rest)
    end



(* Le plan :
1- Ajouter temporairement la valeur de l'itérateur aux macros en changeant a chaque passage
2- L'enlever une fois que tout est fini
3- Voir le cas ou la macro est déjà définie? erreur d'office je pense *)

(* Fonctions auxiliaires pour les for_loop *)
and toHTML_Range macros  = function
  | (s, n_start, n_end, items) -> 
    let rec aux n acc =
      if n > n_end then acc
      else
        let macros = Ast.Header (s, [Word (string_of_int n)]) :: macros in
        let items = List.map (toHTML macros) [items] in
        let str = String.concat "\n" items in
        aux (n + 1) (acc ^ str)
    in
    aux n_start ""


and toHTML_Data macros = function
| s,lst,items ->
  let rec aux lst acc = 
    match lst with
    | [] -> acc
    | h::t ->
      let macros = Ast.Header (s, [h]) :: macros in
      let items = List.map (toHTML macros) [items] in
      let str = String.concat "\n" items in
      aux t (acc ^ str)
  in
  aux lst ""




(* Fonction auxiliaire pour les list_item *)
and toHTML_list_item  macros = function
  | SimpleItem t -> Printf.sprintf "<li>%s</li>" (List.fold_right (fun elt str -> toHTML_text_element macros elt ^ str) t "")
  | ComplexItem t -> Printf.sprintf "<li>%s</li>" (List.fold_right (fun elt str ->
    (toHTML macros elt) ^ str) [t] "")

(* Fonction auxiliaire pour les text_element *)
and toHTML_text_element macros = function
  | Word s -> 
    if  s = "," then 
      Printf.sprintf "%s" s
  else 
    Printf.sprintf " %s" s
  | Macro s -> let macro = find_macro macros s in
    (match macro with
    | Header (_, value) -> 
      Printf.sprintf "%s" ((List.fold_right (fun elt str -> toHTML_text_element macros elt ^ str) value "")))

  | Italic t -> Printf.sprintf "<em>%s</em>" (List.fold_right (fun elt str -> toHTML_text_element macros elt ^ str) t "")
  | Bold t -> Printf.sprintf "<strong>%s</strong>" (List.fold_right (fun elt str -> toHTML_text_element macros elt ^ str) t "")
  | Link (t, url) -> Printf.sprintf "<a href=\"%s\">%s</a>" url (List.fold_right (fun elt str -> toHTML_text_element macros elt ^ str) t "")
  | Color (c, t) -> (
    Printf.printf "Color : %s\n" c;
    (* Vérifie si la couleur est au format hexadécimal *)
    (* Vérifie si la couleur est définie dans une macro *)
    
    (* Vérifie si la couleur est au format hexadécimal *)
    if String.length c <> 6 || not (String.for_all (fun x-> x >= '0' && x <= '9' || (x >= 'a' && x <= 'f') || (x >= 'A' && x <= 'F')) c) then (
      (* Si c'est pas au bon format on vérifie les macros *)
      let macro = 
        try find_macro macros c 
        with Not_found -> 
          failwith (Printf.sprintf "Invalid color format. Use hex format (RRGGBB) without the #.\n")  
      in
      match macro with
      | Header (_, value) -> 
        Printf.printf "Value : %s\n" (List.fold_right (fun elt str -> toHTML_text_element macros elt ^ str) value "");
        (* On remplace la couleur par la valeur de la macro *)

        let macroValue = (List.fold_right (fun elt str -> toHTML_text_element macros elt ^ str) value "")
      in 
   
        Printf.sprintf "<span style=\"color:#%s\">%s</span>" ( macroValue) (List.fold_right (fun elt str -> toHTML_text_element macros elt ^ str) t "") ) 
    else (
     
    Printf.sprintf "<span style=\"color:#%s\">%s</span>" c (List.fold_right (fun elt str -> toHTML_text_element macros elt ^ str) t "") ))


let print_macros macros =
    Printf.printf "Macros :\n";
    List.iter (function
      | Ast.Header (name, value) -> Printf.printf "%s : %s\n" name (List.fold_right (fun elt str -> toHTML_text_element macros elt ^ str) value "")
    ) macros






let header oc =
  Printf.fprintf oc "<!DOCTYPE html>\n";
  Printf.fprintf oc "<html lang=\"fr\">\n";
  Printf.fprintf oc "<head>\n";
  Printf.fprintf oc "<meta charset=\"UTF-8\">\n";
  Printf.fprintf oc "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1.0\">\n";
  Printf.fprintf oc "<title>Document</title>\n";
  Printf.fprintf oc "</head>\n"

(** [createFile ast file] convertis un arbre syntaxique abstraite en un fichier HTML sous le nom [file.html].
  @param ast L'arbre syntaxique abstrait à convertir.
  @param file Le nom du fichier de sortie (valeur par défaut [index]).
  @return une chaine de caractère représentant leur représentation HTML *)
let createFile ?(file = "index") macros ast= 

  print_macros macros;
(* TODO : Gérer les macro et les remplacer par leur vrai valeurs *)
  let file = if Filename.check_suffix file ".html" then file else file ^ ".html" in
  let oc = open_out file in
  header oc;
  Printf.fprintf oc "<body>\n";
  Printf.fprintf oc "%s" (toHTML macros ast);
  Printf.fprintf oc "</body>\n";
  Printf.fprintf oc "</html>\n";
  close_out oc;
  Printf.printf "File %s created\n" file;