
open Ast


(** [toHTML elements] convertis une list d'element en une chaine de caractère.
  @param elements La liste des elements a convertir.
  @return une chaine de caractère représentant leur représentation HTML *)
let rec toHTML = function
  | [] -> ""
  | Title t :: rest -> Printf.sprintf "<h1>%s</h1>\n%s" (List.fold_right (fun elt str -> toHTML_text_element elt ^ str) t "") (toHTML rest)
  | SubTitle t :: rest -> Printf.sprintf "<h2>%s</h2>\n%s" (List.fold_right (fun elt str -> toHTML_text_element elt ^ str) t "") (toHTML rest)
  | Paragraph t :: rest -> Printf.sprintf "<p>%s</p>\n%s" (List.fold_right (fun elt str -> toHTML_text_element elt ^ str) t "") (toHTML rest)
  | BulletList items :: rest -> Printf.sprintf "<ul>\n%s</ul>\n%s" (String.concat "\n" (List.map toHTML_list_item items)) (toHTML rest)

(* Fonction auxiliaire pour les list_item *)
and toHTML_list_item = function
  | SimpleItem t -> Printf.sprintf "<li>%s</li>" (List.fold_right (fun elt str -> toHTML_text_element elt ^ str) t "")
  | ComplexItem t -> Printf.sprintf "<li>%s</li>" (List.fold_right (fun elt str ->
    (toHTML elt) ^ str) [t] "")

(* Fonction auxiliaire pour les text_element *)
and toHTML_text_element = function
  | Word s -> Printf.sprintf "%s " s
  | Italic t -> Printf.sprintf "<em>%s</em>" (List.fold_right (fun elt str -> toHTML_text_element elt ^ str) t "")
  | Bold t -> Printf.sprintf "<strong>%s</strong>" (List.fold_right (fun elt str -> toHTML_text_element elt ^ str) t "")
  | Link (t, url) -> Printf.sprintf "<a href=\"%s\">%s</a>" url (List.fold_right (fun elt str -> toHTML_text_element elt ^ str) t "")
  | Color (c, t) -> 
    (* Vérifie si la couleur est au format hexadécimal *)
    if String.length c <> 6 || not (String.for_all (fun x-> x >= '0' && x <= '9' || (x >= 'a' && x <= 'f') || (x >= 'A' && x <= 'F')) c) then
      failwith "Invalid color format. Use hex format (RRGGBB) without the #."
    else
    Printf.sprintf "<span style=\"color:#%s\">%s</span>" c (List.fold_right (fun elt str -> toHTML_text_element elt ^ str) t "") 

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
let createFile ?(file = "index") ast= 
  let file = if Filename.check_suffix file ".html" then file else file ^ ".html" in
  let oc = open_out file in
  header oc;
  Printf.fprintf oc "<body>\n";
  Printf.fprintf oc "%s" (toHTML ast);
  Printf.fprintf oc "</body>\n";
  Printf.fprintf oc "</html>\n";
  close_out oc;
  Printf.printf "File %s created\n" file;