open Ast






let find_macro (macros) s = 
  try
    Hashtbl.find macros s
  with Not_found -> 
    Printf.printf "Macro %s not defined\n" s;
    let closest_macro = Utils.hamming_hashtbl macros s in
    match closest_macro with
    | Some header  -> 
      Printf.printf "Did you mean %s ?\n" (match header with
        | Ast.Header (name, _) 
        | Ast.Boolean (name, _) 
        | Ast.HeaderParam (name, _, _) -> name);
      failwith (Printf.sprintf "Macro not defined")
    | None ->
      Printf.printf "No similar macro found\n";
      failwith (Printf.sprintf "Macro not defined")


(** [toHTML elements] convertis une list d'element en une chaine de caractère.
  @param elements La liste des elements a convertir.
  @return une chaine de caractère représentant leur représentation HTML *)
let rec toHTML (macros) = function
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
  | IfStmt (s, if_body, else_body) :: rest ->
    let macro = find_macro macros s in
    match macro with
    | HeaderParam (_, _, _) ->
      Printf.printf "Un booléen se défini avec \\boolean {<nom>} {<valeur>}\n";
      Printf.printf "Macro %s is not a boolean\n" s;
      failwith (Printf.sprintf "Macro %s is not a boolean\n" s)
    | Header (_,_) ->
      Printf.printf "Un booléen se défini avec \\boolean {<nom>} {<valeur>}\n";
      Printf.printf "Macro %s is not a boolean\n" s;
      failwith (Printf.sprintf "Macro %s is not a boolean\n" s)
    | Boolean (_, value) ->
      if value then 
        Printf.sprintf "%s\n%s" (String.concat "" (List.map (toHTML macros) [if_body])) (toHTML macros rest)
      else
        match else_body with
        | Some else_body -> Printf.sprintf "%s\n%s" (String.concat "\n" (List.map (toHTML macros) [else_body])) (toHTML macros rest)
        | None -> toHTML macros rest





(* Fonctions auxiliaires pour les for_loop *)
and toHTML_Range macros  = function
  | (s, n_start, n_end, items) -> 
    let rec aux n acc =
      if n > n_end then acc
      else
        let macros = Hashtbl.copy macros in
        Hashtbl.add macros s (Ast.Header (s, [Word (string_of_int n)]));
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
      let macros = Hashtbl.copy macros in
      Hashtbl.add macros s (Ast.Header (s, [h]));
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
    if  List.mem s [","; "."; "!"; "?"] then 
      Printf.sprintf "%s" s
  else 
    Printf.sprintf " %s" s
  | Macro (s, args) -> let macro = find_macro macros s in
    begin
    match args, macro with
    | None, Header (_, value) -> 
      Printf.sprintf "%s" ((List.fold_right (fun elt str -> toHTML_text_element macros elt ^ str) value ""))
    | None, Boolean (_, value) ->
      Printf.sprintf "%b" value
    | None, HeaderParam (name, _, param) ->
      failwith (Printf.printf "%s Macro take %d parameters\n" name param;
        Printf.sprintf "Macro %s take %d parameters\n" name param;)
    | Some args, HeaderParam (name, value, param) -> 
      begin
      if List.length args <> param then
        failwith (Printf.printf "Macro %s take %d parameters\n" name param;
          Printf.sprintf "Macro %s take %d parameters\n" name param;)
      else
        toHTML_params_macro macros value args;
      end
    | Some _, _ -> Printf.printf "%s macro don't take parameters\n" s;
    failwith (Printf.sprintf  "%s macro don't take parameters\n" s);
      end
  | ParamNum n -> Printf.sprintf "%d" n
  | Italic t -> Printf.sprintf "<em>%s</em>" (List.fold_right (fun elt str -> toHTML_text_element macros elt ^ str) t "")
  | Bold t -> Printf.sprintf "<strong>%s</strong>" (List.fold_right (fun elt str -> toHTML_text_element macros elt ^ str) t "")
  | Link (t, url) -> Printf.sprintf "<a href=\"%s\" \">%s</a>" url (List.fold_right (fun elt str -> toHTML_text_element macros elt ^ str) t "")
  | Color (c, t) -> (
    

    let str = toHTML_text_element macros c in
    let str = String.trim str in
    (* On vérifie si c est une couleur valide *)
    if not (Utils.is_a_color str) then (
      failwith (Printf.sprintf "Invalid color format. Use hex format (RRGGBB) without the #.\n")
    )
    else
      Printf.sprintf "<span style=\"color:#%s\">%s</span>" str (List.fold_right (fun elt str -> toHTML_text_element macros elt ^ str) t "") )

and toHTML_params_macro macros value args =
  (* Remplace les ParamNum i par le ième argument de args *)
  let rec aux value args acc = 
    match value with
    | [] -> acc
    | h::t ->
      match h with
      | ParamNum n -> 
        let arg = List.nth args (n - 1) in
        Printf.sprintf "%s" (List.fold_right (fun elt str -> toHTML_text_element macros elt ^ str) [arg] "")
        ^ aux t args acc

      | Word s -> 
        s ^ aux t args acc
      | Macro (_, _) ->
        let macro_result = toHTML_text_element macros h in
        macro_result ^ aux t args acc
      | Italic inner_elements ->
        (* Traiter les éléments intérieurs avec la même fonction aux *)
        Printf.sprintf "<em>%s</em>" (aux inner_elements args "")
        ^ aux t args acc
      | Bold inner_elements ->
        (* Traiter les éléments intérieurs avec la même fonction aux *)
        Printf.sprintf "<strong>%s</strong>" (aux inner_elements args "")
        ^ aux t args acc
      | Link (inner_elements, url) ->
        (* Traiter les éléments intérieurs avec la même fonction aux *)
        Printf.sprintf "<a href=\"%s\">%s</a>" url (aux inner_elements args "")
        ^ aux t args acc
      | Color (c, inner_elements) ->
        
        let str = toHTML_text_element macros c in
        let str = String.trim str in
        (* On vérifie si c est une couleur valide *)
        if not (Utils.is_a_color str) then (
          failwith (Printf.sprintf "Invalid color format. Use hex format (RRGGBB) without the #.\n")
        )
        else
        (* Traiter les éléments intérieurs avec la même fonction aux *)
        Printf.sprintf "<span style=\"color:#%s\">%s</span>" str (aux inner_elements args "")
        ^ aux t args acc
  in  
  aux value args ""


let print_macros macros =
    Printf.printf "Macros :\n";
    Hashtbl.iter (fun name macro ->
      match macro with
      | Ast.Header (_, value) -> Printf.printf "%s : %s\n" name (List.fold_right (fun elt str -> toHTML_text_element macros elt ^ str) value "")
      | Ast.Boolean (_, value) -> Printf.printf "%s : %b\n" name value
      | Ast.HeaderParam (_, value, param) -> Printf.printf "%s : %s (%d)\n" name (List.fold_right (fun elt str -> toHTML_text_element macros elt ^ str) value "") param
    ) macros






let header oc =
  Printf.fprintf oc "<!DOCTYPE html>\n";
  Printf.fprintf oc "<html lang=\"fr\">\n";
  Printf.fprintf oc "<head>\n";
  Printf.fprintf oc "<meta charset=\"UTF-8\">\n";
  Printf.fprintf oc "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1.0\">\n";
  Printf.fprintf oc "<title>Document</title>\n";
  Printf.fprintf oc "</head>\n";
  Printf.fprintf oc "<style>\n";
  Printf.fprintf oc "span[style] > a {\n";
  Printf.fprintf oc "            color: inherit;\n";
  Printf.fprintf oc "        }\n";
  Printf.fprintf oc "        a {\n";
  Printf.fprintf oc "            color: blue; \n";
  Printf.fprintf oc "        }\n";
  Printf.fprintf oc "</style>\n"


(** [createFile ast file] convertis un arbre syntaxique abstraite en un fichier HTML sous le nom [file.html].
  @param ast L'arbre syntaxique abstrait à convertir.
  @param file Le nom du fichier de sortie (valeur par défaut [index]).
  @return une chaine de caractère représentant leur représentation HTML *)
let createFile ?(file = "index") macros ast= 

  (* print_macros macros; *)
  let file = if Filename.check_suffix file ".html" then file else file ^ ".html" in
  let oc = open_out file in
  header oc;
  Printf.fprintf oc "<body>\n";
  Printf.fprintf oc "%s" (toHTML macros ast);
  Printf.fprintf oc "</body>\n";
  Printf.fprintf oc "</html>\n";
  close_out oc;
  Printf.printf "File %s created\n" file