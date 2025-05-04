type document = 
Document of (string, header) Hashtbl.t * element list (* un document est une suite d'éléments *)


and header = 
  (* Hashtable pour permettre un accès rapide *)
  | Header of string * text_element list 
  | HeaderParam of string  * text_element list * int
  | Boolean of string * bool

(* Les element représentent les différentes parties du document *)
and element =
  | Title of text_element list       (* Correspond à "# <texte>" *)
  | SubTitle of text_element list    (* Correspond à "## <texte>" *)
  | Paragraph of text_element list   (* Un paragraphe de texte *)
  | BulletList of list_item list (* Liste à puces, chaque item étant défini ci-dessous *)
  | ForLoop  of string * range * element list
  | IfStmt of string * element list * element list option
  (* Le deuxième text_element est pour le else *)



and range =
  | Range of int * int
  | Data of text_element list
(* Les items de liste : simple ou complexe (avec imbriquement de plusieurs blocs) *)
and list_item =
  | SimpleItem of text_element list  (* Un item simple, directement un texte text_element *)
   | ComplexItem of element list  (*Un item qui contient plusieurs blocs, pour les listes imbriquées *)

(* Les éléments text_element permettent de représenter le texte à l'intérieur des blocs *)
and text_element =          (* Une chaîne de caractères (un mot ou une suite de caractères sans espaces clés) *)
  | Word of string
  | Macro of string * text_element list option
  | Italic of text_element list              (* Texte en italique, encapsulé dans '*' *)
  | Bold of text_element list                (* Texte en gras, encapsulé dans '**' *)
  | Link of (text_element list) * string       (* Lien : texte à afficher et URL *)
  | Color of text_element * text_element list (* Texte coloré : couleur et texte à afficher *)
  | ParamNum of int




(* Fonction d'affichage de l'AST *)
let rec (as_string) = function
  | [] -> ""
  | Title t :: rest -> Printf.sprintf "#(%s)\n" ( List.fold_right (fun elt str -> as_string_text_element elt ^ str) t "") ^ as_string rest
  | SubTitle t :: rest -> Printf.sprintf "##(%s)\n" ( List.fold_right (fun elt str -> as_string_text_element elt ^ str) t "") ^ as_string rest
  | Paragraph t :: rest -> Printf.sprintf "(%s)\n" ( List.fold_right (fun elt str -> as_string_text_element elt ^ str) t "") ^ as_string rest
  | BulletList items :: rest -> Printf.sprintf "(%s)\n" (String.concat "\n" (List.map as_string_list_item items)) ^ as_string rest

  | ForLoop (s, r, items) :: rest -> Printf.sprintf "for %s in %s\n%s" s (match r with
    | Range (a, b) -> Printf.sprintf "%d..%d" a b
    | Data l -> Printf.sprintf "%s" (List.fold_right (fun elt str -> as_string_text_element elt ^ str) l "")) (String.concat "\n" (List.map as_string [items])) ^ as_string rest
  | IfStmt (s, if_body, else_body) :: rest ->
    let macro = Printf.sprintf "%s" s in
    Printf.sprintf "if %s\n%s" macro (String.concat "\n" (List.map (as_string) [if_body])) ^
    match else_body with
    | Some else_body -> Printf.sprintf "\nelse\n%s" (String.concat "\n" (List.map (as_string) [else_body]))
    | None -> "" ^ as_string rest
  
and as_string_list_item = function
  | SimpleItem t -> Printf.sprintf "\\item %s" ( List.fold_right (fun elt str -> as_string_text_element elt ^ str) t "")
  | ComplexItem items -> Printf.sprintf "\\item {%s}" (String.concat "\n" [ as_string items])


and as_string_text_element = function
  | Word s -> Printf.sprintf "%s " s
  | Italic t -> Printf.sprintf "*%s*" (List.fold_right (fun elt str -> as_string_text_element elt ^ str) t "")
  | Bold t -> Printf.sprintf "**%s**" (List.fold_right (fun elt str -> as_string_text_element elt ^ str) t "")
  | Link (t, url) -> Printf.sprintf "[%s](%s)" (List.fold_right (fun elt str -> as_string_text_element elt ^ str) t "") url
  | Color (c, t) -> Printf.sprintf "\\color{%s}{%s}" (as_string_text_element c) (List.fold_right (fun elt str -> as_string_text_element elt ^ str) t "")
  | Macro( s, _) -> Printf.sprintf "\\%s" s
 
  | ParamNum n -> Printf.sprintf "%d" n












