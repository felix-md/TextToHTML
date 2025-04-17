type document = 
element list (* un document est une suite d'éléments *)

(* Les element représentent les différentes parties du document *)
and element =
  | Title of text_element list       (* Correspond à "# <texte>" *)
  | SubTitle of text_element list    (* Correspond à "## <texte>" *)
  | Paragraph of text_element list   (* Un paragraphe de texte *)
  | BulletList of list_item list (* Liste à puces, chaque item étant défini ci-dessous *)

(* Les items de liste : simple ou complexe (avec imbriquement de plusieurs blocs) *)
and list_item =
  | SimpleItem of text_element list  (* Un item simple, directement un texte text_element *)
  (* | ComplexItem of element list  Un item qui contient plusieurs blocs, pour les listes imbriquées *)

(* Les éléments text_element permettent de représenter le texte à l'intérieur des blocs *)
and text_element =
  | Word of string                     (* Une chaîne de caractères (un mot ou une suite de caractères sans espaces clés) *)
  | Italic of text_element list              (* Texte en italique, encapsulé dans '*' *)
  | Bold of text_element list                (* Texte en gras, encapsulé dans '**' *)
  | Link of (text_element list) * string       (* Lien : texte à afficher et URL *)





 




