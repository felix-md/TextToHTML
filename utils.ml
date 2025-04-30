(** [hamming macros m] Calcule la distance de Hamming entre une macro et les entrées
  @param macros liste des macros du programme
  @param m macro à analyser
  @return nombre minimum d'erreurs (distance de Hamming) entre la macro et les entrées
*)
let hamming macros m =
  if macros = [] then
  failwith "No macros defined"
  else
  let string_distance s1 s2 =
    let len1, len2 = String.length s1, String.length s2 in
    let min_len = min len1 len2 in
    let count = ref 0 in
    for i = 0 to min_len - 1 do
    if s1.[i] <> s2.[i] then incr count
    done;
    !count + abs (len1 - len2)
  in

  (* Si aucune macro n'est trouvée, on lève une exception *)
  
  let closest_macro = ref None in
  let min_distance = ref (String.length m / 3) in
  List.iter
    (fun header ->
    match header with
    | Ast.Header (name, _) ->
      
      let dist = string_distance name m in
      
      if dist <= !min_distance then 
      begin
        min_distance := dist;
        closest_macro := Some header
      end)
    ( macros);
  
  !closest_macro

(**Supprime les balises HTML (tags) d'une chaîne de caractères.
 *
 * @param str La chaîne de caractères contenant potentiellement des balises
 * @return La chaîne de caractères sans les balises
 *)
let remove_tags str =
  (* Remove only the first tag (opening and closing) *)
  let aux str =
    if String.contains str '<' then
      let open_tag_start = String.index str '<' in
      let open_tag_end = String.index_from str open_tag_start '>' in
      let tag_name = 
        let tag_content = String.sub str (open_tag_start + 1) (open_tag_end - open_tag_start - 1) in
        if String.contains tag_content ' ' then
          String.sub tag_content 0 (String.index tag_content ' ')
        else tag_content
      in
      let close_tag = "</" ^ tag_name ^ ">" in
      if String.contains_from str (open_tag_end + 1) '<' then
        let close_tag_start = String.rindex str '<' in
        let close_tag_end = String.rindex str '>' in
        if String.sub str close_tag_start (close_tag_end - close_tag_start + 1) = close_tag then
          String.sub str (open_tag_end + 1) (close_tag_start - open_tag_end - 1)
        else str
      else str
    else str
  in
  aux str
