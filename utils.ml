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
  
  let closest_macro = ref None in
  let min_distance = ref (String.length m / 3) in
  List.iter
    (fun header ->
    match header with
    | Ast.Header (name, _) ->
      let dist = string_distance name m in
      if dist < !min_distance then begin
        min_distance := dist;
        closest_macro := Some header
      end)
    (List.tl macros);
  
  !closest_macro

(**Supprime les balises HTML (tags) d'une chaîne de caractères.
 *
 * @param str La chaîne de caractères contenant potentiellement des balises
 * @return La chaîne de caractères sans les balises
 *)
let remove_tags str =
  (* remove html tags *)
  let rec aux str acc =
  match str with
  | "" -> acc
  | _ ->
    if String.contains str '<' then
      let i = String.index str '<' in
      let j = String.index str '>' in
      let before = String.sub str 0 i in
      let after = String.sub str (j + 1) (String.length str - j - 1) in
      aux after (acc ^ before)
    else acc ^ str
  in
  aux str ""
