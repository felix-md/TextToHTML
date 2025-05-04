

(** [hamming_hashtbl macros m] Calcule la distance de Hamming entre une macro et les entrées d'une Hashtbl
  @param macros table de hachage des macros du programme
  @param m macro à analyser
  @return le header correspondant à la macro la plus proche ou None si aucune macro n'est suffisamment proche
*)
let hamming_hashtbl macros m =
  if Hashtbl.length macros = 0 then
    None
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
    
    Hashtbl.iter
      (fun name header ->
        let dist = string_distance name m in
        if dist <= !min_distance then 
        begin
          min_distance := dist;
          closest_macro := Some header
        end
      )
      macros;
    
    !closest_macro




(** [is_a_color c] checks if [c] is a valid color.
  @param c the character to check
  @return [true] if [c] is a valid color character, [false] otherwise.
*)
let is_a_color c =
   let c = String.trim c in
    let len = String.length c in
    len = 6 && String.for_all (fun x -> (x >= '0' && x <= '9') || 
                                        (x >= 'a' && x <= 'f') || 
                                        (x >= 'A' && x <= 'F')) c
                                        



