open Ast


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
                                        




let rec check_header header =
  (* Check si les macros utilisé dans les macros sont défini avant *)
  let rec check_value value  =
    match value with
    | [] -> []
    | (Macro (name, _)) :: t-> name :: check_value t
    | (Word _) :: t -> check_value t
    | (Italic elts) :: t 
    | (Bold elts) :: t 
    | (Link (elts, _)) :: t -> check_value elts @ check_value t
    | (Color (color_elts, elts)) :: t -> 
      check_value [color_elts] @ check_value elts @ check_value t
    | (ParamNum _) :: t -> check_value t
  in
  match header with
  | [] -> ()
  | Boolean (_,_) :: t -> check_header t
  | Header (_, value) :: t
  | HeaderParam (_, value, _) :: t -> 
    begin
    let check = check_value value in
      let all_defined = List.for_all (fun macro_name ->
        List.exists (function
          | Header (name, _) -> name = macro_name
          | HeaderParam (name, _, _) -> name = macro_name
          | Boolean (name, _) -> name = macro_name
        ) t
      ) check in
      if not all_defined then
        let undefined_macro = List.find (fun macro_name ->
          not (List.exists (function
            | Header (name, _) -> name = macro_name
            | HeaderParam (name, _, _) -> name = macro_name
            | Boolean (name, _) -> name = macro_name
          ) t)
        ) check in
        failwith (Printf.sprintf "Error: macro %s used before being defined" undefined_macro);
     
    end;
    check_header t
       
    

      


