{
    open Parser

    let nb_line = ref 1
    let nb_col = ref 1

    let nb_D_EOL s =
        let rec aux s acc =
            match s with
            | [] -> acc
            | '\n' :: t -> aux t (acc + 1)
            | _ :: t -> aux t acc

        in
        aux (List.of_seq (String.to_seq s)) 0

    let get_nb () = !nb_line, !nb_col
}

let layout = [' ' '\t']
let word = [ ^ '*' '#' '\\' '[' ']' '(' ')' ' ' '\n''\t' '{' '}' ',']+
let macro = ['a'-'z' 'A'-'Z']+
let number = ['0'-'9']+
let separator = (layout* '\n')(layout* '\n')+





rule main = 




parse


| "\\item" { nb_col := !nb_col + 5; ITEM }
| "\\begindocument" { nb_col := !nb_col + 14; B_DOC }
| "\\enddocument" {ignore  lexbuf} 
| "\\define" { nb_col := !nb_col + 7; DEFINE }
| "\\boolean" { nb_col := !nb_col + 8; BOOLEAN }
| "\\if" { nb_col := !nb_col + 3; IF }
| "\\else" { nb_col := !nb_col + 5; ELSE }
| "true" { nb_col := !nb_col + 4; TRUE }
| "false" { nb_col := !nb_col + 5; FALSE }
| "#"number {
  let s = Lexing.lexeme lexbuf in
  let num_str = String.sub s 1 (String.length s - 1) in
  nb_col := !nb_col + String.length s;
  PARAM_NUM(int_of_string num_str)
  
}
| "##" { nb_col := !nb_col + 2; SUBTITLE }
| "#" { nb_col := !nb_col + 1; TITLE }
| "***" { nb_col := !nb_col + 3; TRIPLE_STAR }
| "**" { nb_col := !nb_col + 2; HEAVY_STAR }
| "*" { nb_col := !nb_col + 1; ITALIC_STAR }
| "[" { nb_col := !nb_col + 1; LBRACKET }
| "]" { nb_col := !nb_col + 1; RBRACKET }
| "(" { nb_col := !nb_col + 1; LPAREN }
| ")" { nb_col := !nb_col + 1; RPAREN }
| "{" { nb_col := !nb_col + 1; LBRACE }
| "}" { nb_col := !nb_col + 1; RBRACE }
| "," { nb_col := !nb_col + 1; COMMA }
| "\\color" { nb_col := !nb_col + 6; COLOR }
| "\\for" { nb_col := !nb_col + 4; FOR }
| "range" { nb_col := !nb_col + 5; RANGE }
| "in" { nb_col := !nb_col + 2; IN }
| "\\" macro { 
  let name = Lexing.lexeme lexbuf in
  let name = String.sub name 1 (String.length name - 1) in
  nb_col := !nb_col + String.length name + 1;
  MACRO(name)
}
 
| number {
  let s = Lexing.lexeme lexbuf in
  nb_col := !nb_col + String.length s;
  NUMBER(int_of_string s)
}

| word {
  let s = Lexing.lexeme lexbuf in
  nb_col := !nb_col + String.length s;
  WORD(s)
}

| separator { 
   let nb = nb_D_EOL (Lexing.lexeme lexbuf) in
    nb_line := !nb_line + nb;
    let pos = lexbuf.lex_curr_p in
    lexbuf.lex_curr_p <- { pos with pos_lnum = pos.pos_lnum + nb; pos_bol = pos.pos_cnum };
    nb_col := 1;
    
    D_EOL 
  }
| layout+ {main lexbuf}
| "\n" { 

  let pos = lexbuf.lex_curr_p in
  lexbuf.lex_curr_p <- { pos with pos_lnum = pos.pos_lnum + 1; pos_bol = pos.pos_cnum };
  nb_line := !nb_line + 1;
  nb_col := 1;
  main lexbuf 
} 
| eof { EOF }
| _ as c { failwith ("Unexpected character: " ^ String.make 1 c ^ " at line : " ^ (string_of_int !nb_line)) 





}

and ignore = 
parse 
| eof { E_DOC }
| _ {ignore lexbuf}

{


}

