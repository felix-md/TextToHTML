{
    open Parser

    let nb_line = ref 1

    let nb_D_EOL s =
        let rec aux s acc =
            match s with
            | [] -> acc
            | '\n' :: t -> aux t (acc + 1)
            | _ :: t -> aux t acc

        in
        aux (List.of_seq (String.to_seq s)) 0

    let get_nb () = !nb_line
}

let layout = [' ' '\t']
let word = [ ^ '*' '#' '\\' '[' ']' '(' ')' ' ' '\n''\t' '{' '}' ',']+
let macro = ['a'-'z' 'A'-'Z']+
let number = ['0'-'9']+
let separator = (layout* '\n')(layout* '\n')+





rule main = 




parse


| "\\item" { ITEM }
| "\\begindocument" {B_DOC}
| "\\enddocument" {E_DOC}
| "\\define" {DEFINE}
| "\\boolean" {BOOLEAN}
| "\\if" {IF}
| "\\else" {ELSE}
| "true" {TRUE}
| "false" {FALSE}
| "#"number {
  let s = Lexing.lexeme lexbuf in
  let num_str = String.sub s 1 (String.length s - 1) in
  PARAM_NUM(int_of_string num_str)
}
| "##" {SUBTITLE}
| "#" {TITLE}
| "**" {HEAVY_STAR}
| "*" {ITALIC_STAR}
| "[" {LBRACKET}
| "]" {RBRACKET}
| "(" {LPAREN}
| ")" {RPAREN}
| "{" {LBRACE}
| "}" {RBRACE}
| "," {COMMA}
| "\\color" {COLOR}
| "\\for" {FOR}
| "range" {RANGE}
| "in" {IN}
| "\\" macro { MACRO (Lexing.lexeme lexbuf) }
| number {NUMBER(int_of_string (Lexing.lexeme lexbuf))}
| word {WORD(Lexing.lexeme lexbuf) }    
| separator { 
    nb_line := !nb_line + nb_D_EOL (Lexing.lexeme lexbuf);
    D_EOL 
  }
| layout+ {main lexbuf}
| "\n" { nb_line := !nb_line + 1; main lexbuf } 
| eof { EOF }
| _ as c { failwith ("Unexpected character: " ^ String.make 1 c ^ " at line : " ^ (string_of_int !nb_line)) }

{


}

