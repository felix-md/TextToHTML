{
    open Parser
}
let layout = [' ' '\t']
let word = [ ^ '*' '#' '\\' '[' ']' '(' ')' ' ' '\n''\t' '{' '}']+
let words = (word + layout)+

let separator = (layout* '\n')(layout* '\n')+
(* des espaces et des tabulation, puis un \n, puis au moins un \n entrecoupé d'espaces ou de tabulation *)


rule main = parse


| "\\item" { ITEM }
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
| "\\color" {COLOR}

| word {WORD(Lexing.lexeme lexbuf) }    

(* | "\n\n" { D_EOL } *)
| separator { D_EOL }
| layout+ {main  lexbuf}
| "\n" { main lexbuf } 
| eof { EOF }
| _ as c { failwith ("Unexpected character: " ^ String.make 1 c) }

{
}