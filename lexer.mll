{
    open Parser
}
let layout = [' ' '\t']
let word = [ ^ '*' '#' '\\' '[' ']' '(' ')' ' ' '\n''\t' '{' '}']+
let words = (word + layout)+

let macro = ['a'-'z' 'A'-'Z']+

let separator = (layout* '\n')(layout* '\n')+
(* des espaces et des tabulation, puis un \n, puis au moins un \n entrecoupé d'espaces ou de tabulation *)


rule main = parse


| "\\item" { ITEM }
| "\\begindocument" {B_DOC}
| "\\enddocument" {E_DOC}
| "\\define" {DEFINE}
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
| "\\" macro { MACRO (Lexing.lexeme lexbuf) }
| word {WORD(Lexing.lexeme lexbuf) }    
| separator { D_EOL }
| layout+ {main lexbuf}
| "\n" { main lexbuf } 
| eof { EOF }
| _ as c { failwith ("Unexpected character: " ^ String.make 1 c) }

{
}

