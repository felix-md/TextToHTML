{
    open Parser
}
let layout = [' ' '\t']
let word = [ ^ '*' '#' '\\' '[' ']' '(' ')' ' ' '\n''\t']+
let words = (word + layout)+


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

| word {WORD(Lexing.lexeme lexbuf) }    
| layout+ {main  lexbuf}
| "\n\n" { D_EOL }
| "\n" { main lexbuf } 
| eof { EOF }
| _ as c { failwith ("Unexpected character: " ^ String.make 1 c) }

{
}
