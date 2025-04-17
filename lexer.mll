{
    open Parser
}

let word = [ ^ '*' '#' '\\' '[' ']' '(' ')' ' ' '\n''\t']+

let layout = [' ' '\t']
rule main = parse


(*? : les espaces semblent bien géré *)

| "\\item" { ITEM }
| "##" {SUBTITLE}
| "#" {TITLE}
|"**" {HEAVY_STAR}
| "*" {ITALIC_STAR}
| "[" {LBRACKET}
| "]" {RBRACKET}
| "(" {LPAREN}
| ")" {RPAREN}
| word { WORD (Lexing.lexeme lexbuf) }
| layout {main  lexbuf}
| "\n\n" { D_EOL }
| "\n" { EOL }
| eof { EOF }
| _ as c { failwith ("Unexpected character: " ^ String.make 1 c) }

{
}
