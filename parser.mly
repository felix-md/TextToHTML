%{
open Ast
%}

%token ITEM  TITLE SUBTITLE HEAVY_STAR ITALIC_STAR LBRACKET RBRACKET LPAREN RPAREN EOL D_EOL EOF
%token<string> WORD

%start<document> input




%%

// TODO : Faire les grammars rules

input: c=document EOF {c}

document:
elts = separated_nonempty_list
  (D_EOL , element) { elts}

element:
| TITLE x= WORD { Title [Word x] }
| SUBTITLE x= WORD { SubTitle[Word x] }
| ITEM x= separated_nonempty_list (ITEM, list_item ) { BulletList x }

list_item:
    | x = text_element {SimpleItem [x]}

text_element:
    | x=WORD { Word x}
    | HEAVY_STAR x=WORD {Bold [Word x] }
    | ITALIC_STAR x=WORD {Italic [Word x] }
    | LBRACKET x=text_element RBRACKET LPAREN y=WORD RPAREN { Link ([x], y) }






