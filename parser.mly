%{
open Ast
%}

%token ITEM  TITLE SUBTITLE HEAVY_STAR ITALIC_STAR LBRACKET RBRACKET LPAREN RPAREN  D_EOL EOF COLOR LBRACE RBRACE
%token<string> WORD


%start<document> input





%%


input: c=document EOF {c}


document:
  | c=separated_nonempty_list(D_EOL,element) { Document c }


element:
  | TITLE x = nonempty_list(text_element) { Title x }
  | SUBTITLE x = nonempty_list(text_element) { SubTitle x }
  | xs=item_list { BulletList xs }
  | words =nonempty_list(text_element) { Paragraph words }

item_list:
    | xs=nonempty_list(item) { xs }


// TODO: FIX les conflicts dans la grammaire

item:
    | ITEM LBRACE xs=separated_list(D_EOL ,element) RBRACE {ComplexItem xs}
    | ITEM xs = nonempty_list(text_element) { SimpleItem xs }


text_element:
  | w=WORD { Word w }
  | COLOR LBRACE color=WORD RBRACE LBRACE xs=nonempty_list(text) RBRACE { Color (color, xs) }
  | HEAVY_STAR xs=nonempty_list(text) HEAVY_STAR { Bold xs }
  | ITALIC_STAR xs=nonempty_list(text) ITALIC_STAR { Italic xs }
  | LBRACKET xs=list(text) RBRACKET LPAREN url=WORD RPAREN { Link(xs, url) }


text:
 | w=WORD { Word w }





