%{
open Ast
%}

%token ITEM  TITLE SUBTITLE HEAVY_STAR ITALIC_STAR  LBRACKET RBRACKET LPAREN RPAREN  D_EOL EOF COLOR LBRACE RBRACE B_DOC E_DOC DEFINE FOR IN RANGE  COMMA
%token<string> WORD MACRO
%token<int> NUMBER

%left D_EOL



%start<document> input
%%




//TODO : macro peuvent aussi être des nombres




//? Version Propre :

input: doc = body EOF {doc}

body: header= list_header B_DOC option(D_EOL) elements = list_elements
E_DOC { Document (header, elements) }
| elements = list_elements { Document ([], elements) }


list_header : headers = list(header) {headers}

header:
| DEFINE LBRACE macro=MACRO RBRACE LBRACE value=nonempty_list(text_element) RBRACE { Header (macro, value) }


// list_elements: elements = separated_nonempty_list(D_EOL, element) {elements}
list_elements:
  | e = element { [e] }  // Un seul élément (sans D_EOL à la fin)
  | e = element D_EOL rest = list_elements_after_deol { e :: rest }  // Élément avec D_EOL

// Règle auxiliaire pour gérer ce qui vient après un D_EOL
list_elements_after_deol:
  | { [] }  // IMPORTANT: peut être vide (D_EOL sans élément qui suit - fin de liste)
  | e = element { [e] }  // Un élément simple
  | e = element D_EOL rest = list_elements_after_deol { e :: rest }



element:
| t = title {Title t}
| s = subtitle {SubTitle s}
| i = item_list {BulletList i}
| p = paragraph {Paragraph p}
| loop= for_loop {
      let (m,r,body) = loop in 
      ForLoop (m, r, body)
}


for_loop:
| FOR m=MACRO IN r=range LBRACE option(D_EOL) body=list_elements option(D_EOL) RBRACE {  (m, r, body) }


range:
| RANGE LPAREN n_start=NUMBER COMMA n_end=NUMBER RPAREN { Range (n_start, n_end) }
| LBRACE elts= separated_nonempty_list(COMMA, text_element) RBRACE { Data elts }

title:
| TITLE t = nonempty_list(text_element) {t}

subtitle:
| SUBTITLE t = nonempty_list(text_element) {t}
paragraph:
| p = nonempty_list(text_element) {p}

item_list:
| option(D_EOL) i = nonempty_list(item) option(D_EOL) {i}

item:
| ITEM LBRACE i = separated_nonempty_list(D_EOL, element) RBRACE {ComplexItem i}
| ITEM i = nonempty_list(text_element) {SimpleItem i}


text_element:
| t =  text {t}
| c = color {c}
| h = bold_text {h}
| i = italic_text {i}
| l = link {l}

text_element_except_color:
| t = text {t}
| h = bold_text {h}
| i = italic_text {i}
| l = link {l}

text_element_except_link:
| t = text {t}
| h = bold_text {h}
| i = italic_text {i}
| c = color {c}

text_element_except_bold:
| t = text {t}
| c = color {c}
| i = italic_text {i}
| l = link {l}

text_element_except_italic:
| t = text {t}
| c = color {c}
| h = bold_text {h}
| l = link {l}



text:
| w = WORD {Word w}
| m = MACRO {Macro m}
| COMMA {Word ","}

color:
| COLOR LBRACE color = text RBRACE LBRACE value = nonempty_list(text_element_except_color) RBRACE { let color_string = match color with Word s | Macro s -> s | _ -> failwith "Invalid color name type" in
      Color (color_string, value) }

bold_text:
| HEAVY_STAR i = nonempty_list(text_element_except_bold) HEAVY_STAR {Bold i}

italic_text:
| ITALIC_STAR i = nonempty_list(text_element_except_italic) ITALIC_STAR {Italic i}

link:
| LBRACKET i = list(text_element_except_link) RBRACKET LPAREN url = WORD RPAREN {Link(i, url)}






