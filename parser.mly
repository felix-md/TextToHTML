%{
open Ast
%}

%token ITEM  TITLE SUBTITLE HEAVY_STAR ITALIC_STAR  LBRACKET RBRACKET LPAREN RPAREN  D_EOL EOF COLOR LBRACE RBRACE B_DOC E_DOC DEFINE 
%token<string> WORD MACRO


%start<document> input
%%


// input: c=document EOF {c}


//! Attention, gérer le cas ou il y  a des choses après le E_DOC


//TODO : gérer les conflicts

//? Conflit  1 :shift/reduce sur le D_EOL dans le document
// document:
//   | h=list(header) list(D_EOL) B_DOC list(D_EOL) c=separated_nonempty_list(D_EOL,element) option(D_EOL) E_DOC { Document (h, c) }



// header:
//   | DEFINE LBRACE m=MACRO RBRACE LBRACE xs=nonempty_list(element) RBRACE { Header (m, xs) }


// element:
//   | TITLE x = nonempty_list(text_element) { Title x }
//   | SUBTITLE x = nonempty_list(text_element) { SubTitle x }
//   | xs=item_list { BulletList xs }
//   | words =nonempty_list(text_element) { Paragraph words }

// item_list:
//     | xs=nonempty_list(item) { xs }


// item:
//     | ITEM LBRACE xs=separated_list(D_EOL ,element) RBRACE {ComplexItem xs}
//     | ITEM xs = nonempty_list(text_element) { SimpleItem xs }


// // TODO: Gérer les cas ou *** text *** est dans le fichier, car le lexer sort un HEAVY ITALIC ... HEAVY ITALIC (Lexer ?)
// text_element:
//   | t = text { t }
//   | COLOR  LBRACE color=text RBRACE LBRACE xs=nonempty_list(text_except_color) RBRACE { let color_string = match color with Word s | Macro s -> s | _ -> failwith "Invalid color name type" in
//       Color (color_string, xs) }
//   | HEAVY_STAR xs=nonempty_list(text_except_heavy_star) HEAVY_STAR { Bold xs }
//   | ITALIC_STAR xs=nonempty_list(text_except_italic_star) ITALIC_STAR { Italic xs }
//   | LBRACKET xs=list(text_except_link) RBRACKET LPAREN url=WORD RPAREN { Link(xs, url)}
 


// text_except_color:
//   | t = text { t }
//   | HEAVY_STAR xs=nonempty_list(text_except_heavy_star) HEAVY_STAR { Bold xs }
//   | ITALIC_STAR xs=nonempty_list(text_except_italic_star) ITALIC_STAR { Italic xs }
//   | LBRACKET xs=list(text) RBRACKET LPAREN url=WORD RPAREN { Link(xs, url)}



// text_except_link:
//   | t = text { t }
//   | HEAVY_STAR xs=nonempty_list(text_except_heavy_star) HEAVY_STAR { Bold xs }
//   | ITALIC_STAR xs=nonempty_list(text_except_italic_star) ITALIC_STAR { Italic xs }
//   | COLOR LBRACE color=text RBRACE LBRACE xs=nonempty_list(text_except_color) RBRACE {  let color_string = match color with Word s | Macro s -> s | _ -> failwith "Invalid color name type" in
//       Color (color_string, xs) }


// text_except_heavy_star:
//   |  t = text { t }
//   | COLOR LBRACE color=text RBRACE LBRACE xs=nonempty_list(text_except_color) RBRACE { let color_string = match color with Word s | Macro s -> s | _ -> failwith "Invalid color name type" in
//       Color (color_string, xs)}
//   | ITALIC_STAR xs=nonempty_list(text_except_italic_star) ITALIC_STAR { Italic xs }
//   | LBRACKET xs=list(text) RBRACKET LPAREN url=WORD RPAREN { Link(xs, url) }


// text_except_italic_star:
//   | t = text { t }
//   | COLOR LBRACE color=text RBRACE LBRACE xs=nonempty_list(text_except_color) RBRACE {  let color_string = match color with Word s | Macro s -> s | _ -> failwith "Invalid color name type" in
//       Color (color_string, xs) }
//   | HEAVY_STAR xs=nonempty_list(text_except_heavy_star) HEAVY_STAR { Bold xs }
//   | LBRACKET xs=list(text) RBRACKET LPAREN url=WORD RPAREN { Link(xs, url) }


// text:
//  | w=WORD { Word w }
//  | m=MACRO {Macro m}


//? Version Propre :

input: doc = body EOF {doc}

body: header= list_header B_DOC elements = list_elements E_DOC { Document (header, elements) }

list_header : headers = list(header) {headers}

header:
| DEFINE LBRACE macro=MACRO RBRACE LBRACE value=nonempty_list(text_element) RBRACE { Header (macro, value) }


list_elements: elements = separated_nonempty_list(D_EOL, element) {elements}

element:
| t = title {Title t}
| s = subtitle {SubTitle s}
| i = item_list {BulletList i}
| p = paragraph {Paragraph p}


title:
| TITLE t = nonempty_list(text_element) {t}

subtitle:
| SUBTITLE t = nonempty_list(text_element) {t}
paragraph:
| p = nonempty_list(text_element) {p}

item_list:
| i = list(item) {i}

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

color:
| COLOR LBRACE color = text RBRACE LBRACE value = nonempty_list(text_element_except_color) RBRACE { let color_string = match color with Word s | Macro s -> s | _ -> failwith "Invalid color name type" in
      Color (color_string, value) }

bold_text:
| HEAVY_STAR i = nonempty_list(text_element_except_bold) HEAVY_STAR {Bold i}

italic_text:
| ITALIC_STAR i = nonempty_list(text_element_except_italic) ITALIC_STAR {Italic i}

link:
| LBRACKET i = list(text_element_except_link) RBRACKET LPAREN url = WORD RPAREN {Link(i, url)}






