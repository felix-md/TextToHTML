%{
open Ast

%}

%token ITEM  TITLE SUBTITLE HEAVY_STAR ITALIC_STAR  LBRACKET RBRACKET LPAREN RPAREN  D_EOL EOF COLOR LBRACE RBRACE B_DOC E_DOC DEFINE BOOLEAN FOR IN RANGE  COMMA TRUE FALSE IF ELSE TRIPLE_STAR 
%token<string> WORD MACRO
%token<int> NUMBER PARAM_NUM


%on_error_reduce header


%start<document> input
%%








input: doc = body EOF {doc}


body: option(D_EOL) header= list_header  B_DOC option(D_EOL) elements = list_elements
E_DOC { 
  Utils.check_header (List.rev header);
  (* Créer une hashtable à partir de la liste *)
  let macros_table = Hashtbl.create (List.length header) in
  List.iter (fun h -> 
    match h with
    | Header (name, _) 
    | Boolean (name, _) 
    | HeaderParam (name, _, _) -> 
    if Hashtbl.mem macros_table name then
      failwith ("Duplicate macro definition: " ^ name)
    else 
      Hashtbl.add macros_table name h
  ) header;
  Document (macros_table, elements) 
}
| elements = list_elements { 
  (* Document sans macros *)
  Document (Hashtbl.create 0, elements) 
}

list_header:
| e = header option(D_EOL) {[e]}
| e = header option(D_EOL) t = list_header {e :: t}

header:
| DEFINE LBRACE macro=MACRO RBRACE LBRACE value=nonempty_list(text_element) RBRACE { Header (macro, value) }
| DEFINE LBRACE macro=MACRO RBRACE LBRACKET n=NUMBER RBRACKET LBRACE value=nonempty_list(text_element) RBRACE  { HeaderParam (macro, value, n) }
| BOOLEAN LBRACE macro=MACRO RBRACE LBRACE value=boolean RBRACE { Boolean (macro, value) }






boolean:
| TRUE {true}
| FALSE {false}



list_elements : 
| e = element option(D_EOL) {[e]}
| e = element D_EOL t=list_elements {e :: t}

element:
| t = title {Title t}
| s = subtitle {SubTitle s}
| i = item_list {BulletList i}
| p = paragraph {Paragraph p}
| loop= for_loop {
      let (m,r,body) = loop in 
      ForLoop (m, r, body)
}
| if_stmt = if_statement {
      let (cond, if_body, else_body) = if_stmt in
      IfStmt (cond, if_body, else_body)
}


if_statement: 
 IF m=MACRO LBRACE option(D_EOL) cond = list_elements RBRACE {
      (m, cond, None)
 }
| IF m=MACRO LBRACE option(D_EOL) cond = list_elements RBRACE ELSE LBRACE option(D_EOL) else_body = list_elements RBRACE {
      (m, cond, Some else_body)
 }
| IF error { 
    failwith "Invalid if statement syntax" 
}

for_loop:
| FOR m=MACRO IN r=range LBRACE option(D_EOL) body=list_elements  RBRACE {  (m, r, body) }
| FOR error { 
    failwith "Invalid for loop syntax" 
}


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
|  i = nonempty_list(item)  {i}

item:
| ITEM LBRACE i = list_elements RBRACE {ComplexItem i}
| ITEM i = nonempty_list(text_element) {SimpleItem i}


text_element:
| t =  text {t}
| c = color {c}
| hi = bold_italic_text {hi}
| h = bold_text {h}
| i = italic_text {i}
| l = link {l}

text_element_except_color:
| t = text {t}
| hi = bold_italic_text {hi}
| h = bold_text {h}
| i = italic_text {i}
| l = link {l}

text_element_except_link:
| t = text {t}
| hi = bold_italic_text {hi}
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

text_element_except_bold_italic:
| t = text {t}
| c = color {c}
| l = link {l}





text:
| w = WORD {Word w}
| m = MACRO  args=list_arg  { Macro (m, Some args) }
| m = MACRO {Macro (m, None)}
| n= PARAM_NUM {ParamNum n}
| n= NUMBER {Word (string_of_int n)}
| COMMA {Word ","}
| TRUE {Word "true"}
| FALSE {Word "false"}
| LPAREN {Word "("}
| RPAREN {Word ")"} 
| RANGE {Word "range"}





list_arg:
| args = nonempty_list(arg) {args}

arg: LBRACE w=text RBRACE {w}



color:
| COLOR LBRACE color = text RBRACE LBRACE value = nonempty_list(text_element_except_color) RBRACE { 
      Color (color, value) }

bold_text:
| HEAVY_STAR i = nonempty_list(text_element_except_bold) HEAVY_STAR {Bold i}

italic_text:
| ITALIC_STAR i = nonempty_list(text_element_except_italic) ITALIC_STAR {Italic i}

link:
| LBRACKET i = list(text_element_except_link) RBRACKET LPAREN url = WORD RPAREN {Link(i, url)}

bold_italic_text:
| TRIPLE_STAR i = nonempty_list(text_element_except_bold_italic) TRIPLE_STAR
| TRIPLE_STAR i = nonempty_list(text_element_except_bold_italic) HEAVY_STAR ITALIC_STAR
| TRIPLE_STAR i = nonempty_list(text_element_except_bold_italic) ITALIC_STAR HEAVY_STAR

 {Bold [Italic i] }






