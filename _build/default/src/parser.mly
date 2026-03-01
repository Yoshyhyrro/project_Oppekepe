%{
open Ast
%}

%token TEMPO KEY SECTION COLON
%token CHANT VERSE END
%token <int>    INT
%token <string> STRING
%token <string> IDENT
%token EOF

%start <Ast.song> main
%type <Ast.header> header

%%

main:
  | h = header; ss = sections; EOF
            { let (h : Ast.header) = h in
                { tempo    = h.tempo;
          key      = h.key;
          sections = ss } }

header:
  | TEMPO; t = INT; KEY; k = IDENT
      { { tempo = t; key = k } }

sections:
  | s = section
      { [s] }
  | s = section; rest = sections
      { s :: rest }

section:
  | SECTION; COLON; ps = phrases
      { ps }

phrases:
  | p = phrase
      { [p] }
  | p = phrase; rest = phrases
      { p :: rest }

phrase:
  | CHANT; id = IDENT
      { Chant id }
  | VERSE; s = STRING
      { Verse s }
  | END
      { End }
