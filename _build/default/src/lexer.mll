{ 
open Parser
exception LexError of string
}

let white   = [' ' '\t']+
let newline = '\r' | '\n' | "\r\n"
let int     = ['0'-'9']+
let ident   = ['a'-'z' 'A'-'Z' '_'] ['a'-'z' 'A'-'Z' '0'-'9' '_' '-']*
(* 日本語文字列をシングルバイト/マルチバイト両対応で許容 *)
let strchar = [^ '"' '\n']+

rule token = parse
  | white        { token lexbuf }
  | newline      { Lexing.new_line lexbuf; token lexbuf }
  (* コメント: (* ... *) 形式 *)
  | "(*"         { comment lexbuf; token lexbuf }
  (* キーワード *)
  | "TEMPO"      { TEMPO }
  | "KEY"        { KEY }
  | "SECTION"    { SECTION }
  | "CHANT"      { CHANT }
  | "VERSE"      { VERSE }
  | "END"        { END }
  | ":"          { COLON }
  (* リテラル *)
  | int as n     { INT (int_of_string n) }
  | '"' (strchar as s) '"'  { STRING s }
  | ident as id  { IDENT id }
  | eof          { EOF }
  | _ as c       { raise (LexError (Printf.sprintf "unexpected char: %c" c)) }

(* ネストしないブロックコメント *)
and comment = parse
  | "*)"   { () }
  | "(*"   { comment lexbuf; comment lexbuf }
  | newline { Lexing.new_line lexbuf; comment lexbuf }
  | eof    { raise (LexError "unterminated comment") }
  | _      { comment lexbuf }
