
(* The type of tokens. *)

type token = 
  | VERSE
  | TEMPO
  | STRING of (string)
  | SECTION
  | KEY
  | INT of (int)
  | IDENT of (string)
  | EOF
  | END
  | COLON
  | CHANT

(* This exception is raised by the monolithic API functions. *)

exception Error

(* The monolithic API. *)

val main: (Lexing.lexbuf -> token) -> Lexing.lexbuf -> (Ast.song)
