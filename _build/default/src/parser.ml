
module MenhirBasics = struct
  
  exception Error
  
  let _eRR =
    fun _s ->
      raise Error
  
  type token = 
    | VERSE
    | TEMPO
    | STRING of 
# 8 "src/parser.mly"
       (string)
# 17 "src/parser.ml"
  
    | SECTION
    | KEY
    | INT of 
# 7 "src/parser.mly"
       (int)
# 24 "src/parser.ml"
  
    | IDENT of 
# 9 "src/parser.mly"
       (string)
# 29 "src/parser.ml"
  
    | EOF
    | END
    | COLON
    | CHANT
  
end

include MenhirBasics

# 1 "src/parser.mly"
  
open Ast

# 44 "src/parser.ml"

type ('s, 'r) _menhir_state = 
  | MenhirState06 : ('s _menhir_cell0_header, _menhir_box_main) _menhir_state
    (** State 06.
        Stack shape : header.
        Start symbol: main. *)

  | MenhirState08 : (('s, _menhir_box_main) _menhir_cell1_SECTION, _menhir_box_main) _menhir_state
    (** State 08.
        Stack shape : SECTION.
        Start symbol: main. *)

  | MenhirState15 : (('s, _menhir_box_main) _menhir_cell1_phrase, _menhir_box_main) _menhir_state
    (** State 15.
        Stack shape : phrase.
        Start symbol: main. *)

  | MenhirState19 : (('s, _menhir_box_main) _menhir_cell1_section, _menhir_box_main) _menhir_state
    (** State 19.
        Stack shape : section.
        Start symbol: main. *)


and 's _menhir_cell0_header = 
  | MenhirCell0_header of 's * (Ast.header)

and ('s, 'r) _menhir_cell1_phrase = 
  | MenhirCell1_phrase of 's * ('s, 'r) _menhir_state * (Ast.phrase)

and ('s, 'r) _menhir_cell1_section = 
  | MenhirCell1_section of 's * ('s, 'r) _menhir_state * (Ast.section)

and ('s, 'r) _menhir_cell1_SECTION = 
  | MenhirCell1_SECTION of 's * ('s, 'r) _menhir_state

and _menhir_box_main = 
  | MenhirBox_main of (Ast.song) [@@unboxed]

let _menhir_action_01 =
  fun k t ->
    (
# 26 "src/parser.mly"
      ( { tempo = t; key = k } )
# 88 "src/parser.ml"
     : (Ast.header))

let _menhir_action_02 =
  fun h ss ->
    (
# 19 "src/parser.mly"
            ( let (h : Ast.header) = h in
                { tempo    = h.tempo;
          key      = h.key;
          sections = ss } )
# 99 "src/parser.ml"
     : (Ast.song))

let _menhir_action_03 =
  fun id ->
    (
# 46 "src/parser.mly"
      ( Chant id )
# 107 "src/parser.ml"
     : (Ast.phrase))

let _menhir_action_04 =
  fun s ->
    (
# 48 "src/parser.mly"
      ( Verse s )
# 115 "src/parser.ml"
     : (Ast.phrase))

let _menhir_action_05 =
  fun () ->
    (
# 50 "src/parser.mly"
      ( End )
# 123 "src/parser.ml"
     : (Ast.phrase))

let _menhir_action_06 =
  fun p ->
    (
# 40 "src/parser.mly"
      ( [p] )
# 131 "src/parser.ml"
     : (Ast.section))

let _menhir_action_07 =
  fun p rest ->
    (
# 42 "src/parser.mly"
      ( p :: rest )
# 139 "src/parser.ml"
     : (Ast.section))

let _menhir_action_08 =
  fun ps ->
    (
# 36 "src/parser.mly"
      ( ps )
# 147 "src/parser.ml"
     : (Ast.section))

let _menhir_action_09 =
  fun s ->
    (
# 30 "src/parser.mly"
      ( [s] )
# 155 "src/parser.ml"
     : (Ast.section list))

let _menhir_action_10 =
  fun rest s ->
    (
# 32 "src/parser.mly"
      ( s :: rest )
# 163 "src/parser.ml"
     : (Ast.section list))

let _menhir_print_token : token -> string =
  fun _tok ->
    match _tok with
    | VERSE ->
        "VERSE"
    | TEMPO ->
        "TEMPO"
    | STRING _ ->
        "STRING"
    | SECTION ->
        "SECTION"
    | KEY ->
        "KEY"
    | INT _ ->
        "INT"
    | IDENT _ ->
        "IDENT"
    | EOF ->
        "EOF"
    | END ->
        "END"
    | COLON ->
        "COLON"
    | CHANT ->
        "CHANT"

let _menhir_fail : unit -> 'a =
  fun () ->
    Printf.eprintf "Internal failure -- please contact the parser generator's developers.\n%!";
    assert false

include struct
  
  [@@@ocaml.warning "-4-37"]
  
  let _menhir_run_17 : type  ttv_stack. ttv_stack _menhir_cell0_header -> _ -> _menhir_box_main =
    fun _menhir_stack _v ->
      let MenhirCell0_header (_menhir_stack, h) = _menhir_stack in
      let ss = _v in
      let _v = _menhir_action_02 h ss in
      MenhirBox_main _v
  
  let rec _menhir_goto_sections : type  ttv_stack. ttv_stack -> _ -> (ttv_stack, _menhir_box_main) _menhir_state -> _menhir_box_main =
    fun _menhir_stack _v _menhir_s ->
      match _menhir_s with
      | MenhirState06 ->
          _menhir_run_17 _menhir_stack _v
      | MenhirState19 ->
          _menhir_run_20 _menhir_stack _v
      | _ ->
          _menhir_fail ()
  
  and _menhir_run_20 : type  ttv_stack. (ttv_stack, _menhir_box_main) _menhir_cell1_section -> _ -> _menhir_box_main =
    fun _menhir_stack _v ->
      let MenhirCell1_section (_menhir_stack, _menhir_s, s) = _menhir_stack in
      let rest = _v in
      let _v = _menhir_action_10 rest s in
      _menhir_goto_sections _menhir_stack _v _menhir_s
  
  let rec _menhir_run_07 : type  ttv_stack. ttv_stack -> _ -> _ -> (ttv_stack, _menhir_box_main) _menhir_state -> _menhir_box_main =
    fun _menhir_stack _menhir_lexbuf _menhir_lexer _menhir_s ->
      let _menhir_stack = MenhirCell1_SECTION (_menhir_stack, _menhir_s) in
      let _tok = _menhir_lexer _menhir_lexbuf in
      match (_tok : MenhirBasics.token) with
      | COLON ->
          let _menhir_s = MenhirState08 in
          let _tok = _menhir_lexer _menhir_lexbuf in
          (match (_tok : MenhirBasics.token) with
          | VERSE ->
              _menhir_run_09 _menhir_stack _menhir_lexbuf _menhir_lexer _menhir_s
          | END ->
              _menhir_run_11 _menhir_stack _menhir_lexbuf _menhir_lexer _menhir_s
          | CHANT ->
              _menhir_run_12 _menhir_stack _menhir_lexbuf _menhir_lexer _menhir_s
          | _ ->
              _eRR ())
      | _ ->
          _eRR ()
  
  and _menhir_run_09 : type  ttv_stack. ttv_stack -> _ -> _ -> (ttv_stack, _menhir_box_main) _menhir_state -> _menhir_box_main =
    fun _menhir_stack _menhir_lexbuf _menhir_lexer _menhir_s ->
      let _tok = _menhir_lexer _menhir_lexbuf in
      match (_tok : MenhirBasics.token) with
      | STRING _v ->
          let _tok = _menhir_lexer _menhir_lexbuf in
          let s = _v in
          let _v = _menhir_action_04 s in
          _menhir_goto_phrase _menhir_stack _menhir_lexbuf _menhir_lexer _v _menhir_s _tok
      | _ ->
          _eRR ()
  
  and _menhir_goto_phrase : type  ttv_stack. ttv_stack -> _ -> _ -> _ -> (ttv_stack, _menhir_box_main) _menhir_state -> _ -> _menhir_box_main =
    fun _menhir_stack _menhir_lexbuf _menhir_lexer _v _menhir_s _tok ->
      match (_tok : MenhirBasics.token) with
      | VERSE ->
          let _menhir_stack = MenhirCell1_phrase (_menhir_stack, _menhir_s, _v) in
          _menhir_run_09 _menhir_stack _menhir_lexbuf _menhir_lexer MenhirState15
      | END ->
          let _menhir_stack = MenhirCell1_phrase (_menhir_stack, _menhir_s, _v) in
          _menhir_run_11 _menhir_stack _menhir_lexbuf _menhir_lexer MenhirState15
      | CHANT ->
          let _menhir_stack = MenhirCell1_phrase (_menhir_stack, _menhir_s, _v) in
          _menhir_run_12 _menhir_stack _menhir_lexbuf _menhir_lexer MenhirState15
      | EOF | SECTION ->
          let p = _v in
          let _v = _menhir_action_06 p in
          _menhir_goto_phrases _menhir_stack _menhir_lexbuf _menhir_lexer _v _menhir_s _tok
      | _ ->
          _eRR ()
  
  and _menhir_run_11 : type  ttv_stack. ttv_stack -> _ -> _ -> (ttv_stack, _menhir_box_main) _menhir_state -> _menhir_box_main =
    fun _menhir_stack _menhir_lexbuf _menhir_lexer _menhir_s ->
      let _tok = _menhir_lexer _menhir_lexbuf in
      let _v = _menhir_action_05 () in
      _menhir_goto_phrase _menhir_stack _menhir_lexbuf _menhir_lexer _v _menhir_s _tok
  
  and _menhir_run_12 : type  ttv_stack. ttv_stack -> _ -> _ -> (ttv_stack, _menhir_box_main) _menhir_state -> _menhir_box_main =
    fun _menhir_stack _menhir_lexbuf _menhir_lexer _menhir_s ->
      let _tok = _menhir_lexer _menhir_lexbuf in
      match (_tok : MenhirBasics.token) with
      | IDENT _v ->
          let _tok = _menhir_lexer _menhir_lexbuf in
          let id = _v in
          let _v = _menhir_action_03 id in
          _menhir_goto_phrase _menhir_stack _menhir_lexbuf _menhir_lexer _v _menhir_s _tok
      | _ ->
          _eRR ()
  
  and _menhir_goto_phrases : type  ttv_stack. ttv_stack -> _ -> _ -> _ -> (ttv_stack, _menhir_box_main) _menhir_state -> _ -> _menhir_box_main =
    fun _menhir_stack _menhir_lexbuf _menhir_lexer _v _menhir_s _tok ->
      match _menhir_s with
      | MenhirState08 ->
          _menhir_run_14 _menhir_stack _menhir_lexbuf _menhir_lexer _v _tok
      | MenhirState15 ->
          _menhir_run_16 _menhir_stack _menhir_lexbuf _menhir_lexer _v _tok
      | _ ->
          _menhir_fail ()
  
  and _menhir_run_14 : type  ttv_stack. (ttv_stack, _menhir_box_main) _menhir_cell1_SECTION -> _ -> _ -> _ -> _ -> _menhir_box_main =
    fun _menhir_stack _menhir_lexbuf _menhir_lexer _v _tok ->
      let MenhirCell1_SECTION (_menhir_stack, _menhir_s) = _menhir_stack in
      let ps = _v in
      let _v = _menhir_action_08 ps in
      match (_tok : MenhirBasics.token) with
      | SECTION ->
          let _menhir_stack = MenhirCell1_section (_menhir_stack, _menhir_s, _v) in
          _menhir_run_07 _menhir_stack _menhir_lexbuf _menhir_lexer MenhirState19
      | EOF ->
          let s = _v in
          let _v = _menhir_action_09 s in
          _menhir_goto_sections _menhir_stack _v _menhir_s
      | _ ->
          _menhir_fail ()
  
  and _menhir_run_16 : type  ttv_stack. (ttv_stack, _menhir_box_main) _menhir_cell1_phrase -> _ -> _ -> _ -> _ -> _menhir_box_main =
    fun _menhir_stack _menhir_lexbuf _menhir_lexer _v _tok ->
      let MenhirCell1_phrase (_menhir_stack, _menhir_s, p) = _menhir_stack in
      let rest = _v in
      let _v = _menhir_action_07 p rest in
      _menhir_goto_phrases _menhir_stack _menhir_lexbuf _menhir_lexer _v _menhir_s _tok
  
  let _menhir_run_00 : type  ttv_stack. ttv_stack -> _ -> _ -> _menhir_box_main =
    fun _menhir_stack _menhir_lexbuf _menhir_lexer ->
      let _tok = _menhir_lexer _menhir_lexbuf in
      match (_tok : MenhirBasics.token) with
      | TEMPO ->
          let _tok = _menhir_lexer _menhir_lexbuf in
          (match (_tok : MenhirBasics.token) with
          | INT _v ->
              let _tok = _menhir_lexer _menhir_lexbuf in
              (match (_tok : MenhirBasics.token) with
              | KEY ->
                  let _tok = _menhir_lexer _menhir_lexbuf in
                  (match (_tok : MenhirBasics.token) with
                  | IDENT _v_0 ->
                      let _tok = _menhir_lexer _menhir_lexbuf in
                      let (k, t) = (_v_0, _v) in
                      let _v = _menhir_action_01 k t in
                      let _menhir_stack = MenhirCell0_header (_menhir_stack, _v) in
                      (match (_tok : MenhirBasics.token) with
                      | SECTION ->
                          _menhir_run_07 _menhir_stack _menhir_lexbuf _menhir_lexer MenhirState06
                      | _ ->
                          _eRR ())
                  | _ ->
                      _eRR ())
              | _ ->
                  _eRR ())
          | _ ->
              _eRR ())
      | _ ->
          _eRR ()
  
end

let main =
  fun _menhir_lexer _menhir_lexbuf ->
    let _menhir_stack = () in
    let MenhirBox_main v = _menhir_run_00 _menhir_stack _menhir_lexbuf _menhir_lexer in
    v
