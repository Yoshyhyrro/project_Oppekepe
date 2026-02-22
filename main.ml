(* bin/main.ml — oppekepe パイプライン全段実行

   DSLテキスト
      ↓ Lexer (ocamllex)
      ↓ Menhir（構文解析）
      ↓ AST
      ↓ 意味解析（Ryo制約: 音域 + リズム整合性）
      ↓ ジェネレータ（七五調パターン → 音列）
      ↓ MIDI出力 / TOML演奏パラメータ出力

   使い方:
     ./main oppekepe.song
     ./main --smf  oppekepe.song
     ./main --toml oppekepe.song
     ./main --all  --instrument shamisen oppekepe.song
     ./main --strict oppekepe.song       # Ryo制約違反で停止
*)

open Oppekepe_lib

let usage = {|
oppekepe — おっぺけぺー節 DSL コンパイラ

  --smf                   SMFファイル出力
  --toml                  TOML演奏パラメータ出力
  --all                   SMF + TOML
  --out <base>            出力ベース名 (default: oppekepe_out)
  --device <dev>          ALSAデバイス (default: /dev/snd/midiC0D0)
  --instrument <name>     shamisen / koto / shakuhachi (default: shamisen)
  --velocity <int>        基本ベロシティ 0-127 (default: 90)
  --swing <float>         スウィング 0.0-0.5 (default: 0.0)
  --humanize <float>      タイミングゆらぎ 秒 (default: 0.02)
  --repeats <int>         セクション繰り返し数 (default: 1)
  --fade-out              最終セクションをフェードアウト
  --strict                Ryo制約エラーで停止
|}

let () =
  let smf_mode   = ref false in
  let toml_mode  = ref false in
  let all_mode   = ref false in
  let out_base   = ref "oppekepe_out" in
  let alsa_dev   = ref "/dev/snd/midiC0D0" in
  let instrument = ref "shamisen" in
  let velocity   = ref 90 in
  let swing      = ref 0.0 in
  let humanize   = ref 0.02 in
  let repeats    = ref 1 in
  let fade_out   = ref false in
  let strict     = ref false in
  let input_file = ref "" in

  Arg.parse [
    ("--smf",        Arg.Set smf_mode,           " SMF出力");
    ("--toml",       Arg.Set toml_mode,           " TOML演奏パラメータ出力");
    ("--all",        Arg.Set all_mode,            " SMF+TOML");
    ("--out",        Arg.Set_string out_base,     "<base>");
    ("--device",     Arg.Set_string alsa_dev,     "<dev>");
    ("--instrument", Arg.Set_string instrument,   "<name>");
    ("--velocity",   Arg.Set_int velocity,        "<int>");
    ("--swing",      Arg.Set_float swing,         "<float>");
    ("--humanize",   Arg.Set_float humanize,      "<float>");
    ("--repeats",    Arg.Set_int repeats,         "<int>");
    ("--fade-out",   Arg.Set fade_out,            " フェードアウト");
    ("--strict",     Arg.Set strict,              " Ryo制約エラーで停止");
  ] (fun s -> input_file := s) usage;

  if !input_file = "" then (print_string usage; exit 1);

  (* ── Step 1: Lex + Parse ── *)
  Printf.printf "[1/4] パース中: %s\n%!" !input_file;
  let ic     = open_in !input_file in
  let lexbuf = Lexing.from_channel ic in
  Lexing.set_filename lexbuf !input_file;
  let song =
    try Parser.main Lexer.token lexbuf
    with
    | Parser.Error ->
        let p = lexbuf.Lexing.lex_curr_p in
        Printf.eprintf "構文エラー %s:%d:%d\n"
          p.Lexing.pos_fname p.Lexing.pos_lnum
          (p.Lexing.pos_cnum - p.Lexing.pos_bol);
        exit 1
    | Lexer.LexError msg ->
        Printf.eprintf "字句エラー: %s\n" msg; exit 1
  in
  close_in ic;
  Printf.printf "    tempo=%d key=%s sections=%d\n%!"
    song.Ast.tempo song.Ast.key (List.length song.Ast.sections);

  (* ── Step 2: Ryo制約チェック（音域 + リズム整合性） ── *)
  Printf.printf "[2/4] Ryo制約チェック (楽器: %s)...\n%!" !instrument;
  let instr  = Semantic.instrument_of_string !instrument in
  let sem    = Semantic.check ~instrument:instr song in
  Semantic.print_result sem;
  (match sem with
   | Semantic.Errors _ when !strict ->
       Printf.eprintf "--strict: エラーのため停止\n"; exit 1
   | _ -> ());

  (* ── Step 3: 音列生成（七五調パターン） ── *)
  Printf.printf "[3/4] 音列生成中...\n%!";
  let events = Generator.generate song in
  let timed  = Generator.to_timed events in
  let nc = List.length
    (List.filter (function Generator.TNote _ -> true | _ -> false) timed) in
  Printf.printf "    %d音符を生成\n%!" nc;

  (* ── Step 4: 出力 ── *)
  Printf.printf "[4/4] 出力中...\n%!";
  let params : Toml_out.playback_params = {
    instrument     = !instrument;
    velocity       = !velocity;
    swing          = !swing;
    humanize       = !humanize;
    section_repeats = !repeats;
    fade_out       = !fade_out;
  } in
  (if !all_mode then begin
    Toml_out.write_toml ~filename:(!out_base^".toml") ~params song timed;
    Midi2.write_smf     ~filename:(!out_base^".mid")  song
  end else if !toml_mode then
    Toml_out.write_toml ~filename:(!out_base^".toml") ~params song timed
  else if !smf_mode then
    Midi2.write_smf ~filename:(!out_base^".mid") song
  else
    Midi2.write_to_alsa ~device:!alsa_dev song);

  Printf.printf "完了\n%!"
