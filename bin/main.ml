(* bin/main.ml
   パイプライン全段:
   .song → Lexer → Parser → AST
        → Semantic (Ryo制約)
        → Generator.make_perform
        → [Effect ハンドラ]
        → Midi2.write_to_alsa / write_smf / Toml_out.write_toml
*)

open Oppekepe_lib

let usage = {|
oppekepe  .song → MIDI 2.0 / TOML

  --smf              SMF出力 (MIDI 1.0互換)
  --toml             TOML演奏パラメータ出力
  --all              SMF + TOML
  --params <file>    装飾音・音色TOMLファイル (default: data/oppekepe_ornaments.toml)
  --out <base>       出力ベース名 (default: oppekepe_out)
  --device <dev>     ALSAデバイス (default: /dev/snd/midiC0D0)
  --strict           Ryo制約エラーで停止
|}

let main () =
  let smf_mode   = ref false in
  let toml_mode  = ref false in
  let all_mode   = ref false in
  let params_f   = ref "data/oppekepe_ornaments.toml" in
  let out_base   = ref "oppekepe_out" in
  let alsa_dev   = ref "/dev/snd/midiC0D0" in
  let strict     = ref false in
  let input_file = ref "" in

  Arg.parse [
    ("--smf",    Arg.Set smf_mode,          " SMF出力");
    ("--toml",   Arg.Set toml_mode,         " TOML出力");
    ("--all",    Arg.Set all_mode,          " SMF+TOML");
    ("--params", Arg.Set_string params_f,   "<file> 装飾音TOMLファイル");
    ("--out",    Arg.Set_string out_base,   "<base> 出力ベース名");
    ("--device", Arg.Set_string alsa_dev,   "<dev>  ALSAデバイス");
    ("--strict", Arg.Set strict,            " Ryo制約エラーで停止");
  ] (fun s -> input_file := s) usage;

  if !input_file = "" then (print_string usage; exit 1);

  (* 1. パース *)
  Printf.printf "[1/4] パース: %s\n%!" !input_file;
  let ic     = open_in !input_file in
  let lexbuf = Lexing.from_channel ic in
  Lexing.set_filename lexbuf !input_file;
  let song =
    try Parser.main Lexer.token lexbuf
    with
    | Parser.Error ->
        let pos = lexbuf.Lexing.lex_curr_p in
        Printf.eprintf "構文エラー %s:%d:%d\n"
          pos.Lexing.pos_fname pos.Lexing.pos_lnum
          (pos.Lexing.pos_cnum - pos.Lexing.pos_bol); exit 1
    | Lexer.LexError msg ->
        Printf.eprintf "字句エラー: %s\n" msg; exit 1
  in
  close_in ic;
  Printf.printf "    tempo=%d key=%s sections=%d\n%!"
    song.Ast.tempo song.Ast.key (List.length song.Ast.sections);

  (* 1.5. 半環収束チェック *)
  Printf.printf "[1.5/4] 半環収束チェック...\n%!";
  let s_res = Semiring.check_convergence song in
  Effects.emit_semiring_result s_res;
  (match s_res with
   | Semiring.Saturated _ when !strict ->
       failwith "--strict: semiring convergence check failed"
   | _ -> ());

  (* 2. Ryo制約チェック *)
  Printf.printf "[2/4] Ryo制約チェック...\n%!";
  let sem = Semantic.check song in
  Effects.emit_semantic_result sem;
  (match sem with
     | Semantic.Errors _ when !strict ->
       failwith "--strict: semantic check failed"
   | _ -> ());

  (* 3. TOMLパラメータ読み込み *)
  Printf.printf "[3/4] TOMLパラメータ: %s\n%!" !params_f;
  let params =
    if Sys.file_exists !params_f
    then Toml_params.parse_file !params_f
    else (Printf.printf "    見つかりません。デフォルト値を使用\n%!";
          Toml_params.default_params)
  in
  Printf.printf "    ornaments=%d timbres=%d chants=%d\n%!"
    (List.length params.Toml_params.ornaments)
    (List.length params.Toml_params.timbres)
    (List.length params.Toml_params.chants);

  (* 4. 出力 *)
  Printf.printf "[4/4] 出力...\n%!";
  let perform = Generator.make_perform song params in
  let playback : Toml_out.playback_params = {
    instrument = params.Toml_params.instrument;
    velocity = params.Toml_params.velocity;
    swing = params.Toml_params.swing;
    humanize = params.Toml_params.humanize;
    section_repeats = 1;
    fade_out = false;
  } in

  if !all_mode then begin
    Midi2.write_smf ~filename:(!out_base ^ ".mid") perform;
    Toml_out.write_toml ~filename:(!out_base ^ ".toml") ~params:playback song []
  end else if !smf_mode then
    Midi2.write_smf ~filename:(!out_base ^ ".mid") perform
  else if !toml_mode then
    Toml_out.write_toml ~filename:(!out_base ^ ".toml") ~params:playback song []
  else
    Midi2.write_to_alsa ~device:!alsa_dev perform;

  Printf.printf "完了\n%!"

let () = Effects.run main
