(* lib/toml_out.ml
   TOML出力 — 演奏パラメータ設定ファイル
*)

open Ast
open Generator

let esc s =
  let b = Buffer.create (String.length s + 4) in
  String.iter (fun c -> match c with
    | '"'  -> Buffer.add_string b "\""
    | '\\' -> Buffer.add_string b "\\\\"
    | c    -> Buffer.add_char b c) s;
  Buffer.contents b

type playback_params = {
  instrument  : string;
  velocity    : int;
  swing       : float;
  humanize    : float;
  section_repeats : int;
  fade_out    : bool;
}

let default_params = {
  instrument     = "shamisen";
  velocity       = 90;
  swing          = 0.0;
  humanize       = 0.02;
  section_repeats = 1;
  fade_out       = false;
}

let range_of_instrument = function
  | "shamisen" | "三味線" -> (50, 86)
  | "koto"     | "箏"     -> (50, 98)
  | "shakuhachi"| "尺八"  -> (62, 86)
  | _                     -> (48, 96)

let song_to_toml (song : song) (timed : timed_event list)
                 (p : playback_params) : string =
  let buf = Buffer.create 2048 in
  let add  = Buffer.add_string buf in
  let addf fmt = Printf.bprintf buf fmt in

  add  "[playback]\n";
  addf "tempo      = %d\n"   song.tempo;
  addf "key        = \"%s\"\n" (esc song.key);
  addf "instrument = \"%s\"\n" (esc p.instrument);
  addf "velocity   = %d\n"   p.velocity;
  addf "swing      = %.3f\n" p.swing;
  addf "humanize   = %.3f\n" p.humanize;
  add  "\n";

  let (lo, hi) = range_of_instrument p.instrument in
  add  "[range]\n";
  addf "midi_lo = %d   # %s\n" lo (
    let names = [|"C";"C#";"D";"D#";"E";"F";"F#";"G";"G#";"A";"Bb";"B"|] in
    Printf.sprintf "%s%d" names.(lo mod 12) (lo/12-1));
  addf "midi_hi = %d   # %s\n" hi (
    let names = [|"C";"C#";"D";"D#";"E";"F";"F#";"G";"G#";"A";"Bb";"B"|] in
    Printf.sprintf "%s%d" names.(hi mod 12) (hi/12-1));
  add  "\n";

  List.iteri (fun i _sec ->
    add  "[[section]]\n";
    addf "index   = %d\n" i;
    addf "repeats = %d\n" p.section_repeats;
    addf "fade_out = %b\n" (p.fade_out && i = List.length song.sections - 1);
    add  "\n"
  ) song.sections;

  let first = ref true in
  List.iter (fun ev ->
    match ev with
    | TNote { time; pitch; dur_ticks; velocity } ->
        if not !first then add "[[note]]\n"
        else (add "[[note]]\n"; first := false);
        addf "time  = %d\n" time;
        addf "pitch = %d\n" pitch;
        addf "dur   = %d\n" dur_ticks;
        addf "vel   = %d\n\n" velocity
    | TTempo { time; bpm } ->
        add "[[tempo_change]]\n";
        addf "time = %d\nbpm = %d\n\n" time bpm
    | TProgram { time; program } ->
        add "[[program_change]]\n";
        addf "time    = %d\nprogram = %d\n\n" time program
  ) timed;

  Buffer.contents buf

let write_toml ?(filename="oppekepe_out.toml") ?(params=default_params)
               (song : song) (timed : timed_event list) =
  let content = song_to_toml song timed params in
  let oc = open_out filename in
  output_string oc content;
  close_out oc;
  Printf.printf "TOML written: %s\n%!" filename
