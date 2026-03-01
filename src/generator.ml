(* src/generator.ml
   3層AST → Effect perform 関数

   lyrics / rhythm / melody を走査し、
   Toml_params を参照して音色・こぶしを
   Midi2 Effect として発行する。
*)

open Ast
open Midi2

type timed_event =
  | TNote of { time:int; pitch:int; dur_ticks:int; velocity:int }
  | TTempo of { time:int; bpm:int }
  | TProgram of { time:int; program:int }

let dur_str_to_ticks = function
  | "w" -> ticks_per_beat * 4 | "h" -> ticks_per_beat * 2
  | "q" -> ticks_per_beat     | "e" -> ticks_per_beat / 2
  | "s" -> ticks_per_beat / 4 | "dq"-> ticks_per_beat * 3 / 2
  | _   -> ticks_per_beat

let note_name_of_midi n =
  let names = [|"C";"C#";"D";"D#";"E";"F";"F#";"G";"G#";"A";"Bb";"B"|] in
  Printf.sprintf "%s%d" names.(n mod 12) (n / 12 - 1)

let mora_count text =
  let len = String.length text in
  let rec count index total =
    if index >= len then total
    else
      let c = Char.code text.[index] in
      if c land 0xF0 = 0xE0 then count (index + 3) (total + 1)
      else if c land 0x80 = 0 then count (index + 1) (total + 1)
      else count (index + 1) total
  in
  count 0 0

let scale_of_key = function
  | "Dmin" | "Dm" -> (62, [|0;2;3;5;7;8;10|])
  | "Amin" | "Am" -> (69, [|0;2;3;5;7;8;10|])
  | "Emin" | "Em" -> (64, [|0;2;3;5;7;8;10|])
  | _               -> (62, [|0;2;3;5;7;8;10|])

let contour_for_mora count =
  match count with
  | 5 -> [|2;4;5;3;1|]
  | 6 -> [|2;4;5;4;3;1|]
  | 7 -> [|1;3;5;6;5;3;2|]
  | 8 -> [|0;2;3;5;6;5;3;1|]
  | n -> Array.init n (fun i -> if i < n / 2 then i else n - 1 - i)

let perform_note_with_toml (p : Toml_params.params) section_idx pitch dur_ticks =
  let pstr = note_name_of_midi pitch in
  (match Toml_params.lookup_timbre p pstr with
   | Some t -> Effect.perform (Emit_timbre {
       pitch; ctrl = t.Toml_params.ctrl;
       value = t.Toml_params.value })
   | None -> ());

  (match Toml_params.lookup_ornament p pstr section_idx with
   | Some { orn_type = Toml_params.Slide { pb_range; curve }; _ } ->
       Effect.perform (Emit_slide {
         pitch; from_pitch = pitch - (pb_range / 100);
         dur_ticks = dur_ticks / 4; curve })
   | Some { orn_type = Toml_params.Vibrato { depth; speed }; _ } ->
       Effect.perform (Emit_vibrato { pitch; depth; speed; dur_ticks })
   | None -> ());

  Effect.perform (Emit_note {
    pitch; dur_ticks; velocity = p.Toml_params.velocity })

(* ── 囃子詞 → Emit_chant ── *)

let perform_chant (p : Toml_params.params) label =
  match Toml_params.lookup_chant p label with
  | Some c ->
      Effect.perform (Emit_chant {
        pitches   = c.Toml_params.pitches;
        durations = List.map dur_str_to_ticks c.Toml_params.durations;
        velocity  = c.Toml_params.velocity })
  | None ->
      (* フォールバック: Dマイナー囃子詞パターン *)
      let offs = [|0;3;5;3;0;3;5;3;0;3;5;7;5;3;0|] in
      Effect.perform (Emit_chant {
        pitches   = Array.to_list (Array.map (fun o -> 62 + o) offs);
        durations = Array.to_list (Array.make (Array.length offs)
                                    (ticks_per_beat / 2));
        velocity  = 110 })

(* ── Verse → メロディ推定して Effect 発行 ── *)

let perform_verse (song : song) (p : Toml_params.params) section_idx text =
  let count = max 1 (mora_count text) in
  let (root, scale) = scale_of_key song.key in
  let contour = contour_for_mora count in
  let unit_ticks = max 1 (ticks_per_beat * 4 / count) in
  Array.iter (fun deg ->
    let pitch = root + scale.(deg mod 7) + (deg / 7) * 12 in
    perform_note_with_toml p section_idx pitch unit_ticks
  ) contour

(* ── セクション走査 ── *)

let perform_section (song : song) (p : Toml_params.params) section_idx (sec : section) =
  List.iter (function
    | Chant lbl -> perform_chant p lbl
    | Verse text -> perform_verse song p section_idx text
    | End -> Effect.perform (Emit_mrest (ticks_per_beat / 2))
  ) sec

(* ── 公開: perform 関数を返す ── *)

let make_perform (song : song) (p : Toml_params.params) =
  fun () ->
    Effect.perform (Emit_tempo   song.tempo);
    Effect.perform (Emit_program p.Toml_params.program);
    List.iteri (fun i sec -> perform_section song p i sec) song.sections
