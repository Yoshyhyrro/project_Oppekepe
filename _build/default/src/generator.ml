(* src/generator.ml
   曲データ (Ast.song) から内部イベント列を生成し、
   タイムスタンプ付きイベントに変換するモジュール。
*)

open Ast

(* 線形イベント列。Midi2.ml と同じ定義を再利用。 *)

type event =
  | NoteOn of int * int        (* note, duration_ticks *)
  | Rest    of int             (* ticks *)
  | Tempo   of int             (* BPM *)
  | Program of int             (* GM program number *)

(* タイムスタンプ付きイベント。Toml_out から参照される。 *)

type timed_event =
  | TNote    of { time:int; pitch:int; dur_ticks:int; velocity:int }
  | TTempo   of { time:int; bpm:int }
  | TProgram of { time:int; program:int }

let ticks_per_beat = 480

(* キー文字列 → ルート音 (MIDI note)
   ここは簡易に Dm/A/Em のみ対応。 *)
let key_root_of_string = function
  | "Dmin" | "Dm" -> 62
  | "Amin" | "Am" -> 69
  | "Emin" | "Em" -> 64
  | s -> failwith ("unknown key: " ^ s)

let dmin_scale = [| 0; 2; 3; 5; 7; 8; 10 |]

let oppekepe_motif = [| 0; 3; 5; 3; 0; 3; 5; 3; 0; 3; 5; 7; 5; 3; 0 |]

let verse_to_events root text =
  let len = String.length text in
  let char_ticks = ticks_per_beat / 2 in
  let events = ref [] in
  let i = ref 0 in
  let deg = ref 0 in
  while !i < len do
    let step = if Char.code text.[!i] land 0x80 = 0 then 1 else 3 in
    let offset = dmin_scale.(!deg mod 7) in
    let note = root + offset in
    events := NoteOn (note, char_ticks) :: !events;
    deg := !deg + 1;
    i := !i + step
  done;
  List.rev !events

let chant_to_events root _label =
  Array.to_list (Array.map (fun offset ->
    NoteOn (root + offset, ticks_per_beat / 4)
  ) oppekepe_motif)

let song_to_events (song : song) : event list =
  let root = key_root_of_string song.key in
  let init = [ Tempo song.tempo; Program 107 ] in
  let phrase_events = function
    | Verse text -> verse_to_events root text
    | Chant lbl  -> chant_to_events root lbl
    | End        -> [ Rest ticks_per_beat ]
  in
  let section_events sec =
    List.concat_map phrase_events sec
  in
  init @ List.concat_map section_events song.sections

let generate = song_to_events

let to_timed events =
  let time = ref 0 in
  let out = ref [] in
  let emit e = out := e :: !out in
  List.iter (fun ev ->
    match ev with
    | Tempo bpm -> emit (TTempo { time = !time; bpm })
    | Program p -> emit (TProgram { time = !time; program = p })
    | NoteOn (note, dur) ->
        emit (TNote { time = !time; pitch = note;
                      dur_ticks = dur; velocity = 100 });
        time := !time + dur
    | Rest dur ->
        time := !time + dur
  ) events;
  List.rev !out

