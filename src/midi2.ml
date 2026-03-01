(* src/midi2.ml
   MIDI 2.0 UMP エミッター + OCaml 5 Effect ハンドラ

   MT=0x2  MIDI 1.0 互換 (後方互換・SMF出力)
   MT=0x4  MIDI 2.0 Channel Voice
     0x41n  Note On   (32bit velocity)
     0x40n  Note Off
     0x60n  Per-Note Controller  ← 音色 (TOML timbre)
     0x6Dn  Per-Note Pitch Bend  ← こぶし slide/vibrato
*)

(* ── UMP 型 ── *)

type ump_word = int32

type ump64 = { w0: ump_word; w1: ump_word }

let default_channel = 0
let default_group   = 0
let ticks_per_beat  = 480

(* ── MIDI note変換 ── *)

let midi_of_name = function
  | "C"  -> 0 | "C#" -> 1 | "Db" -> 1
  | "D"  -> 2 | "D#" -> 3 | "Eb" -> 3
  | "E"  -> 4 | "F"  -> 5 | "F#" -> 6
  | "Gb" -> 6 | "G"  -> 7 | "G#" -> 8
  | "Ab" -> 8 | "A"  -> 9 | "Bb" -> 10
  | "B"  -> 11 | s   -> failwith ("unknown note: " ^ s)

let midi_of_pitch name octave = (octave + 1) * 12 + midi_of_name name

(* ── UMP 構築 ── *)

let ump64_note_on ~note ~velocity : ump64 =
  let w0 = ((0x4 land 0xF) lsl 28)
        lor ((default_group land 0xF) lsl 24)
        lor ((0x90 lor default_channel) lsl 16)
        lor ((note land 0x7F) lsl 8) in
  (* 32bit velocity: 7bit → 32bit スケール *)
  let v32 = (velocity land 0x7F) lsl 25 in
  { w0 = Int32.of_int w0; w1 = Int32.of_int v32 }

let ump64_note_off ~note : ump64 =
  let w0 = ((0x4 land 0xF) lsl 28)
        lor ((default_group land 0xF) lsl 24)
        lor ((0x80 lor default_channel) lsl 16)
        lor ((note land 0x7F) lsl 8) in
  { w0 = Int32.of_int w0; w1 = 0l }

(* Per-Note Controller: 音色パラメータ *)
let ump64_per_note_ctrl ~note ~ctrl ~value : ump64 =
  let w0 = ((0x4 land 0xF) lsl 28)
        lor ((default_group land 0xF) lsl 24)
        lor ((0x60 lor default_channel) lsl 16)
        lor ((note land 0x7F) lsl 8)
        lor  (ctrl land 0xFF) in
  let v32 = int_of_float (value *. 4294967295.0) in
  { w0 = Int32.of_int w0; w1 = Int32.of_int v32 }

(* Per-Note Pitch Bend: こぶし *)
let ump64_per_note_pb ~note ~bend : ump64 =
  (* bend: -1.0 〜 +1.0 → 0 〜 0xFFFFFFFF *)
  let v32 = int_of_float ((bend +. 1.0) *. 0.5 *. 4294967295.0) in
  let w0  = ((0x4 land 0xF) lsl 28)
          lor ((default_group land 0xF) lsl 24)
          lor ((0x6D lor default_channel) lsl 16)
          lor ((note land 0x7F) lsl 8) in
  { w0 = Int32.of_int w0; w1 = Int32.of_int v32 }

(* ── bytes 変換 ── *)

let bytes_of_ump64 u =
  let b  = Bytes.create 8 in
  let w0 = Int32.to_int u.w0 in
  let w1 = Int32.to_int u.w1 in
  for i = 0 to 3 do
    Bytes.set b i     (Char.chr ((w0 lsr (24 - i*8)) land 0xFF));
    Bytes.set b (i+4) (Char.chr ((w1 lsr (24 - i*8)) land 0xFF));
  done; b

let bytes_midi1 status note vel =
  let b = Bytes.create 3 in
  Bytes.set b 0 (Char.chr status);
  Bytes.set b 1 (Char.chr (note land 0x7F));
  Bytes.set b 2 (Char.chr (vel  land 0x7F));
  b

(* ── Writer 抽象 ── *)

type writer = {
  write : bytes -> unit;
  sleep : int   -> unit;   (* microsec *)
}

let fd_writer fd = {
  write = (fun b -> ignore (Unix.write fd b 0 (Bytes.length b)));
  sleep = (fun us -> Unix.sleepf (float_of_int us /. 1_000_000.0));
}

let buf_writer buf = {
  write = Buffer.add_bytes buf;
  sleep = (fun _ -> ());
}

(* ── Effect 定義 ── *)

type _ Effect.t +=
  | Emit_note    : { pitch:int; dur_ticks:int; velocity:int } -> unit Effect.t
  | Emit_mrest   : int -> unit Effect.t
  | Emit_timbre  : { pitch:int; ctrl:int; value:float }       -> unit Effect.t
  | Emit_slide   : { pitch:int; from_pitch:int; dur_ticks:int;
                     curve: Toml_params.curve }                -> unit Effect.t
  | Emit_vibrato : { pitch:int; depth:float; speed:float;
                     dur_ticks:int }                           -> unit Effect.t
  | Emit_chant   : { pitches:int list; durations:int list;
                     velocity:int }                            -> unit Effect.t
  | Emit_tempo   : int  -> unit Effect.t
  | Emit_program : int  -> unit Effect.t

(* ── こぶし展開 ── *)

let usec_per_tick tempo = (60_000_000 / tempo) / ticks_per_beat

let slide_events wr ~note ~from_note ~dur_ticks ~curve ~upt =
  let steps = 16 in
  let dt    = dur_ticks / steps in
  for i = 0 to steps - 1 do
    let t = float_of_int i /. float_of_int steps in
    let c = match curve with
      | Toml_params.EaseIn  -> t *. t
      | Toml_params.EaseOut -> 1.0 -. (1.0 -. t) *. (1.0 -. t)
      | Toml_params.SCurve  -> t *. t *. (3.0 -. 2.0 *. t)
      | Toml_params.Linear  -> t
    in
    let bend = (c -. 1.0) *. float_of_int (note - from_note) /. 2.0 in
    wr.write (bytes_of_ump64 (ump64_per_note_pb ~note ~bend));
    wr.sleep (dt * upt)
  done

let vibrato_events wr ~note ~depth ~speed ~dur_ticks ~upt =
  let steps = 32 in
  let dt    = dur_ticks / steps in
  for i = 0 to steps - 1 do
    let phase = 2.0 *. Float.pi *. speed
              *. (float_of_int i /. float_of_int steps) in
    let bend  = depth *. sin phase in
    wr.write (bytes_of_ump64 (ump64_per_note_pb ~note ~bend));
    wr.sleep (dt * upt)
  done

(* ── Effect ハンドラ (ALSA / MIDI 2.0) ── *)

let make_handler wr tempo_ref =
  let open Effect.Deep in
  { retc = Fun.id;
    exnc = raise;
    effc = fun (type a) (eff : a Effect.t) ->
      match eff with

      | Emit_tempo bpm ->
          tempo_ref := bpm;
          Some (fun (k:(a,_) continuation) -> continue k ())

      | Emit_program p ->
          let b = Bytes.create 2 in
          Bytes.set b 0 (Char.chr (0xC0 lor default_channel));
          Bytes.set b 1 (Char.chr (p land 0x7F));
          wr.write b;
          Some (fun k -> continue k ())

      | Emit_timbre { pitch; ctrl; value } ->
          wr.write (bytes_of_ump64
            (ump64_per_note_ctrl ~note:pitch ~ctrl ~value));
          Some (fun k -> continue k ())

      | Emit_slide { pitch; from_pitch; dur_ticks; curve } ->
          slide_events wr ~note:pitch ~from_note:from_pitch
            ~dur_ticks ~curve ~upt:(usec_per_tick !tempo_ref);
          Some (fun k -> continue k ())

      | Emit_vibrato { pitch; depth; speed; dur_ticks } ->
          vibrato_events wr ~note:pitch ~depth ~speed
            ~dur_ticks ~upt:(usec_per_tick !tempo_ref);
          Some (fun k -> continue k ())

      | Emit_note { pitch; dur_ticks; velocity } ->
          wr.write (bytes_of_ump64 (ump64_note_on ~note:pitch ~velocity));
          wr.sleep (dur_ticks * usec_per_tick !tempo_ref);
          wr.write (bytes_of_ump64 (ump64_note_off ~note:pitch));
          Some (fun k -> continue k ())

      | Emit_mrest ticks ->
          wr.sleep (ticks * usec_per_tick !tempo_ref);
          Some (fun k -> continue k ())

      | Emit_chant { pitches; durations; velocity } ->
          List.iter2 (fun note dur ->
            wr.write (bytes_of_ump64 (ump64_note_on  ~note ~velocity));
            wr.sleep (dur * usec_per_tick !tempo_ref);
            wr.write (bytes_of_ump64 (ump64_note_off ~note))
          ) pitches durations;
          Some (fun k -> continue k ())

      | _ -> None }

(* ── SMF ハンドラ (MIDI 1.0互換・デバッグ用) ── *)

let make_smf_handler smf_buf tempo_ref =
  let cur_tick  = ref 0 in
  let last_tick = ref 0 in
  let write_vlq n =
    if n < 0x80 then Buffer.add_char smf_buf (Char.chr n)
    else begin
      let b3 = n land 0x7f in let n = n lsr 7 in
      let b2 = (n land 0x7f) lor 0x80 in let n = n lsr 7 in
      let b1 = (n land 0x7f) lor 0x80 in
      Buffer.add_char smf_buf (Char.chr b1);
      Buffer.add_char smf_buf (Char.chr b2);
      Buffer.add_char smf_buf (Char.chr b3)
    end
  in
  let smf_ev bytes ticks =
    write_vlq (!cur_tick - !last_tick);
    last_tick := !cur_tick;
    Buffer.add_bytes smf_buf bytes;
    cur_tick := !cur_tick + ticks
  in
  let open Effect.Deep in
  { retc = Fun.id;
    exnc = raise;
    effc = fun (type a) (eff : a Effect.t) ->
      match eff with
      | Emit_tempo bpm ->
          tempo_ref := bpm;
          let u = 60_000_000 / bpm in
          let b = Bytes.of_string
            (Printf.sprintf "\xFF\x51\x03%c%c%c"
              (Char.chr ((u lsr 16) land 0xFF))
              (Char.chr ((u lsr  8) land 0xFF))
              (Char.chr ( u         land 0xFF))) in
          smf_ev b 0;
          Some (fun (k:(a,_) continuation) -> continue k ())
      | Emit_program p ->
          smf_ev (bytes_midi1 (0xC0 lor default_channel) p 0) 0;
          Some (fun k -> continue k ())
      | Emit_note { pitch; dur_ticks; velocity } ->
          smf_ev (bytes_midi1 (0x90 lor default_channel) pitch velocity) 0;
          cur_tick := !cur_tick + dur_ticks;
          smf_ev (bytes_midi1 (0x80 lor default_channel) pitch 0) 0;
          Some (fun k -> continue k ())
      | Emit_mrest ticks ->
          cur_tick := !cur_tick + ticks;
          Some (fun k -> continue k ())
      | Emit_chant { pitches; durations; velocity } ->
          List.iter2 (fun note dur ->
            smf_ev (bytes_midi1 (0x90 lor default_channel) note velocity) 0;
            cur_tick := !cur_tick + dur;
            smf_ev (bytes_midi1 (0x80 lor default_channel) note 0) 0
          ) pitches durations;
          Some (fun k -> continue k ())
        | Emit_timbre _ ->
          Some (fun (k:(a,_) continuation) -> continue k ())
        | Emit_slide _ ->
          Some (fun (k:(a,_) continuation) -> continue k ())
        | Emit_vibrato _ ->
          Some (fun (k:(a,_) continuation) -> continue k ())
      | _ -> None }

(* ── 公開API ── *)

let write_to_alsa ?(device="/dev/snd/midiC0D0") perform =
  let fd  = Unix.openfile device [Unix.O_WRONLY] 0o000 in
  let wr  = fd_writer fd in
  let tmp = ref 120 in
  Effect.Deep.match_with perform () (make_handler wr tmp);
  Unix.close fd

let write_smf ?(filename="oppekepe_out.mid") perform =
  let smf = Buffer.create 4096 in
  let tmp = ref 120 in
  Effect.Deep.match_with perform () (make_smf_handler smf tmp);
  Buffer.add_string smf "\x00\xFF\x2F\x00";
  let out = Buffer.create 4096 in
  let be32 n =
    Buffer.add_char out (Char.chr ((n lsr 24) land 0xFF));
    Buffer.add_char out (Char.chr ((n lsr 16) land 0xFF));
    Buffer.add_char out (Char.chr ((n lsr  8) land 0xFF));
    Buffer.add_char out (Char.chr ( n          land 0xFF)) in
  let be16 n =
    Buffer.add_char out (Char.chr ((n lsr 8) land 0xFF));
    Buffer.add_char out (Char.chr ( n         land 0xFF)) in
  Buffer.add_string out "MThd"; be32 6; be16 0; be16 1; be16 ticks_per_beat;
  Buffer.add_string out "MTrk"; be32 (Buffer.length smf);
  Buffer.add_buffer out smf;
  let oc = open_out_bin filename in
  output_string oc (Buffer.contents out);
  close_out oc;
  Printf.printf "SMF written: %s\n%!" filename
