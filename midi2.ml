(* lib/midi2.ml
   おっぺけぺー節 AST → Linux MIDI 2.0 UMP (Universal MIDI Packet) エミッター

   MIDI 2.0 UMP 32-bit word layout (MIDI CI / UMP spec 1.1):
     bits[31:28] = Message Type (MT)
     bits[27:24] = Group
     bits[23:16] = Status + Channel
     bits[15:0]  = Data

   ここでは MIDI 1.0 互換の MT=0x2 (MIDI 1.0 Channel Voice) を使い、
   ALSA rawmidi / sequencer 経由で /dev/snd/midiC*D* に書き出す。
   将来的に MT=0x4 (MIDI 2.0 Channel Voice) へ拡張可能な構造にしてある。
*)

open Ast

(* ── 定数 ── *)
let default_channel   = 0
let default_group     = 0
let default_velocity  = 100  (* 0-127 *)
let ticks_per_beat    = 480

(* ── 音程マップ ──
   おっぺけぺー節の音階: Dナチュラルマイナー (D E F G A Bb C)
   囃子詞リフレインの代表的音型を定義する。
*)
let key_root_of_string = function
  | "Dmin" | "Dm" -> 62  (* D4 = MIDI note 62 *)
  | "Amin" | "Am" -> 69
  | "Emin" | "Em" -> 64
  | s             -> failwith ("unknown key: " ^ s)

(* Dマイナースケール上の音程オフセット (度数 0-6) *)
let dmin_scale = [| 0; 2; 3; 5; 7; 8; 10 |]  (* D E F G A Bb C *)

(* 囃子詞「オッペケペー」の音型 (半音オフセット列) *)
let oppekepe_motif = [| 0; 3; 5; 3; 0; 3; 5; 3; 0; 3; 5; 7; 5; 3; 0 |]

(* ── UMP 32-bit パケット構築 ── *)
type ump_word = int32

let make_ump_note_on  ~group ~ch ~note ~vel : ump_word =
  (* MT=0x2, status=0x9n, note, vel *)
  let w = (0x2 lsl 28) lor (group lsl 24)
          lor (0x90 lor ch) lsl 16
          lor (note land 0x7f) lsl 8
          lor (vel  land 0x7f) in
  Int32.of_int w

let make_ump_note_off ~group ~ch ~note ~vel : ump_word =
  let w = (0x2 lsl 28) lor (group lsl 24)
          lor (0x80 lor ch) lsl 16
          lor (note land 0x7f) lsl 8
          lor (vel  land 0x7f) in
  Int32.of_int w

(* UMP → 3バイト ALSA rawmidi 書き出し用に変換 (MIDI 1.0 互換部分) *)
let ump_to_bytes (w : ump_word) : bytes =
  (* MIDI 1.0 互換: 上位バイト捨てて下位3バイト *)
  let i = Int32.to_int w in
  let b = Bytes.create 3 in
  Bytes.set b 0 (Char.chr ((i lsr 16) land 0xff));
  Bytes.set b 1 (Char.chr ((i lsr  8) land 0xff));
  Bytes.set b 2 (Char.chr ( i         land 0xff));
  b

(* ── イベント列 ── *)
type event =
  | NoteOn  of int * int        (* note, duration_ticks *)
  | Rest    of int              (* ticks *)
  | Tempo   of int              (* BPM *)
  | Program of int              (* GM program number *)

(* ── Verse → 音型生成 (簡易: 七五調を等分割) ──
   実装方針: 文字数に応じてスケール上を順次歩く。
   より精密な音高付けはLLM補助または手動マップで拡張する。
*)
let verse_to_events root text =
  (* UTF-8文字数カウント (簡易版: Bytes.length / 3 を上限に) *)
  let len = String.length text in
  (* 1文字 = 1/4音符 として ticks 割り当て *)
  let char_ticks = ticks_per_beat / 2 in
  let events = ref [] in
  let i = ref 0 in
  let deg = ref 0 in
  while !i < len do
    (* UTF-8: 1バイト or 3バイト(日本語) *)
    let step = if Char.code text.[!i] land 0x80 = 0 then 1 else 3 in
    let offset = dmin_scale.(!deg mod 7) in
    let note = root + offset in
    events := NoteOn (note, char_ticks) :: !events;
    deg := !deg + 1;
    i := !i + step
  done;
  List.rev !events

(* 囃子詞 → 音型 *)
let chant_to_events root _label =
  Array.to_list (Array.map (fun offset ->
    NoteOn (root + offset, ticks_per_beat / 4)
  ) oppekepe_motif)

(* ── AST → イベント列変換 ── *)
let song_to_events (song : song) : event list =
  let root = key_root_of_string song.key in
  let init = [ Tempo song.tempo; Program 107 (* koto / shamisen風 *) ] in
  let phrase_events = function
    | Verse text -> verse_to_events root text
    | Chant lbl  -> chant_to_events root lbl
    | End        -> [ Rest ticks_per_beat ]
  in
  let section_events sec =
    List.concat_map phrase_events sec
  in
  init @ List.concat_map section_events song.sections

(* ── ALSA rawmidi 書き出し ── *)
let write_to_alsa ?(device="/dev/snd/midiC0D0") (song : song) =
  let events = song_to_events song in
  let fd = Unix.openfile device [Unix.O_WRONLY] 0o000 in
  let write_bytes b =
    let _ = Unix.write fd b 0 (Bytes.length b) in ()
  in
  (* マイクロ秒/tick 計算 *)
  let usec_per_tick tempo =
    let usec_per_beat = 60_000_000 / tempo in
    usec_per_beat / ticks_per_beat
  in
  let tempo = ref song.tempo in
  List.iter (function
    | Tempo t ->
        tempo := t
    | Program p ->
        (* Program Change: 0xC0 ch, program *)
        let b = Bytes.create 2 in
        Bytes.set b 0 (Char.chr (0xC0 lor default_channel));
        Bytes.set b 1 (Char.chr (p land 0x7f));
        write_bytes b
    | NoteOn (note, dur_ticks) ->
        let on_w  = make_ump_note_on
                      ~group:default_group ~ch:default_channel
                      ~note ~vel:default_velocity in
        let off_w = make_ump_note_off
                      ~group:default_group ~ch:default_channel
                      ~note ~vel:0 in
        write_bytes (ump_to_bytes on_w);
        Unix.sleepf (float_of_int (dur_ticks * usec_per_tick !tempo) /. 1_000_000.0);
        write_bytes (ump_to_bytes off_w)
    | Rest ticks ->
        Unix.sleepf (float_of_int (ticks * usec_per_tick !tempo) /. 1_000_000.0)
  ) events;
  Unix.close fd

(* ── SMF (Standard MIDI File) 書き出し (デバッグ/アーカイブ用) ── *)
let write_smf ?(filename="oppekepe_out.mid") (song : song) =
  let events = song_to_events song in
  let buf = Buffer.create 1024 in
  let write_byte b  = Buffer.add_char buf (Char.chr (b land 0xff)) in
  let write_be16 n  = write_byte (n lsr 8); write_byte n in
  let write_be32 n  =
    write_byte (n lsr 24); write_byte (n lsr 16);
    write_byte (n lsr  8); write_byte n in
  (* variable-length quantity *)
  let write_vlq n =
    if n < 0x80 then write_byte n
    else begin
      let b3 = n land 0x7f in
      let n  = n lsr 7 in
      let b2 = (n land 0x7f) lor 0x80 in
      let n  = n lsr 7 in
      let b1 = (n land 0x7f) lor 0x80 in
      write_byte b1; write_byte b2; write_byte b3
    end
  in
  (* --- MThd --- *)
  Buffer.add_string buf "MThd";
  write_be32 6;
  write_be16 0;   (* format 0 *)
  write_be16 1;   (* 1 track *)
  write_be16 ticks_per_beat;
  (* --- MTrk --- *)
  Buffer.add_string buf "MTrk";
  let track = Buffer.create 512 in
  let t = Buffer.create 16 in
  let write_t_byte b = Buffer.add_char t (Char.chr (b land 0xff)) in
  let tempo = ref song.tempo in
  List.iter (function
    | Tempo bpm ->
        tempo := bpm;
        let uspb = 60_000_000 / bpm in
        Buffer.add_char t '\x00';  (* delta = 0 *)
        Buffer.add_string t "\xff\x51\x03";
        write_t_byte (uspb lsr 16);
        write_t_byte (uspb lsr 8);
        write_t_byte uspb
    | Program p ->
        Buffer.add_char t '\x00';
        Buffer.add_char t (Char.chr (0xC0 lor default_channel));
        Buffer.add_char t (Char.chr (p land 0x7f))
    | NoteOn (note, dur) ->
        (* note on, delta=0 *)
        Buffer.add_char t '\x00';
        Buffer.add_char t (Char.chr (0x90 lor default_channel));
        Buffer.add_char t (Char.chr (note land 0x7f));
        Buffer.add_char t (Char.chr default_velocity);
        (* note off, delta=dur *)
        let buf2 = Buffer.create 4 in
        let tmp = Buffer.create 4 in
        ignore (buf2, tmp);
        (* write vlq delta then note off *)
        let tmp_add_vlq n =
          if n < 0x80 then Buffer.add_char t (Char.chr n)
          else begin
            let b3 = n land 0x7f in
            let n  = n lsr 7 in
            let b2 = (n land 0x7f) lor 0x80 in
            let n  = n lsr 7 in
            let b1 = (n land 0x7f) lor 0x80 in
            Buffer.add_char t (Char.chr b1);
            Buffer.add_char t (Char.chr b2);
            Buffer.add_char t (Char.chr b3)
          end
        in
        tmp_add_vlq dur;
        Buffer.add_char t (Char.chr (0x80 lor default_channel));
        Buffer.add_char t (Char.chr (note land 0x7f));
        Buffer.add_char t '\x00'
    | Rest ticks ->
        ignore (write_vlq ticks)   (* rest: no event, delta absorbed next *)
  ) events;
  (* EOT *)
  Buffer.add_string t "\x00\xff\x2f\x00";
  let track_bytes = Buffer.contents t in
  Buffer.add_string track track_bytes;
  let track_len = String.length track_bytes in
  write_be32 track_len;
  Buffer.add_buffer buf track;
  (* 書き出し *)
  let oc = open_out_bin filename in
  output_string oc (Buffer.contents buf);
  close_out oc;
  Printf.printf "SMF written: %s (%d bytes)\n%!" filename
    (Buffer.length buf)
