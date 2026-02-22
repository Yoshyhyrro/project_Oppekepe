(* lib/semantic.ml
   意味解析 + Ryo制約チェック

   Ryo制約 = 邦楽演奏規則に基づく2種の整合性検査:

   1. 音域制約  — 三味線・箏・尺八など楽器の実用音域に収まるか
   2. リズム整合性 — 七五調の拍数パターンが正しく対応しているか
                     (5拍 / 7拍 / 字余り6・8拍)
*)

open Ast

(* ── エラー型 ── *)
type ryo_error =
  | OutOfRange of {
      section_idx : int;
      phrase_idx  : int;
      text        : string;
      estimated_high : int;   (* 推定最高音 MIDI note *)
      estimated_low  : int;   (* 推定最低音 MIDI note *)
      instrument_range : int * int;
    }
  | RhythmMismatch of {
      section_idx : int;
      phrase_idx  : int;
      text        : string;
      mora_count  : int;
      expected    : int list; (* 許容モーラ数リスト *)
    }

type result =
  | Ok
  | Errors of ryo_error list

(* ════════════════════════════════════
   楽器音域定義 (MIDI note number)
   三味線: 実用域 D3(50) ~ D6(86)
   箏:     実用域 D3(50) ~ D7(98)
   尺八:   実用域 D4(62) ~ D6(86)
   ════════════════════════════════════ *)
type instrument = Shamisen | Koto | Shakuhachi | Generic

let range_of_instrument = function
  | Shamisen   -> (50, 86)   (* D3 ~ D6 *)
  | Koto       -> (50, 98)   (* D3 ~ D7 *)
  | Shakuhachi -> (62, 86)   (* D4 ~ D6 *)
  | Generic    -> (48, 96)

let instrument_of_string = function
  | "shamisen" | "三味線" -> Shamisen
  | "koto"     | "箏"     -> Koto
  | "shakuhachi"| "尺八"  -> Shakuhachi
  | _                     -> Generic

(* ── スケール定義 → 音域推定に使う ── *)
let dmin_scale = [| 0;2;3;5;7;8;10 |]

let scale_of_key = function
  | "Dmin" | "Dm" -> (62, dmin_scale)
  | "Amin" | "Am" -> (69, dmin_scale)
  | "Emin" | "Em" -> (64, dmin_scale)
  | _             -> (62, dmin_scale)

(* ── モーラ数カウント (UTF-8) ── *)
let mora_count text =
  let len = String.length text in
  let rec count i n =
    if i >= len then n
    else
      let c = Char.code text.[i] in
      if   c land 0xF0 = 0xE0 then count (i+3) (n+1)
      else if c land 0x80 = 0 then count (i+1) (n+1)
      else count (i+1) n
  in
  count 0 0

(* 七五調で許容されるモーラ数
   5, 7 が基本。字余りは 6, 8 まで許容。 *)
let valid_mora_counts = [5; 6; 7; 8]

(* ── 音域推定 ──
   Verseのモーラ数と旋律輪郭から最高音・最低音を推定する。
   generator.ml の melodic_contour と連動。 *)
let estimate_range root scale mora =
  let contour_5 = [| 2;4;5;3;1 |]
  and contour_7 = [| 1;3;5;6;5;3;2 |]
  and contour_6 = [| 2;4;5;4;3;1 |]
  and contour_8 = [| 0;2;3;5;6;5;3;1 |] in
  let contour = match mora with
    | 5 -> contour_5 | 7 -> contour_7
    | 6 -> contour_6 | 8 -> contour_8
    | n -> Array.init n (fun i -> if i < n/2 then i else n-1-i)
  in
  let pitches = Array.map (fun deg ->
    root + scale.(deg mod 7) + (deg/7)*12
  ) contour in
  let lo = Array.fold_left min pitches.(0) pitches in
  let hi = Array.fold_left max pitches.(0) pitches in
  (lo, hi)

(* ── メイン制約チェック ── *)
let check ?(instrument=Generic) (song : song) : result =
  let (root, scale)    = scale_of_key song.key in
  let (r_lo, r_hi)     = range_of_instrument instrument in
  let errors           = ref [] in
  let add e            = errors := e :: !errors in

  List.iteri (fun si section ->
    List.iteri (fun pi phrase ->
      match phrase with
      | Verse text ->
          let mora = mora_count text in

          (* 1. リズム整合性チェック *)
          if not (List.mem mora valid_mora_counts) then
            add (RhythmMismatch {
              section_idx = si; phrase_idx = pi;
              text; mora_count = mora;
              expected = valid_mora_counts;
            });

          (* 2. 音域チェック *)
          let (lo, hi) = estimate_range root scale mora in
          if lo < r_lo || hi > r_hi then
            add (OutOfRange {
              section_idx = si; phrase_idx = pi; text;
              estimated_high = hi; estimated_low = lo;
              instrument_range = (r_lo, r_hi);
            })

      | Chant _ | End -> ()
    ) section
  ) song.sections;

  match !errors with
  | [] -> Ok
  | es -> Errors (List.rev es)

(* ── エラー表示 ── *)
let note_name n =
  let names = [|"C";"C#";"D";"D#";"E";"F";"F#";"G";"G#";"A";"Bb";"B"|] in
  Printf.sprintf "%s%d" names.(n mod 12) (n/12 - 1)

let pp_error = function
  | OutOfRange { section_idx; phrase_idx; text;
                 estimated_high; estimated_low; instrument_range=(lo,hi) } ->
      Printf.sprintf
        "[Sec%d/Ph%d] 音域超過: \"%s\"\n    推定音域 %s-%s  楽器許容域 %s-%s"
        section_idx phrase_idx text
        (note_name estimated_low) (note_name estimated_high)
        (note_name lo) (note_name hi)
  | RhythmMismatch { section_idx; phrase_idx; text; mora_count; expected } ->
      Printf.sprintf
        "[Sec%d/Ph%d] リズム不整合: \"%s\"\n    モーラ数=%d  許容=%s"
        section_idx phrase_idx text mora_count
        (String.concat "/" (List.map string_of_int expected))

let print_result = function
  | Ok ->
      print_endline "✓ Ryo制約チェック: 音域・リズム整合性OK"
  | Errors es ->
      Printf.printf "✗ Ryo制約チェック: %d件\n" (List.length es);
      List.iter (fun e -> Printf.printf "  %s\n" (pp_error e)) es
