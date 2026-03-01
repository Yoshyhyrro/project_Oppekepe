(* src/toml_params.ml
   oppekepe_ornaments.toml を読み込み、
   音色・こぶし・装飾音パラメータを提供する。

   TOMLパーサーは外部ライブラリを使わず
   シンプルなラインベースパーサーで実装する。
   対応する構文:
     [table]
     key = value
     [[array_table]]
     key = value
*)

(* ── 基本型 ── *)

type curve = EaseIn | EaseOut | Linear | SCurve

type ornament_type =
  | Slide   of { pb_range: int; curve: curve }
  | Vibrato of { depth: float; speed: float }

type ornament = {
  label    : string;
  pitch    : string;   (* "D4" など *)
  section  : int option;
  orn_type : ornament_type;
}

type timbre = {
  note  : string;    (* "D4" など、"*" でワイルドカード *)
  ctrl  : int;       (* MIDI 2.0 Per-Note Controller番号 *)
  value : float;     (* 0.0-1.0 *)
}

type chant_def = {
  label     : string;
  pitches   : int list;    (* MIDI note番号列 *)
  durations : string list; (* "e"/"q"/"h" 文字列 *)
  velocity  : int;
}

type params = {
  instrument  : string;
  program     : int;
  velocity    : int;
  swing       : float;
  humanize    : float;
  ornaments   : ornament list;
  timbres     : timbre list;
  chants      : chant_def list;
}

let default_params = {
  instrument = "shamisen";
  program    = 107;
  velocity   = 90;
  swing      = 0.0;
  humanize   = 0.02;
  ornaments  = [];
  timbres    = [];
  chants     = [];
}

(* ── シンプルTOMLパーサー ── *)

(* 文字列から前後の空白・引用符を除去 *)
let trim s = String.trim s

let unquote s =
  let s = trim s in
  let n = String.length s in
  if n >= 2 && s.[0] = '"' && s.[n-1] = '"'
  then String.sub s 1 (n-2)
  else s

let parse_float s =
  try float_of_string (trim s)
  with _ -> 0.0

let parse_int s =
  try int_of_string (trim s)
  with _ -> 0

let parse_bool s = trim s = "true"

let parse_curve = function
  | "ease_in"  -> EaseIn
  | "ease_out" -> EaseOut
  | "s_curve"  -> SCurve
  | _          -> Linear

(* "0x70" 形式の16進数も扱う *)
let parse_int_hex s =
  let s = trim s in
  if String.length s > 2 && s.[0] = '0' && (s.[1] = 'x' || s.[1] = 'X')
  then int_of_string s
  else parse_int s

(* intリスト "[62, 65, 67]" をパース *)
let parse_int_list s =
  let s = trim s in
  let n = String.length s in
  let inner =
    if n >= 2 && s.[0] = '[' && s.[n-1] = ']'
    then String.sub s 1 (n-2)
    else s
  in
  String.split_on_char ',' inner
  |> List.map (fun x -> parse_int (trim x))

(* 文字列リスト ["e","q","h"] をパース *)
let parse_str_list s =
  let s = trim s in
  let n = String.length s in
  let inner =
    if n >= 2 && s.[0] = '[' && s.[n-1] = ']'
    then String.sub s 1 (n-2)
    else s
  in
  String.split_on_char ',' inner
  |> List.map (fun x -> unquote (trim x))

(* ── メインパーサー ── *)

type section_kind =
  | Instrument
  | OrnamentEntry
  | TimbreEntry
  | ChantEntry of string
  | Other

let parse_file filename : params =
  let ic = open_in filename in
  let lines =
    let acc = ref [] in
    (try while true do
      acc := input_line ic :: !acc
    done with End_of_file -> ());
    close_in ic;
    List.rev !acc
  in

  let p = ref default_params in

  (* 現在の [[array_table]] エントリの蓄積バッファ *)
  let cur_section  = ref Other in
  let orn_buf      = ref (None : ornament option) in
  let tim_buf      = ref (None : timbre option) in
  let chant_buf    = ref (None : chant_def option) in

  (* バッファをパラメータに反映してリセット *)
  let flush_orn () = match !orn_buf with
    | Some o -> p := { !p with ornaments = !p.ornaments @ [o] };
                orn_buf := None
    | None -> ()
  in
  let flush_tim () = match !tim_buf with
    | Some t -> p := { !p with timbres = !p.timbres @ [t] };
                tim_buf := None
    | None -> ()
  in
  let flush_chant () = match !chant_buf with
    | Some c -> p := { !p with chants = !p.chants @ [c] };
                chant_buf := None
    | None -> ()
  in

  List.iter (fun raw ->
    (* コメント・空行スキップ *)
    let line = trim raw in
    if line = "" || line.[0] = '#' then ()

    (* [[array_table]] *)
    else if String.length line > 4
         && line.[0] = '[' && line.[1] = '['
         && line.[String.length line - 1] = ']'
         && line.[String.length line - 2] = ']' then begin
      flush_orn (); flush_tim (); flush_chant ();
      let name = String.sub line 2 (String.length line - 4) |> trim in
      cur_section := (match name with
        | "ornament"     -> OrnamentEntry
        | "timbre"       -> TimbreEntry
        | _              ->
          if String.length name > 6
          && String.sub name 0 6 = "chant."
          then ChantEntry (String.sub name 6 (String.length name - 6))
          else Other)
    end

    (* [table] *)
    else if line.[0] = '[' && line.[String.length line - 1] = ']' then begin
      flush_orn (); flush_tim (); flush_chant ();
      let name = String.sub line 1 (String.length line - 2) |> trim in
      cur_section := (match name with
        | "instrument" -> Instrument
        | _            -> Other)
    end

    (* key = value *)
    else begin
      match String.split_on_char '=' line with
      | key :: rest ->
        let k = trim key in
        let v = String.concat "=" rest |> trim in
        (match !cur_section with
        | Instrument ->
          (match k with
          | "name"     -> p := { !p with instrument = unquote v }
          | "program"  -> p := { !p with program    = parse_int v }
          | "velocity" -> p := { !p with velocity   = parse_int v }
          | "swing"    -> p := { !p with swing      = parse_float v }
          | "humanize" -> p := { !p with humanize   = parse_float v }
          | _ -> ())

        | OrnamentEntry ->
          let o = Option.value !orn_buf ~default:{
            label = ""; pitch = ""; section = None;
            orn_type = Slide { pb_range = 200; curve = Linear }
          } in
          let o' = match k with
            | "label"    -> { o with label   = unquote v }
            | "pitch"    -> { o with pitch   = unquote v }
            | "section"  -> { o with section = Some (parse_int v) }
            | "type"     ->
              let orn_type = match unquote v with
                | "slide"   -> Slide   { pb_range = 200; curve = Linear }
                | "vibrato" -> Vibrato { depth = 0.3; speed = 5.0 }
                | _         -> o.orn_type
              in { o with orn_type }
            | "pb_range" ->
              let orn_type = match o.orn_type with
                | Slide s -> Slide { s with pb_range = parse_int v }
                | x -> x
              in { o with orn_type }
            | "curve"    ->
              let orn_type = match o.orn_type with
                | Slide s -> Slide { s with curve = parse_curve (unquote v) }
                | x -> x
              in { o with orn_type }
            | "depth"    ->
              let orn_type = match o.orn_type with
                | Vibrato vb -> Vibrato { vb with depth = parse_float v }
                | x -> x
              in { o with orn_type }
            | "speed"    ->
              let orn_type = match o.orn_type with
                | Vibrato vb -> Vibrato { vb with speed = parse_float v }
                | x -> x
              in { o with orn_type }
            | _ -> o
          in
          orn_buf := Some o'

        | TimbreEntry ->
          let t = Option.value !tim_buf ~default:{
            note = "*"; ctrl = 0x70; value = 0.5
          } in
          let t' = match k with
            | "note"  -> { t with note  = unquote v }
            | "ctrl"  -> { t with ctrl  = parse_int_hex v }
            | "value" -> { t with value = parse_float v }
            | _ -> t
          in
          tim_buf := Some t'

        | ChantEntry label ->
          let c = Option.value !chant_buf ~default:{
            label; pitches = []; durations = []; velocity = 100
          } in
          let c' = match k with
            | "pitches"   -> { c with pitches   = parse_int_list v }
            | "durations" -> { c with durations = parse_str_list v }
            | "velocity"  -> { c with velocity  = parse_int v }
            | _ -> c
          in
          chant_buf := Some c'

        | Other -> ())
      | _ -> ()
    end
  ) lines;

  flush_orn (); flush_tim (); flush_chant ();
  !p

(* ── ルックアップAPI ── *)

let lookup_ornament (params : params) (pitch : string) (section_idx : int) =
  List.find_opt (fun o ->
    o.pitch = pitch &&
    (match o.section with None -> true | Some s -> s = section_idx)
  ) params.ornaments

let lookup_timbre (params : params) (pitch : string) =
  List.find_opt (fun t ->
    t.note = pitch || t.note = "*"
  ) params.timbres

let lookup_chant (params : params) (label : string) =
  List.find_opt (fun c -> c.label = label) params.chants
