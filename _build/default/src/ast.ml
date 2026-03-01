(* ast.ml — oppekepe.mly が参照する型定義 *)

(** ヘッダー (パーサー内部用) *)
type header = {
  tempo : int;
  key   : string;
}

(** フレーズ:
    - Chant id  : 囃子詞ラベル (例: "oppekepe")
    - Verse txt : 一行の歌詞テキスト
    - End       : セクション終止 *)
type phrase =
  | Chant of string
  | Verse of string
  | End

(** セクション = フレーズのリスト *)
type section = phrase list

(** 楽曲全体 *)
type song = {
  tempo    : int;
  key      : string;
  sections : section list;
}
