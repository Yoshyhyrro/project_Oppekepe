%{
(* oppekepe.mly
   オッペケペー節 パーサー定義
   川上音二郎 作詞・作曲 (1889年、明治22年)
   
   構造:
     - header : テンポ・調
     - sections : 複数のセクション（番、リフレイン等）
     - phrase : CHANT（囃子詞）/ VERSE（歌詞行）/ END（終止）
   
   リズム特性:
     テンポ約160BPM、Dマイナー系
     「オッペケペー オッペケペー オッペケペッポーペッポッポー」
     という囃子詞が各セクションを締める。
*)
open Ast
%}

(* ── トークン定義 ── *)
%token TEMPO KEY SECTION COLON
%token CHANT VERSE END
%token <int>    INT
%token <string> STRING
%token <string> IDENT
%token EOF

(* ── エントリーポイント ── *)
%start <Ast.song> main

%%

(* ════════════════════════════════════
   main : ヘッダー + セクション群
   ════════════════════════════════════ *)
main:
  | h = header; ss = sections; EOF
      { { tempo    = h.tempo;
          key      = h.key;
          sections = ss } }

(* ────────────────────────────────────
   header : TEMPO <int> KEY <ident>
   例: TEMPO 160 KEY Dmin
   ────────────────────────────────────
   おっぺけぺー節は快活な七五調。
   テンポ160前後、Dマイナー推奨。 *)
header:
  | TEMPO; t = INT; KEY; k = IDENT
      { { tempo = t; key = k } }

(* ────────────────────────────────────
   sections : section+
   ────────────────────────────────────
   節は「一番」「二番」など複数存在し、
   それぞれ詞行(VERSE)と囃子詞(CHANT)で構成される。 *)
sections:
  | s = section
      { [s] }
  | s = section; rest = sections
      { s :: rest }

(* ────────────────────────────────────
   section : SECTION COLON phrase+
   例:
     SECTION: VERSE "権利幸福きらいな人に"
              VERSE "自由湯をば飲ましたい"
              CHANT oppekepe
              END
   ────────────────────────────────────*)
section:
  | SECTION; COLON; ps = phrases
      { ps }

(* ────────────────────────────────────
   phrases : phrase+
   ────────────────────────────────────*)
phrases:
  | p = phrase
      { [p] }
  | p = phrase; rest = phrases
      { p :: rest }

(* ────────────────────────────────────
   phrase :
     | CHANT <ident>   囃子詞ラベル参照
                       例: CHANT oppekepe
     | VERSE <string>  一行の歌詞
                       例: VERSE "政治の思想が欠乏だ"
     | END             セクション終止記号
   ────────────────────────────────────*)
phrase:
  | CHANT; id = IDENT
      { Chant id }
  | VERSE; s = STRING
      { Verse s }
  | END
      { End }
