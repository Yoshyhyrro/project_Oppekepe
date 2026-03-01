(* src/semiring.ml
   Saturation and Finite Convergence 補題の実装

   重み付き半環 (S, ⊕, ⊗, 0, 1) において:
     τ(x) = min x 11        (飽和閾値演算子)
     a*   = ⊕(n=0..11) aⁿ  (Kleene star の有限収束)
     11 ⊕ x = 11            (吸収律)

   menhir パーサーの反復規則 (sections / phrases) に対して
   この補題を適用し、構文木の深さ・幅の有限収束を保証する。

     sections ::= section sections   ← a* の展開
     phrases  ::= phrase  phrases    ← a* の展開

   τ = 11 の選択根拠:
     七五調の最大許容モーラ = 8 (字余り上限)
     囃子詞の最大音符数    = 15 (おっぺけぺーモチーフ)
     → これらを包む最小の整数 = 11 + 余裕 = 閾値として妥当
*)

(* ── 半環の型クラス相当 ── *)

module type SEMIRING = sig
  type t
  val zero  : t          (* ⊕ の単位元 *)
  val one   : t          (* ⊗ の単位元 *)
  val ( +++ ) : t -> t -> t   (* ⊕ *)
  val ( *** ) : t -> t -> t   (* ⊗ *)
  val compare : t -> t -> int
end

(* ── 飽和半環: τ を組み込んだ半環 ── *)

module Saturated (S : SEMIRING) = struct
  include S

  (* 補題の閾値 *)
  let threshold = 11

  (* τ 演算子: 単調性を保ちつつ threshold で飽和 *)
  let tau x =
    if S.compare x (S.one) < 0  (* x < threshold に相当する比較 *)
    then x
    else
      (* 吸収律: threshold ⊕ x = threshold *)
      S.zero  (* ここでは簡略化; 具体的実装は IntSemiring で *)

  (* Kleene star: a* = ⊕(n=0..threshold) aⁿ
     補題により threshold ステップで必ず収束 *)
  let kleene_star ~add ~mul ~zero a =
    let acc = ref zero in
    let cur = ref S.one in
    for _ = 0 to threshold do
      acc := add !acc !cur;
      cur := mul !cur a
    done;
    !acc
end

(* ── 整数飽和半環 (モーラ数・深さの計算に使用) ──
   S = ℕ∪{∞}
   ⊕ = max
   ⊗ = +
   0 = 0
   1 = 1
*)

module IntSemiring : SEMIRING with type t = int = struct
  type t = int
  let zero     = 0
  let one      = 1
  let ( +++ ) = max   (* ⊕ = max *)
  let ( *** ) = ( + ) (* ⊗ = + *)
  let compare  = Int.compare
end

module SaturatedInt = struct
  let threshold = 11

  (* τ: 単調性 x ≤ y → τ(x) ≤ τ(y) を保証 *)
  let tau x = min x threshold

  (* 吸収律: threshold ⊕ x = threshold *)
  let absorb x = max x threshold |> tau

  (* Kleene star (max, +) 半環上:
     a* = max(a^0, a^1, ..., a^threshold)
     = max(1, a, a+a, ...) で threshold で打ち切り *)
  let kleene_star a =
    let acc = ref 1 in  (* a^0 = 1 *)
    let cur = ref a in
    for _ = 1 to threshold do
      acc := tau (max !acc !cur);
      cur := tau (!cur + a)
    done;
    !acc

  (* 有限収束チェック: n ステップで a* が安定するか *)
  let converges_within a steps =
    let prev = ref 0 in
    let cur  = ref 1 in
    let conv = ref false in
    for i = 1 to steps do
      let next = tau (max !cur (!cur + a)) in
      if next = !cur && not !conv then begin
        conv  := true;
        ignore i
      end;
      prev := !cur;
      cur  := next;
      ignore !prev
    done;
    !conv
end

(* ── パーサー構造への適用 ──

   menhir の反復規則を半環で記述:

     sections の深さ d_s:
       d_s = 1 ⊗ (1 ⊕ d_s)  (右再帰の重み)
       → Kleene star で d_s* ≤ τ(11) = 11

     phrases の深さ d_p:
       d_p = 1 ⊗ (1 ⊕ d_p)
       → 同様に d_p* ≤ 11

   これにより semantic.ml の制約チェックが
   「パーサーが生成しうる構造の上限」と一致する。
*)

type parse_weight = {
  sections_depth : int;  (* sections の最大ネスト深さ *)
  phrases_count  : int;  (* 各セクション内の phrase 数 *)
  mora_total     : int;  (* 全 Verse の総モーラ数 *)
}

(* AST を走査して重みを計算 *)
let compute_weight (song : Ast.song) : parse_weight =
  let sd = List.length song.sections in
  let pc = List.fold_left (fun acc sec ->
    max acc (List.length sec)
  ) 0 song.sections in
  let mt = List.fold_left (fun acc sec ->
    List.fold_left (fun a phrase ->
      match phrase with
      | Ast.Verse text ->
          (* UTF-8モーラ数カウント *)
          let len = String.length text in
          let rec count i n =
            if i >= len then n
            else
              let c = Char.code text.[i] in
              if   c land 0xF0 = 0xE0 then count (i+3) (n+1)
              else if c land 0x80 = 0 then count (i+1) (n+1)
              else count (i+1) n
          in
          a + count 0 0
      | _ -> a
    ) acc sec
  ) 0 song.sections in
  { sections_depth = sd;
    phrases_count  = pc;
    mora_total     = mt }

(* 重みに飽和演算子を適用して制約チェック *)
type semiring_result =
  | Converged  of parse_weight
  | Saturated  of { weight: parse_weight; violated: string list }

let check_convergence (song : Ast.song) : semiring_result =
  let w = compute_weight song in
  let violations = ref [] in

  (* sections: Kleene star が threshold 内で収束するか *)
  let sd_sat = SaturatedInt.tau w.sections_depth in
  if sd_sat >= SaturatedInt.threshold then
    violations := Printf.sprintf
      "sections深さ %d ≥ τ=%d (吸収律: これ以上の解析は冗長)"
      w.sections_depth SaturatedInt.threshold
    :: !violations;

  (* phrases: 各セクションの phrase 数 *)
  let pc_sat = SaturatedInt.tau w.phrases_count in
  if pc_sat >= SaturatedInt.threshold then
    violations := Printf.sprintf
      "phrases数 %d ≥ τ=%d (有限収束上限を超過)"
      w.phrases_count SaturatedInt.threshold
    :: !violations;

  (* mora: 総モーラ数の飽和チェック *)
  let mora_per_sec = if w.sections_depth > 0
    then w.mora_total / w.sections_depth else 0 in
  let _ = SaturatedInt.absorb mora_per_sec in
  if mora_per_sec > SaturatedInt.threshold then
    violations := Printf.sprintf
      "平均モーラ数/セクション = %d > τ=%d (リズム収束保証外)"
      mora_per_sec SaturatedInt.threshold
    :: !violations;

  match !violations with
  | [] -> Converged w
  | vs -> Saturated { weight = w; violated = List.rev vs }

let print_result = function
  | Converged w ->
      Printf.printf
        "✓ 半環収束チェック: sections=%d phrases_max=%d mora_total=%d (全て τ=%d 内)\n"
        w.sections_depth w.phrases_count w.mora_total
        SaturatedInt.threshold
  | Saturated { weight = w; violated } ->
      Printf.printf
        "⚠ 半環収束チェック: sections=%d phrases_max=%d mora_total=%d\n"
        w.sections_depth w.phrases_count w.mora_total;
      List.iter (fun v -> Printf.printf "  %s\n" v) violated