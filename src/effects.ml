open Effect
open Effect.Deep

type _ Effect.t += Report : string -> unit t

let report msg = perform (Report msg)

let run f =
  let rec loop g =
    match_with g ()
      {
        retc = (fun v -> v);
        exnc = (fun e -> raise e);
        effc =
          (fun (type a) (eff : a Effect.t) ->
             match eff with
             | Report msg ->
                 Some
                   (fun (k : (a, _) continuation) ->
                     print_endline msg;
                     loop (fun () -> continue k ()))
             | _ -> None);
      }
  in
  loop f

let emit_semiring_result = function
  | Semiring.Converged w ->
      report
        (Printf.sprintf
           "✓ 半環収束チェック: sections=%d phrases_max=%d mora_total=%d (全て τ=%d 内)"
           w.Semiring.sections_depth
           w.Semiring.phrases_count
           w.Semiring.mora_total
           Semiring.SaturatedInt.threshold)
  | Semiring.Saturated { weight = w; violated } ->
      report
        (Printf.sprintf
           "⚠ 半環収束チェック: sections=%d phrases_max=%d mora_total=%d"
           w.Semiring.sections_depth
           w.Semiring.phrases_count
           w.Semiring.mora_total);
      List.iter (fun v -> report ("  " ^ v)) violated

let emit_semantic_result = function
  | Semantic.Ok ->
      report "✓ Ryo制約チェック: 音域・リズム整合性OK"
  | Semantic.Errors es ->
      report (Printf.sprintf "✗ Ryo制約チェック: %d件" (List.length es));
      List.iter (fun e -> report ("  " ^ Semantic.pp_error e)) es