open Syntax
open Dom

exception Type_error of string

(* Mem# = Loc -> Itv *)
(* am이 확실히 다 나오는 상황에서 exp 실행하면 itv 다 나온다 *)
let rec antp_exp_itv (am: AMem_Itv.t) : Exp.t -> Itv.t = function
  | Var x -> AMem_Itv.find_loc x am
  | Int n -> Itv.of_singleton n
  | Bop (op, e1, e2) ->
      let itv1 = antp_exp_itv am e1 in
      let itv2 = antp_exp_itv am e2 in
      Itv.bop_itv op itv1 itv2
  | Read_int ->
      Itv.top


(* Mem# = Set of Memories *)
let safe_find_loc x m =
  try Loc.Map.find x m
  with Not_found ->
    Printf.printf "[DEBUG] Loc.Map.find: key '%s' not found\n%!" x;
    raise Not_found

let safe_find_prog p sem =
  try ProgPoint.Map.find p sem
  with Not_found ->
    Printf.printf "[DEBUG] ProgPoint.Map.find: key not found at %s\n%!"
      (ProgPoint.string_of_t p);
    raise Not_found

let rec antp_exp_set (m : Mem.t) : Exp.t -> Value.Set.t = function
  | Var x -> Value.Set.singleton (safe_find_loc x m)
  | Int i -> Value.Set.singleton (Int i)
  | Bop (op, e1, e2) ->
      let v1 = antp_exp_set m e1 in
      let v2 = antp_exp_set m e2 in
      Value.Set.fold
        (fun val1 acc ->
          Value.Set.fold
            (fun val2 acc2 ->
              match (val1, val2) with
              | Int i1, Int i2 ->
                  let result =
                    match op with
                    | Lt -> Value.Int (if i1 < i2 then 1 else 0)
                    | Plus -> Value.Int (i1 + i2)
                    | Minus -> Value.Int (i1 - i2)
                    | Times -> Value.Int (i1 * i2)
                  in
                  Value.Set.add result acc2)
            v2 acc)
        v1 Value.Set.empty
  | Read_int ->
      let values = List.init 2 (fun _ -> Dom.Value.Int (Random.int 1000)) in
      Value.Set.of_list (Int 0 :: values)

let filter_true (e : Exp.t) (am : AMem_Set.t) : AMem_Set.t =
  AMem_Set.fold
    (fun m acc ->
      let vs = antp_exp_set m e in
      let any_true =
        Value.Set.exists (function Value.Int n -> n <> 0 | _ -> false) vs
      in
      if any_true then AMem_Set.add m acc else acc)
    am AMem_Set.empty

let filter_false (e : Exp.t) (am : AMem_Set.t) : AMem_Set.t =
  AMem_Set.fold
    (fun m acc ->
      let vs = antp_exp_set m e in
      let any_false =
        Value.Set.exists (function Value.Int n -> n = 0 | _ -> false) vs
      in
      if any_false then AMem_Set.add m acc else acc)
    am AMem_Set.empty

let rec astep (asem : ASem_Set.t) (c : Cmd.t) : ASem_Set.t =
  match c.cmd with
  | Skip ->
      let am = safe_find_prog (Pre c.lbl) asem in
      ASem_Set.add_join (Post c.lbl) am asem
  | Assign (x, e) -> (* only when AMem is set of Mems *)
      let am = safe_find_prog (Pre c.lbl) asem in
      let am' =
        AMem_Set.fold
          (fun m acc ->
            let vs = antp_exp_set m e in
            Value.Set.fold
              (fun v acc' ->
                let a = Loc.Map.add x v m in
                AMem_Set.add a acc')
              vs acc)
          am AMem_Set.empty
      in
      ASem_Set.add_join (Post c.lbl) am' asem
  | Seq (c1, c2) ->
      let am = safe_find_prog (Pre c.lbl) asem in
      let asem1 = ASem_Set.add_join (Pre c1.lbl) am asem in
      let asem1' = astep asem1 c1 in
      let am1' = safe_find_prog (Post c1.lbl) asem1' in
      let asem2 = ASem_Set.add_join (Pre c2.lbl) am1' asem1' in
      let asem2' = astep asem2 c2 in
      let am2' = safe_find_prog (Post c2.lbl) asem2' in
      ASem_Set.add_join (Post c.lbl) am2' asem2'
  | Cond (e, c1, c2) ->
      let am = safe_find_prog (Pre c.lbl) asem in
      let am_true = filter_true e am in
      let am_false = filter_false e am in
      let asem1 = ASem_Set.add_join (Pre c1.lbl) am_true asem in
      let asem1' = astep asem1 c1 in
      let am1' = safe_find_prog (Post c1.lbl) asem1' in
      let asem2 = ASem_Set.add_join (Pre c2.lbl) am_false asem1' in
      let asem2' = astep asem2 c2 in
      let am2' = safe_find_prog (Post c2.lbl) asem2' in
      ASem_Set.add_join (Post c.lbl) (AMem_Set.join am1' am2') asem2'
  | While (e, c1) ->
      let am = safe_find_prog (Pre c.lbl) asem in
      let am_true = filter_true e am in
      let am_false = filter_false e am in
      let asem' = ASem_Set.add_join (Post c.lbl) am_false asem in
      let asem1 = ASem_Set.add_join (Pre c1.lbl) am_true asem' in
      let asem1' = astep asem1 c1 in
      let am1' = safe_find_prog (Post c1.lbl) asem1' in
      let asem1'' = ASem_Set.add_join (Pre c.lbl) am1' asem1' in
      asem1''

let antp_cmd (c : Cmd.t) : ASem_Set.t =
  let init_mem = AMem_Set.add Loc.Map.empty AMem_Set.empty in
  let asem = ASem_Set.add_join (Pre c.lbl) init_mem ASem_Set.empty in
  let rec repeat_step n asem c =
    if n <= 0 then asem
    else
      let asem' = astep asem c in
      repeat_step (n - 1) asem' c
  in
  repeat_step 10 asem c
  