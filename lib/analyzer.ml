open Syntax
open Dom

exception Type_error of string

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

let rec antp_exp (m : Mem.t) : Exp.t -> Value.Set.t = function
  | Var x -> Value.Set.singleton (safe_find_loc x m)
  | Int i -> Value.Set.singleton (Int i)
  | Bop (op, e1, e2) ->
      let v1 = antp_exp m e1 in
      let v2 = antp_exp m e2 in
      Value.Set.fold
        (fun val1 acc ->
          Value.Set.fold
            (fun val2 acc2 ->
              match (val1, val2) with
              | Loc l, _ | _, Loc l ->
                  raise (Type_error ("Integer expected but got location " ^ l))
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

and filter_true (e : Exp.t) (am : AMem.t) : AMem.t =
  AMem.fold
    (fun m acc ->
      let vs = antp_exp m e in
      let any_true =
        Value.Set.exists (function Value.Int n -> n <> 0 | _ -> false) vs
      in
      if any_true then AMem.add m acc else acc)
    am AMem.empty

and filter_false (e : Exp.t) (am : AMem.t) : AMem.t =
  AMem.fold
    (fun m acc ->
      let vs = antp_exp m e in
      let any_false =
        Value.Set.exists (function Value.Int n -> n = 0 | _ -> false) vs
      in
      if any_false then AMem.add m acc else acc)
    am AMem.empty

let rec astep (asem : ASem.t) (c : Cmd.t) : ASem.t =
  match c.cmd with
  | Skip ->
      let am = safe_find_prog (Pre c.lbl) asem in
      ASem.add_join (Post c.lbl) am asem
  | Assign (x, e) -> (* only when AMem is set of Mems *)
      let am = safe_find_prog (Pre c.lbl) asem in
      let am' =
        AMem.fold
          (fun m acc ->
            let vs = antp_exp m e in
            Value.Set.fold
              (fun v acc' ->
                let a = Loc.Map.add x v m in
                AMem.add a acc')
              vs acc)
          am AMem.empty
      in
      ASem.add_join (Post c.lbl) am' asem
  | Seq (c1, c2) ->
      let am = safe_find_prog (Pre c.lbl) asem in
      let asem1 = ASem.add_join (Pre c1.lbl) am asem in
      let asem1' = astep asem1 c1 in
      let am1' = safe_find_prog (Post c1.lbl) asem1' in
      let asem2 = ASem.add_join (Pre c2.lbl) am1' asem1' in
      let asem2' = astep asem2 c2 in
      let am2' = safe_find_prog (Post c2.lbl) asem2' in
      ASem.add_join (Post c.lbl) am2' asem2'
  | Cond (e, c1, c2) ->
      let am = safe_find_prog (Pre c.lbl) asem in
      let am_true = filter_true e am in
      let am_false = filter_false e am in
      let asem1 = ASem.add_join (Pre c1.lbl) am_true asem in
      let asem1' = astep asem1 c1 in
      let am1' = safe_find_prog (Post c1.lbl) asem1' in
      let asem2 = ASem.add_join (Pre c2.lbl) am_false asem1' in
      let asem2' = astep asem2 c2 in
      let am2' = safe_find_prog (Post c2.lbl) asem2' in
      ASem.add_join (Post c.lbl) (AMem.join am1' am2') asem2'
  | While (e, c1) ->
      let am = safe_find_prog (Pre c.lbl) asem in
      let am_true = filter_true e am in
      let am_false = filter_false e am in
      let asem' = ASem.add_join (Post c.lbl) am_false asem in
      let asem1 = ASem.add_join (Pre c1.lbl) am_true asem' in
      let asem1' = astep asem1 c1 in
      let am1' = safe_find_prog (Post c1.lbl) asem1' in
      let asem1'' = ASem.add_join (Pre c.lbl) am1' asem1' in
      asem1''

let antp_cmd (c : Cmd.t) : ASem.t =
  let init_mem =
    AMem.add (Loc.Map.add "init" (Dom.Value.Int 0) Loc.Map.empty) AMem.empty
  in
  let asem = ASem.add_join (Pre c.lbl) init_mem ASem.empty in
  let rec repeat_step n asem c =
    if n <= 0 then asem
    else
      let asem' = astep asem c in
      repeat_step (n - 1) asem' c
  in
  repeat_step 10 asem c
