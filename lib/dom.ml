open Syntax

(* Concrete Domains *)

module Loc = struct
  type t = Exp.id

  module Map = Map.Make (struct
    type nonrec t = t

    let compare = String.compare
  end)

  let compare = compare
  let string_of_t x : t = x
end

module Value = struct
  type t = Int of int

  module Set = struct
    include Set.Make (struct
      type nonrec t = t

      let compare = compare
    end)
  end

  let compare v1 v2 =
    match (v1, v2) with
    | Int n1, Int n2 -> Int.compare n1 n2

  let string_of_t = function Int n -> string_of_int n
end

module Mem = struct
  type t = Value.t Loc.Map.t

  let empty : t = Loc.Map.empty

  let string_of_t mem =
    let f k v (acc, first) =
      let semicolon = if first then "" else "; " in
      (acc ^ semicolon ^ k ^ " ↦ " ^ Value.string_of_t v, false)
    in
    fst (Loc.Map.fold f mem ("[", true)) ^ "]"

  module Set = struct
    include Set.Make (struct
      type nonrec t = t

      let compare = Loc.Map.compare Value.compare
    end)

    let string_of_t ms =
      let f v (acc, first) =
        let comma = if first then "\n " else ",\n " in
        (acc ^ comma ^ string_of_t v, false)
      in
      let ret, first = fold f ms ("{", true) in
      if first then ret ^ "}" else ret ^ "\n}"
  end
end

module ProgPoint = struct
  type t = Pre of Cmd.lbl | Post of Cmd.lbl

  module Map = Map.Make (struct
    type nonrec t = t

    let compare p1 p2 =
      match (p1, p2) with
      | Pre l1, Pre l2 -> Int.compare l1 l2
      | Post l1, Post l2 -> Int.compare l1 l2
      | Pre _, Post _ -> -1
      | Post _, Pre _ -> 1
  end)

  let string_of_t = function
    | Pre l -> "Pre(" ^ string_of_int l ^ ")"
    | Post l -> "Post(" ^ string_of_int l ^ ")"
end

module Sem = struct
  type t = Mem.t ProgPoint.Map.t

  let empty : t = ProgPoint.Map.empty

  let string_of_t sem =
    let f k v (acc, first) =
      let sep = if first then "" else "\n " in
      (acc ^ sep ^ ProgPoint.string_of_t k ^ " ↦ " ^ Mem.string_of_t v, false)
    in
    fst (ProgPoint.Map.fold f sem ("[", true)) ^ "]"
end

(* Abstract Domains *)

(* Mem# = Loc -> Itv *)

module Itv = struct
  module Bound = struct
    type t = Z of int | P_inf | N_inf
    let string_of_t = function
      | Z n -> string_of_int n
      | P_inf -> "+∞"
      | N_inf -> "-∞"

    let min b1 b2 =
      match (b1, b2) with
      | N_inf, _ | _, N_inf -> N_inf
      | P_inf, x | x, P_inf -> x
      | Z n1, Z n2 -> Z (Int.min n1 n2)

    let max b1 b2 =
      match (b1, b2) with
      | P_inf, _ | _, P_inf -> P_inf
      | N_inf, x | x, N_inf -> x
      | Z n1, Z n2 -> Z (Int.max n1 n2)
  end

  type t = Bot | Itv of Bound.t * Bound.t

  let top = Itv (Bound.N_inf, Bound.P_inf)

  let join itv1 itv2 =
    match (itv1, itv2) with
    | Bot, x | x, Bot -> x
    | Itv (l1, u1), Itv (l2, u2) ->
        Itv (Bound.min l1 l2, Bound.max u1 u2)

  let under_of_set (s : Value.Set.t) : t =
    if Value.Set.is_empty s then Bot
    else
      let f v (l_opt, u_opt) =
        match v with
        | Value.Int n ->
            let l =
              match l_opt with None -> Bound.Z n | Some (Bound.Z m) -> Bound.Z (Int.min n m) | Some b -> b
            in
            let u =
              match u_opt with None -> Bound.Z n | Some (Bound.Z m) -> Bound.Z (Int.max n m) | Some b -> b
            in
            (Some l, Some u)
      in
      let l_final, u_final =
        Value.Set.fold f s (None, None)
      in
      match (l_final, u_final) with
      | Some l, Some u -> Itv (l, u)
      | _ -> Bot

  let of_singleton (n : int) : t =
    Itv (Bound.Z n, Bound.Z n)

  let bop_itv (op : Exp.bop) (itv1 : t) (itv2 : t) : t =
    match (itv1, itv2) with
    | Bot, _ | _, Bot -> Bot
    | Itv (l1, u1), Itv (l2, u2) ->
        match op with
        | Exp.Plus ->
            let l = 
              match (l1, l2) with
              | Bound.Z n1, Bound.Z n2 -> Bound.Z (n1 + n2)
              | N_inf, _ | _, N_inf -> N_inf
              | P_inf, _ | _, P_inf -> P_inf (* P_inf shouldn't be lower bound *)
            in
            let u = 
              match (u1, u2) with
              | Bound.Z n1, Bound.Z n2 -> Bound.Z (n1 + n2)
              | P_inf, _ | _, P_inf -> P_inf
              | N_inf, _ | _, N_inf -> N_inf (* N_inf shouldn't be upper bound *)
            in
            Itv (l, u)
        | Exp.Minus ->
            let l = 
              match (l1, u2) with
              | Bound.Z n1, Bound.Z n2 -> Bound.Z (n1 - n2)
              | N_inf, _ | _, P_inf -> N_inf
              | P_inf, _ | _, N_inf -> P_inf
            in
            let u = 
              match (u1, l2) with
              | Bound.Z n1, Bound.Z n2 -> Bound.Z (n1 - n2)
              | P_inf, _ | _, N_inf -> P_inf
              | N_inf, _ | _, P_inf -> N_inf
            in
            Itv (l, u)
        | Exp.Times -> (* Simple implementation. Very hard to get right *)
            Bot
        | Exp.Lt ->
            let can_lt = 
              match (l1, u2) with
              | Bound.Z n1, Bound.Z n2 -> n1 < n2
              | P_inf, _ | _, N_inf -> false
              | N_inf, _ -> true
              | _, P_inf -> true
            in
            let can_ge = 
              match (u1, l2) with
              | Bound.Z n1, Bound.Z n2 -> n1 >= n2
              | N_inf, _ | _, P_inf -> false
              | P_inf, _ -> true
              | _, N_inf -> true
            in
            if can_lt && can_ge then Itv (Bound.Z 0, Bound.Z 1)
            else if can_lt then Itv (Bound.Z 1, Bound.Z 1)
            else if can_ge then Itv (Bound.Z 0, Bound.Z 0)
            else Bot

  let string_of_t = function
    | Bot -> "⊥"
    | Itv (b1, b2) ->
        "[" ^ Bound.string_of_t b1 ^ ", " ^ Bound.string_of_t b2 ^ "]"

end

module AMem_Itv = struct
  type t = Itv.t Loc.Map.t
  let find_loc (x : Loc.t) (am : t) : Itv.t =
    try Loc.Map.find x am with Not_found -> Itv.Bot
end



(* Mem# = Set of Memories *)

module AMem_Set = struct
  type t = Mem.Set.t

  let fold = Mem.Set.fold
  let map = Mem.Set.map
  let empty : t = Mem.Set.empty
  let add x s = if Mem.Set.cardinal s < 10 then Mem.Set.add x s else s

  let join (a : t) (b : t) : t =
    if Mem.Set.cardinal a >= 10 then a
    else
      Mem.Set.fold
        (fun m acc ->
          if Mem.Set.cardinal acc < 10 then Mem.Set.add m acc else acc)
        b a
end

module ASem_Set = struct
  type t = AMem_Set.t ProgPoint.Map.t

  let empty : t = ProgPoint.Map.empty

  let add_join (p : ProgPoint.t) (amem : AMem_Set.t) (asem : t) : t =
    let amem_orig =
      match ProgPoint.Map.find_opt p asem with
      | Some x -> x
      | None -> AMem_Set.empty
    in
    let joined = AMem_Set.join amem_orig amem in
    ProgPoint.Map.add p joined asem

  let string_of_t asem =
    let f k v (acc, first) =
      let sep = if first then "" else "\n " in
      ( acc ^ sep ^ ProgPoint.string_of_t k ^ " ↦ " ^ Mem.Set.string_of_t v,
        false )
    in
    fst (ProgPoint.Map.fold f asem ("[", true)) ^ "]"
end
