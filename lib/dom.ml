open Syntax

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
  type t = Int of int | Loc of Loc.t

  module Set = struct
    include Set.Make (struct
      type nonrec t = t

      let compare = compare
    end)
  end

  let compare v1 v2 =
    match (v1, v2) with
    | Int n1, Int n2 -> Int.compare n1 n2
    | Loc a1, Loc a2 -> String.compare a1 a2
    | Int _, Loc _ -> -1 (* arbitrary choice *)
    | Loc _, Int _ -> 1 (* arbitrary choice *)

  let string_of_t = function Int n -> string_of_int n | Loc a -> a
end

module Mem = struct
  type t = Value.t Loc.Map.t

  let empty : t = Loc.Map.empty

  let string_of_t mem =
    let f k v (acc, first) =
      if k = "init" then (acc, first)
      else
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

module AMem = struct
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

module ASem = struct
  type t = AMem.t ProgPoint.Map.t

  let empty : t = ProgPoint.Map.empty

  let add_join (p : ProgPoint.t) (amem : AMem.t) (asem : t) : t =
    let amem_orig =
      match ProgPoint.Map.find_opt p asem with
      | Some x -> x
      | None -> AMem.empty
    in
    let joined = AMem.join amem_orig amem in
    ProgPoint.Map.add p joined asem

  let string_of_t asem =
    let f k v (acc, first) =
      let sep = if first then "" else "\n " in
      ( acc ^ sep ^ ProgPoint.string_of_t k ^ " ↦ " ^ Mem.Set.string_of_t v,
        false )
    in
    fst (ProgPoint.Map.fold f asem ("[", true)) ^ "]"
end
