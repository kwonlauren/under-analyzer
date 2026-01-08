module Exp = struct
  type id = string
  type bop = Plus | Minus | Times | Lt

  type t =
    | Int of int
    | Bop of bop * t * t
    | Var of id
    | Read_int

  let string_of_bop : bop -> string = function
    | Plus -> "+"
    | Minus -> "-"
    | Times -> "*"
    | Lt -> "<"

  let rec string_of_t : t -> string = function
    | Var id -> id
    | Int n -> string_of_int n
    | Bop (op, e1, e2) ->
        Printf.sprintf "(%s %s %s)" (string_of_t e1) (string_of_bop op)
          (string_of_t e2)
    | Read_int -> "readInt"
end

module Cmd = struct
  type id = string
  type lbl = int

  module Raw = struct
    type t =
      | Skip
      | RAssign of id * Exp.t
      | RSeq of t * t
      | RCond of Exp.t * t * t
      | RWhile of Exp.t * t
  end

  type t = { lbl : lbl; cmd : cmd_t }

  and cmd_t =
    | Skip
    | Assign of id * Exp.t
    | Seq of t * t
    | Cond of Exp.t * t * t
    | While of Exp.t * t

  let label (r : Raw.t) : t =
    let k = ref (-1) in
    let fresh () =
      incr k;
      !k
    in
    let rec go = function
      | Raw.Skip ->
          let l = fresh () in
          { lbl = l; cmd = Skip }
      | Raw.RAssign (x, e) -> { lbl = fresh (); cmd = Assign (x, e) }
      | Raw.RSeq (c1, c2) ->
          let l = fresh () in
          let l1 = go c1 and l2 = go c2 in
          { lbl = l; cmd = Seq (l1, l2) }
      | Raw.RCond (e, c1, c2) ->
          let l = fresh () in
          let l1 = go c1 and l2 = go c2 in
          { lbl = l; cmd = Cond (e, l1, l2) }
      | Raw.RWhile (e, c1) ->
          let l = fresh () in
          let l1 = go c1 in
          { lbl = l; cmd = While (e, l1) }
    in
    go r

  let rec string_of_t ?(indent = 0) (cmd : t) : string =
    let ind = String.make (2 * indent) ' ' in
    match cmd.cmd with
    | Assign (x, e) ->
        Printf.sprintf "%s[%d]%s := %s" ind cmd.lbl x (Exp.string_of_t e)
    | Skip ->
        Printf.sprintf "%s[%d]skip" ind cmd.lbl
    | Seq (c1, c2) ->
        Printf.sprintf "%s;[%d]\n%s" (string_of_t ~indent c1) cmd.lbl
          (string_of_t ~indent c2)
    | Cond (e, c1, c2) ->
        Printf.sprintf "%s[%d]if %s then\n%s\n%selse\n%s" ind cmd.lbl
          (Exp.string_of_t e)
          (string_of_t ~indent:(indent + 1) c1)
          ind
          (string_of_t ~indent:(indent + 1) c2)
    | While (e, c) ->
        Printf.sprintf "%s[%d]while %s\n%s" ind cmd.lbl (Exp.string_of_t e)
          (string_of_t ~indent:(indent + 1) c)
end
