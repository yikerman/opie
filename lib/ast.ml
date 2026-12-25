type name = Name of string

(* ast: e ::= x
            | \lambda x.e
            | e e *)
type expr = Var of name | Lambda of name * expr | App of expr * expr

(* list of bindings *)
module Env = struct
  type 'a t = Env of (name * 'a) list

  let empty = Env []
  let map f (Env xs) = Env (List.map (fun (n, v) -> (n, f v)) xs)

  let rec lookup target (Env xs) =
    match xs with
    | [] -> None
    | (n, v) :: _ when n = target -> Some v
    | _ :: rest -> lookup target (Env rest)

  let extend n v (Env xs) = Env ((n, v) :: xs)
end

let ( let* ) = Result.bind
