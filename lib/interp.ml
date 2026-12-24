type name = Name of string

(* ast: e ::= x
            | \lambda x.e
            | e e *)
type expr =
  | Var of name
  | Lambda of name * expr
  | App of expr * expr

(* list of bindings *)
module Env = struct
  type 'a t = Env of (name * 'a) list

  let empty = Env []

  let map f (Env xs) =
    Env (List.map (fun (n, v) -> (n, f v)) xs)

  let rec lookup target (Env xs) =
    match xs with
    | [] -> None
    | (n, v) :: _ when n = target -> Some v
    | _ :: rest -> lookup target (Env rest)

  let extend n v (Env xs) =
    Env ((n, v) :: xs)
end

(* environment + \lambda x.e *)
type value = VClosure of value Env.t * name * expr

let ( let* ) = Result.bind

let rec eval expr env = 
  match expr with
  | Var n -> 
    begin match Env.lookup n env with
    | Some v -> Ok v
    | None -> let Name s = n in Error ("Unbound variable: " ^ s)
    end
  | Lambda (x, body) -> Ok (VClosure (env, x, body))
  | App (rator, rand) -> 
      let* f = eval rator env in
      let* a = eval rand env in
      do_apply f a
(* bind param to arg then eval body *)
and do_apply (VClosure (env, n, body)) arg = eval body (Env.extend n arg env)

let rec add_defs env = function
  | [] -> Ok env
  | (n, body) :: rest ->
      let* v = eval body env in
      add_defs (Env.extend n v env) rest 

let run_program defs expr =
  let* env = add_defs Env.empty defs in
  eval expr env
