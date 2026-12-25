open Ast

let next_name (Name s) = Name (s ^ "'")

let rec freshen used n =
  if List.mem n used then freshen used (next_name n) else n

(* form cannot be beta-reduced *)
type neutral = NVar of name | NApp of neutral * value

(* intermediate value, either closure or stuck *)
and value = VClosure of value Env.t * name * expr | VNeutral of neutral

let rec nbe_eval expr env =
  match expr with
  | Var n ->
      begin match Env.lookup n env with
      | Some v -> Ok v
      | None ->
          let (Name s) = n in
          Error ("Unbound variable: " ^ s)
      end
  | Lambda (x, body) -> Ok (VClosure (env, x, body))
  | App (rator, rand) ->
      let* f = nbe_eval rator env in
      let* a = nbe_eval rand env in
      nbe_apply f a

and nbe_apply v arg =
  match v with
  (* (known-closure arg) fill in env and continue *)
  | VClosure (env, n, body) -> nbe_eval body (Env.extend n arg env)
  (* (neu arg) is just (neu arg) *)
  | VNeutral neu -> Ok (VNeutral (NApp (neu, arg)))

let rec nbe_readback used expr =
  match expr with
  | VNeutral (NVar x) -> Ok (Var x)
  | VNeutral (NApp (f, arg)) ->
      let* rator = nbe_readback used (VNeutral f) in
      let* rand = nbe_readback used arg in
      Ok (App (rator, rand))
  | VClosure (_, x, _) as f ->
      let x' = freshen used x in
      let* body_val = nbe_apply f (VNeutral (NVar x')) in
      let* body_expr = nbe_readback (x' :: used) body_val in
      Ok (Lambda (x', body_expr))

let normalize expr =
  let* v = nbe_eval expr Env.empty in
  nbe_readback [] v
