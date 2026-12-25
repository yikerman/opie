open Ast

(* environment + \lambda x.e *)
type value = VClosure of value Env.t * name * expr

let rec eval expr env =
  match expr with
  (* replace var with looked-up value in env *)
  | Var n ->
      begin match Env.lookup n env with
      | Some v -> Ok v
      | None ->
          let (Name s) = n in
          Error ("Unbound variable: " ^ s)
      end
  (* for lambda pack env into closure *)
  | Lambda (x, body) -> Ok (VClosure (env, x, body))
  (* eval operator and operand then apply *)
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
