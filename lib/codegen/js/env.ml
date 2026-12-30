module J = Ast
module Scope = Data.Name.Map

type t = {
  scope : string Scope.t;
  local_arities : Optimized.Type.arity Scope.t;
  names : Names.t;
  instances : Instances.t;
  forms : Forms.t option;
  declared : Optimized.Declaration.t Scope.t;
  summaries : After_typed.Reads.summaries Lazy.t;
}


let temp env = Names.temp env.names

let bind_one env src =
  let js = Names.fresh env.names (Names.of_name src) in
  ( {
      env with
      scope = Scope.add src js env.scope;
      local_arities = Scope.remove src env.local_arities;
    },
    js )

let with_local_arity env src arity =
  { env with local_arities = Scope.add src arity env.local_arities }

let jid_env env src =
  match Scope.find_opt src env.scope with
  | Some js -> J.Identifier js
  | None -> Names.expression_of src


let declared_arity env name =
  if Scope.mem name env.scope then None else Names.arity_of env.names name

let call_arity env name =
  if Scope.mem name env.scope then Scope.find_opt name env.local_arities
  else Option.map (fun n -> Optimized.Type.Exactly n) (Names.arity_of env.names name)

let bind_binds env binds =
  let env, rev =
    List.fold_left
      (fun (env, acc) (src, occ) ->
        let env, js = bind_one env src in
        (env, J.ConstDecl { name = js; init = occ } :: acc))
      (env, []) binds
  in
  (env, List.rev rev)

let bind_params env names =
  let env, rev =
    List.fold_left
      (fun (env, acc) src ->
        let env, js = bind_one env src in
        (env, js :: acc))
      (env, []) names
  in
  (env, List.rev rev)

