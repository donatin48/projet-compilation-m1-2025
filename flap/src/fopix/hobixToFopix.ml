(** This module implements a compiler from Hobix to Fopix. *)

(** As in any module that implements {!Compilers.Compiler}, the source
    language and the target language must be specified. *)

module Source = Hobix
module S = Source.AST
module Target = Fopix
module T = Target.AST

(**

   The translation from Hobix to Fopix turns anonymous
   lambda-abstractions into toplevel functions and applications into
   function calls. In other words, it translates a high-level language
   (like OCaml) into a first order language (like C).

   To do so, we follow the closure conversion technique.

   The idea is to make explicit the construction of closures, which
   represent functions as first-class objects. A closure is a block
   that contains a code pointer to a toplevel function [f] followed by all
   the values needed to execute the body of [f]. For instance, consider
   the following OCaml code:

   let f =
     let x = 6 * 7 in
     let z = x + 1 in
     fun y -> x + y * z

   The values needed to execute the function "fun y -> x + y * z" are
   its free variables "x" and "z". The same program with explicit usage
   of closure can be written like this:

   let g y env = env[1] + y * env[2]
   let f =
      let x = 6 * 7 in
      let z = x + 1 in
      [| g; x; z |]

   (in an imaginary OCaml in which arrays are untyped.)

   Once closures are explicited, there are no more anonymous functions!

   But, wait, how to we call such a function? Let us see that on an
   example:

   let f = ... (* As in the previous example *)
   let u = f 0

   The application "f 0" must be turned into an expression in which
   "f" is a closure and the call to "f" is replaced to a call to "g"
   with the proper arguments. The argument "y" of "g" is known from
   the application: it is "0". Now, where is "env"? Easy! It is the
   closure itself! We get:

   let g y env = env[1] + y * env[2]
   let f =
      let x = 6 * 7 in
      let z = x + 1 in
      [| g; x; z |]
   let u = f[0] 0 f

   (Remark: Did you notice that this form of "auto-application" is
   very similar to the way "this" is defined in object-oriented
   programming languages?)

*)

(**
   Helpers functions.
*)

let error pos msg =
  Error.error "compilation" pos msg

let make_fresh_variable =
  let r = ref 0 in
  fun () -> incr r; T.Id (Printf.sprintf "_%d" !r)


let make_fresh_function_identifier =
  let r = ref 0 in
  fun () -> incr r; T.FunId (Printf.sprintf "_%d" !r)

let define e f =
  let x = make_fresh_variable () in
  T.Define (x, e, f x)

let rec defines ds e =
  match ds with
    | [] ->
      e
    | (x, d) :: ds ->
      T.Define (x, d, defines ds e)

let seq a b =
  define a (fun _ -> b)

let rec seqs = function
  | [] -> assert false
  | [x] -> x
  | x :: xs -> seq x (seqs xs)

let allocate_block e =
  T.(FunCall (FunId "allocate_block", [e]))

let write_block e i v =
  T.(FunCall (FunId "write_block", [e; i; v]))

let read_block e i =
  T.(FunCall (FunId "read_block", [e; i]))

let lint i =
  T.(Literal (LInt (Int64.of_int i)))


(** [free_variables e] returns the list of free variables that
     occur in [e].*)
let free_variables =
  let module M =
    Set.Make (struct type t = S.identifier let compare = compare end)
  in
  let rec unions f = function
    | [] -> M.empty
    | [s] -> f s
    | s :: xs -> M.union (f s) (unions f xs)
  in
  let rec fvs = function
    | S.Literal _ ->
       M.empty
    | S.Variable x ->
       M.singleton x
    | S.While (cond, e) ->
       unions fvs [cond; e]
    | S.Define (vd, a) ->
      begin
        match vd with
          | S.SimpleValue (x, e) ->
             M.remove x (unions fvs [e; a])
          | S.RecFunctions r ->
              let xs = List.map fst r in
              let body = unions fvs (a :: List.map snd r) in
              List.fold_left (fun acc x -> M.remove x acc) body xs
      end
    | S.ReadBlock (a, b) ->
       unions fvs [a; b]
    | S.Apply (a, b) ->
       unions fvs (a :: b)
    | S.WriteBlock (a, b, c) | S.IfThenElse (a, b, c) ->
       unions fvs [a; b; c]
    | S.AllocateBlock a ->
       fvs a
    | S.Fun (xs, e) ->
      List.fold_left (fun acc x -> M.remove x acc) (fvs e) xs
    | S.Switch (a, b, c) ->
       let c = match c with None -> [] | Some c -> [c] in
       unions fvs (a :: ExtStd.Array.present_to_list b @ c)
  in
  fun e -> M.elements (fvs e)

(**

    A closure compilation environment relates an identifier to the way
    it is accessed in the compiled version of the function's
    body.

    Indeed, consider the following example. Imagine that the following
    function is to be compiled:

    fun x -> x + y

    In that case, the closure compilation environment will contain:

    x -> x
    y -> "the code that extract the value of y from the closure environment"

    Indeed, "x" is a local variable that can be accessed directly in
    the compiled version of this function's body whereas "y" is a free
    variable whose value must be retrieved from the closure's
    environment.

*)
type environment = {
    vars : (HobixAST.identifier, FopixAST.expression) Dict.t;
    externals : (HobixAST.identifier, int) Dict.t;
}

let initial_environment () =
  { vars = Dict.empty; externals = Dict.empty }

let bind_external id n env =
  { env with externals = Dict.insert id n env.externals }

let default_externals = [
  ("+", 2); ("`+`", 2);
  ("-", 2); ("`-`", 2);
  ("*", 2); ("`*`", 2);
  ("/", 2); ("`/`", 2);
  ("`=?`", 2); ("`<?`", 2); ("`>?`", 2);
  ("`>=?`", 2); ("`<=?`", 2);
  ("`||`", 2); ("`&&`", 2);
  ("print_int", 1); ("print_string", 1);
  ("equal_string", 2); ("equal_char", 2);
  ("true", 0); ("false", 0); ("nothing", 0);
]

let initial_environment () =
  List.fold_left
    (fun env (name, arity) -> bind_external (HobixAST.Id name) arity env)
    { vars = Dict.empty; externals = Dict.empty }
    default_externals
let is_external id env =
  Dict.lookup id env.externals <> None

let reset_vars env =
   { env with vars = Dict.empty }

(** Precondition: [is_external id env = true]. *)
let arity_of_external id env =
  match Dict.lookup id env.externals with
    | Some n -> n
    | None -> assert false (* By is_external. *)


(** [translate p env] turns an Hobix program [p] into a Fopix program
    using [env] to retrieve contextual information. *)
let translate (p : S.t) env =
  let rec program env defs =
    let env, defs = ExtStd.List.foldmap definition env defs in
    (List.flatten defs, env)
  and definition env = function
    | S.DeclareExtern (id, n) ->
       let env = bind_external id n env in
       (env, [T.ExternalFunction (function_identifier id, n)])
    | S.DefineValue vd ->
       (env, value_definition env vd)
  and value_definition env = function
    | S.SimpleValue (x, e) ->
       let fs, e = expression (reset_vars env) e in
       fs @ [T.DefineValue (identifier x, e)]
    | S.RecFunctions fdefs ->
       let fs, defs = define_recursive_functions fdefs in
       fs @ List.map (fun (x, e) -> T.DefineValue (x, e)) defs

  and define_recursive_functions rdefs =
    let names = List.map fst rdefs in
    let fresh_funs_id = List.map (fun _ -> make_fresh_function_identifier ()) rdefs in
    let fresh_variables = List.map (fun _ -> make_fresh_variable ()) rdefs in

    let translate_one (name, expr) f_id fresh_var =
      match expr with
      | S.Fun (params, body) ->
        (* variables libres du groupe en retirant les id déja présents *)
        let free_vars =
          free_variables expr
          |> List.filter (fun v -> not (List.exists ((=) v) names))
        in

        let param_bindings = bind_parameters params in
        let group_bindings =
          List.fold_left
            (fun d n -> Dict.insert n (T.Variable (identifier n)) d)
            param_bindings names
        in
        let free_bindings = bind_free_variables fresh_var free_vars group_bindings in
        let env_body = { env with vars = free_bindings } in
        let bfs, body' = expression env_body body in

        let fun_def =
          T.DefineFunction (f_id, List.map identifier params @ [fresh_var], body')
        in

        let fv_values =
          List.map
            (fun v ->
               match Dict.lookup v env.vars with
                 | Some e -> e
                 | None when is_external v env ->
                     T.Literal (T.LFun (function_identifier v))
                 | None -> T.Variable (identifier v))
            free_vars
        in
        let closure = allocate_closure f_id fv_values in
        (bfs @ [fun_def], (identifier name, closure))
      | _ ->
        failwith "define_recursive_functions need a function"
    in
    
    let fun_defs, value_defs =
      (* on zippe (id de fonction fraiche, param env) avec chaque def (name, expr) puis on translate *)
      List.map2
        (fun (name, expr) (f_id, fresh_var) ->
           translate_one (name, expr) f_id fresh_var)
        rdefs
        (List.combine fresh_funs_id fresh_variables)
      |> List.split
    in
    (List.concat fun_defs, value_defs)
       
  and bind_parameters params =
    List.fold_left
      (fun bindings param -> Dict.insert param (T.Variable (identifier param)) bindings)
      Dict.empty params

  and bind_free_variables new_var free_vars dict =
    let add_binding (offset, dict_bind) free_var_id =
      let captured_value = read_block (T.Variable new_var) (lint (offset + 1)) in
      (* pour chaque variable libre on insert un acces a un bloc *)
      (offset + 1, Dict.insert free_var_id captured_value dict_bind)
    in
    (* on commence a 0 *)
    let _, result = List.fold_left add_binding (0, dict) free_vars in
    result

  and allocate_closure f_id captured_values =
    let size = 1 + List.length captured_values in
    define (allocate_block (lint size)) (fun x ->
        let writes =
          write_block (T.Variable x) (lint 0) (T.Literal (T.LFun f_id)) ::
          List.mapi (fun i v -> write_block (T.Variable x) (lint (i + 1)) v)
            captured_values
        in
        seqs (writes @ [T.Variable x]))
  and expression env = function
    | S.Literal l ->
      [], T.Literal (literal l)
    | S.While (cond, e) ->
       let cfs, cond = expression env cond in
       let efs, e = expression env e in
       cfs @ efs, T.While (cond, e)
    | S.Variable x ->
      let xc =
        match Dict.lookup x env.vars with
          | None -> T.Variable (identifier x)
          | Some e -> e
      in
      ([], xc)
    | S.Define (vdef, a) ->
      begin
        match vdef with
          | S.SimpleValue (x, e) ->
            let efs, e = expression env e in
            let env = { env with
                        vars = Dict.insert x (T.Variable (identifier x)) env.vars }
            in
            let afs, a = expression env a in
            efs @ afs, T.Define (identifier x, e, a)
          | S.RecFunctions fdefs ->
            let fs, defs = define_recursive_functions fdefs in
            (* pour chaque fonction récursive on insère une variable dans l'environnement *)
            let env = { env with
                        vars = List.fold_left
                          (fun d (id, _) -> Dict.insert id (T.Variable (identifier id)) d)
                          env.vars fdefs }
            in
            let afs, a = expression env a in
            fs @ afs, defines defs a
      end
    | S.Apply (a, bs) ->
      let afs, a' = expression env a in
      let bfs, bs' = expressions env bs in
      (match a with
       | S.Variable x when is_external x env ->
          afs @ bfs, T.FunCall (function_identifier x, bs')
       | _ ->
          let call =
            define a' (fun closv ->
            let code_ptr = read_block (T.Variable closv) (lint 0) in
            T.UnknownFunCall (code_ptr, bs' @ [T.Variable closv]))
          in
          afs @ bfs, call)
    | S.IfThenElse (a, b, c) ->
      let afs, a = expression env a in
      let bfs, b = expression env b in
      let cfs, c = expression env c in
      afs @ bfs @ cfs, T.IfThenElse (a, b, c)

    | S.Fun (x, e) ->
      let f_id = make_fresh_function_identifier () in
      let fresh_var = make_fresh_variable () in
      let free_vars = free_variables (S.Fun (x, e)) in

      let dict_S_to_T = bind_parameters x in
      let free_variable_bindings = bind_free_variables fresh_var free_vars dict_S_to_T in

      let env_body = { env with vars = free_variable_bindings } in
      let bfs, body = expression env_body e in

      let fun_def =
        T.DefineFunction (f_id, (List.map identifier x) @ [fresh_var], body)
      in

      let fv_values =
        List.map
          (fun v ->
             match Dict.lookup v env.vars with
               | Some e -> e
               | None when is_external v env ->
                   T.Literal (T.LFun (function_identifier v))
               | None -> T.Variable (identifier v))
          free_vars
      in
      let closure = allocate_closure f_id fv_values in
      bfs @ [fun_def], closure
      
    | S.AllocateBlock a ->
      let afs, a = expression env a in
      (afs, allocate_block a)
    | S.WriteBlock (a, b, c) ->
      let afs, a = expression env a in
      let bfs, b = expression env b in
      let cfs, c = expression env c in
      afs @ bfs @ cfs,
      T.FunCall (T.FunId "write_block", [a; b; c])
    | S.ReadBlock (a, b) ->
      let afs, a = expression env a in
      let bfs, b = expression env b in
      afs @ bfs,
      T.FunCall (T.FunId "read_block", [a; b])
    | S.Switch (a, bs, default) ->
      let afs, a = expression env a in
      let bsfs, bs =
        ExtStd.List.foldmap (fun bs t ->
                    match ExtStd.Option.map (expression env) t with
                    | None -> (bs, None)
                    | Some (bs', t') -> (bs @ bs', Some t')
                  ) [] (Array.to_list bs)
      in
      let dfs, default = match default with
        | None -> [], None
        | Some e -> let bs, e = expression env e in bs, Some e
      in
      afs @ bsfs @ dfs,
      T.Switch (a, Array.of_list bs, default)


  and expressions env = function
    | [] ->
       [], []
    | e :: es ->
       let efs, es = expressions env es in
       let fs, e = expression env e in
       fs @ efs, e :: es

  and literal = function
    | S.LInt x -> T.LInt x
    | S.LString s -> T.LString s
    | S.LChar c -> T.LChar c

  and identifier (S.Id x) = T.Id x

  and function_identifier (S.Id x) = T.FunId x

  in
  program env p
