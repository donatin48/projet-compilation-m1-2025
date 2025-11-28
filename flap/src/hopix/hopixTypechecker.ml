(** This module implements a bidirectional type checker for Hopix. *)

open HopixAST

(** Error messages *)

let invalid_instantiation pos given expected =
  HopixTypes.type_error pos (
      Printf.sprintf
        "Invalid number of types in instantiation: \
         %d given while %d were expected." given expected
    )

let check_equal_types pos ~expected ~given =
  if expected <> given
  then
    HopixTypes.(type_error pos
                  Printf.(sprintf
                            "Type mismatch.\nExpected:\n  %s\nGiven:\n  %s"
                            (string_of_aty expected)
                            (string_of_aty given)))

(** Linearity-checking code for patterns *)

let rec check_pattern_linearity
        : identifier list -> pattern Position.located -> identifier list
  = fun vars Position.{ value; position; } ->
    failwith "check_pattern_linearity"

(** Type-checking code *)

let check_type_scheme :
      HopixTypes.typing_environment ->
      Position.t ->
      HopixAST.type_scheme ->
      HopixTypes.aty_scheme * HopixTypes.typing_environment
  = fun env pos (ForallTy (ts, ty)) ->
    let val_var = List.map Position.value ts in
    let env' =
      HopixTypes.bind_type_variables pos env val_var
    in
    let aty = HopixTypes.internalize_ty env' ty in
    Scheme (val_var, aty), env'


let synth_literal : HopixAST.literal -> HopixTypes.aty = function
  | LInt _ -> HopixTypes.hint 
  | LString _ -> HopixTypes.hstring 
  | LChar _ -> HopixTypes.hchar  

let fresh_type_variable =
  let counter = ref 0 in
  fun () ->
    let id = !counter in
    incr counter;
    TId (Printf.sprintf "__ty%d" id)

let instantiate_scheme =
  fun env pos scheme ty ->
  let instantiate_with scheme args =
    try HopixTypes.instantiate_type_scheme scheme args with
    | HopixTypes.InvalidInstantiation { expected; given; } ->
      invalid_instantiation pos given expected
  in
  match ty with
  | Some tys ->
    let args = List.map (HopixTypes.internalize_ty env) tys in
    instantiate_with scheme args
  | None ->
    let HopixTypes.Scheme (ts, _) = scheme in
    let args = List.map (fun _ -> HopixTypes.ATyVar (fresh_type_variable ())) ts in
    instantiate_with scheme args

let rec check_pattern :
          HopixTypes.typing_environment ->
          HopixAST.pattern Position.located ->
          HopixTypes.aty ->
          HopixTypes.typing_environment
  = fun env Position.({ value = p; position = pos; } as pat) expected ->
  let bind_identifier env id ty =
    let name = Position.value id in
    HopixTypes.bind_value name (HopixTypes.monomorphic_type_scheme ty) env
  in
  let instantiate_scheme pos scheme args =
    try HopixTypes.instantiate_type_scheme scheme args with
    | HopixTypes.InvalidInstantiation { expected; given; } ->
       invalid_instantiation pos given expected
  in
  match p with
  | PVariable id ->
    bind_identifier env id expected

  | PWildcard ->
    env

  | PTypeAnnotation (subpattern, ty) ->
    let annotated = HopixTypes.internalize_ty env ty in
    check_equal_types pos ~expected ~given:annotated;
    check_pattern env subpattern annotated

  | PLiteral lit ->
    let literal_type = synth_literal (Position.value lit) in
    check_equal_types pos ~expected ~given:literal_type;
    env

  | PTuple patterns ->
    let component_types = HopixTypes.destruct_product_type pos expected in
    let arity = List.length component_types in
    if List.length patterns <> arity then
      failwith "check_pattern PTuple"
    else
      List.fold_left2
        (fun env pat ty -> check_pattern env pat ty)
        env patterns component_types

  | PTaggedValue (constructor, ty_args, subpatterns) ->
    let constructor_id = Position.value constructor in
    let constructor_pos = Position.position constructor in
    let scheme = HopixTypes.lookup_type_scheme_of_constructor constructor_pos constructor_id env in
    let actual_args =
      match ty_args with
      | Some tys -> List.map (HopixTypes.internalize_ty env) tys
      | None -> 
        let _, args = HopixTypes.destruct_constructed_type pos expected in
        args
    in
    let constructor_type = instantiate_scheme constructor_pos scheme actual_args in
    let arg_types, result_type =
      HopixTypes.destruct_function_type_maximally pos constructor_type
    in
    if List.length arg_types <> List.length subpatterns then
      HopixTypes.type_error pos
        (Printf.sprintf "Constructor %s expects %d arguments"
          (match constructor_id with KId name -> name)
          (List.length arg_types));
    check_equal_types pos ~expected ~given:result_type;
    List.fold_left2
      (fun env pat ty -> check_pattern env pat ty)
      env subpatterns arg_types

  | PRecord (fields, ty) ->
    let record_tc, expected_args =
      HopixTypes.destruct_constructed_type pos expected
    in
    ignore (HopixTypes.lookup_fields_of_type_constructor pos record_tc env);
    let actual_args =
      match ty with
      | None -> expected_args
      | Some tys ->
        let provided = List.map (HopixTypes.internalize_ty env) tys in
        let expected_len = List.length expected_args in
        if List.length provided <> expected_len then
          invalid_instantiation pos (List.length provided) expected_len;
        provided
    in
    let record_type = HopixTypes.ATyCon (record_tc, actual_args) in
      check_equal_types pos ~expected ~given:record_type;
    let check_field env (label, subpattern) =
      let label_id = Position.value label in
      let label_pos = Position.position label in
      let scheme = HopixTypes.lookup_type_scheme_of_label label_pos label_id env in
      let proj_type = instantiate_scheme label_pos scheme actual_args in
      let domain, field_type = HopixTypes.destruct_function_type label_pos proj_type in
      check_equal_types label_pos ~expected:record_type ~given:domain;
      check_pattern env subpattern field_type
    in
    List.fold_left check_field env fields

  | POr _ ->
    failwith "check_expression POr"

  | PAnd [] ->
    env

  | PAnd (pattern :: rest) ->
    List.fold_left
      (fun env pat -> check_pattern env pat expected)
      (check_pattern env pattern expected)
      rest

and synth_pattern :
      HopixTypes.typing_environment ->
      HopixAST.pattern Position.located ->
      HopixTypes.aty * HopixTypes.typing_environment
  = fun env Position.{ value = p; position = pos; } ->
  failwith "synth_pattern"

let rec synth_expression :
      HopixTypes.typing_environment ->
      HopixAST.expression Position.located ->
      HopixTypes.aty
  = fun env Position.{ value = e; position = pos; } ->
    match e with
  | Literal lit ->
    synth_literal (Position.value lit)
  | Variable (id , ty) ->
    let id = Position.value id in
    let scheme = HopixTypes.lookup_type_scheme_of_identifier pos id env in
    instantiate_scheme env pos scheme ty
  | Tagged (Position.{ value = constructor_id; position = constructor_pos }, ty_list, expr_list) ->
      let scheme =
        HopixTypes.lookup_type_scheme_of_constructor constructor_pos constructor_id env
      in
      let constructor_type = instantiate_scheme env constructor_pos scheme ty_list in
      let arg_types, result_type =
        HopixTypes.destruct_function_type_maximally pos constructor_type
      in
      if List.length arg_types <> List.length expr_list then
        HopixTypes.type_error pos
          (Printf.sprintf "Constructor %s expects %d arguments"
             (match constructor_id with KId name -> name)
             (List.length arg_types));
      List.iter2 (fun expr ty -> check_expression env expr ty) expr_list arg_types;
      result_type
    
  | Record (fields, ty_list) ->
    failwith "synth_expression Record"
  | Field (expr, label, ty_list) ->
    failwith "synth_expression Field"
  | Tuple exprs ->
      let component_types = List.map (synth_expression env) exprs in
      HopixTypes.hprod component_types
  | Sequence exprs ->
      let rec synth_sequence = function
        | [] ->
            failwith "empty sequence"
        | [last] ->
            synth_expression env last
        | head :: tail ->
            check_expression env head HopixTypes.hunit;
            synth_sequence tail
      in
      synth_sequence exprs
  | Define _ ->
    failwith "synth_expression Define"
  | Fun (FunctionDefinition (pattern, body)) ->
      let param_type, env' = synth_pattern env pattern in
      let body_type = synth_expression env' body in
      HopixTypes.ATyArrow (param_type, body_type)
  | Apply (func_expr, arg_expr) ->
    let func_type = synth_expression env func_expr in
    let domain, codomain = HopixTypes.destruct_function_type pos func_type in
    check_expression env arg_expr domain;
    codomain
  | Ref expr ->
    let ty = synth_expression env expr in
    HopixTypes.href ty
  | Assign (reference, value_expr) ->
    let reference_type = synth_expression env reference in
    let ty = HopixTypes.destruct_reference_type pos reference_type in
    check_expression env value_expr ty;
    HopixTypes.hunit
  | Read reference ->
    let reference_type = synth_expression env reference in
    HopixTypes.destruct_reference_type pos reference_type
  | Case (expr, branches) ->
    failwith "synth_expression Case"
  | IfThenElse (cond_expr, then_expr, else_expr) ->
      check_expression env cond_expr HopixTypes.hbool;
      let then_type = synth_expression env then_expr in
      let else_type = synth_expression env else_expr in
      check_equal_types pos ~expected:then_type ~given:else_type;
      then_type
  | While (cond_expr, body) ->
      check_expression env cond_expr HopixTypes.hbool;
      check_expression env body HopixTypes.hunit;
      HopixTypes.hunit
  | For (identifier, start_expr, end_expr, body) ->
      check_expression env start_expr HopixTypes.hint;
      check_expression env end_expr HopixTypes.hint;
      let env' =
        HopixTypes.bind_value
          (Position.value identifier)
          (HopixTypes.monomorphic_type_scheme HopixTypes.hint)
          env
      in
      check_expression env' body HopixTypes.hunit;
      HopixTypes.hunit
  | TypeAnnotation (expr, annotation) ->
      let annotated = HopixTypes.internalize_ty env annotation in
      check_expression env expr annotated;
      annotated

and check_expression :
      HopixTypes.typing_environment ->
      HopixAST.expression Position.located ->
      HopixTypes.aty ->
      unit
  = fun env (Position.{ value = e; position = pos; } as exp) expected ->
  let expected_type given =
    check_equal_types pos ~expected ~given
  in
  let check_expected_is_unit () =
    check_equal_types pos ~expected:HopixTypes.hunit ~given:expected
  in
  match e with
  | Literal lit ->
    let given = synth_literal (Position.value lit) in
    expected_type given

  | Tuple exprs ->
    let component_types = HopixTypes.destruct_product_type pos expected in
    List.iter2 (fun expr ty -> check_expression env expr ty) exprs component_types

  | Sequence exprs ->
    let rec check_sequence = function
      | [] ->
        failwith "empty sequence"
      | [ last ] ->
        check_expression env last expected
      | head :: tail ->
        check_expression env head HopixTypes.hunit;
        check_sequence tail
    in
    check_sequence exprs

  | Define (value_definition, body) ->
    let env' = check_value_definition env value_definition in
    check_expression env' body expected

  | Fun (FunctionDefinition (pattern, body)) ->
    let domain, codomain = HopixTypes.destruct_function_type pos expected in
    let env' = check_pattern env pattern domain in
    check_expression env' body codomain

  | Ref expr ->
    let inner = HopixTypes.destruct_reference_type pos expected in
    check_expression env expr inner

  | Assign (reference, value_expr) ->
    check_expected_is_unit ();
    let reference_type = synth_expression env reference in
    let inner = HopixTypes.destruct_reference_type pos reference_type in
    check_expression env value_expr inner

  | Read reference ->
    check_expression env reference (HopixTypes.href expected)

  | Case (expr, branches) ->
    if branches = [] then
      failwith "no branches in Case expressions"
    else 
      let scrutinee_type = synth_expression env expr in
      let check_branch branch =
      let Branch (pattern, branch_expression) = Position.value branch in
      let env' = check_pattern env pattern scrutinee_type in
      check_expression env' branch_expression expected
      in
      List.iter check_branch branches

  | IfThenElse (cond_expr, then_expr, else_expr) ->
    check_expression env cond_expr HopixTypes.hbool;
    check_expression env then_expr expected;
    check_expression env else_expr expected

  | While (cond_expr, body) ->
    check_expected_is_unit ();
    check_expression env cond_expr HopixTypes.hbool;
    check_expression env body HopixTypes.hunit

  | For (identifier, start_expr, end_expr, body) ->
    check_expected_is_unit ();
    check_expression env start_expr HopixTypes.hint;
    check_expression env end_expr HopixTypes.hint;
    let env' =
      HopixTypes.bind_value
        (Position.value identifier)
        (HopixTypes.monomorphic_type_scheme HopixTypes.hint)
        env
    in
    check_expression env' body HopixTypes.hunit

  | TypeAnnotation (expr, annotation) ->
    let annotated = HopixTypes.internalize_ty env annotation in
    expected_type annotated;
    check_expression env expr annotated

  | _ ->
     let given = synth_expression env exp in
     expected_type given 

and check_value_definition :
      HopixTypes.typing_environment ->
      HopixAST.value_definition ->
      HopixTypes.typing_environment
  = fun env def ->
  match def with
  | SimpleValue (id, scheme_opt, expression) ->
    let id = Position.value id in
    begin match scheme_opt with
    | None ->
      let ty = synth_expression env expression in
      let scheme = HopixTypes.generalize_type env ty in
      HopixTypes.bind_value id scheme env
    | Some scheme_located ->
      let scheme_pos = Position.position scheme_located in
      let scheme_value = Position.value scheme_located in
      let ( (Scheme (_, ty) as scheme), env_for_check ) =
        check_type_scheme env scheme_pos scheme_value
      in
      check_expression env_for_check expression ty;
      HopixTypes.bind_value id scheme env
    end
    | RecFunctions fundefs ->
    (* Vérifier et extraire les spécifications de chaque fonction *)
    let check_and_extract_fundef (id, scheme_opt, FunctionDefinition (pattern, body)) =
      let id_value = Position.value id in
      let id_pos = Position.position id in
      (* Les fonctions récursives doivent avoir une annotation de type *)
      let scheme_located =
       match scheme_opt with
       | None ->
         HopixTypes.type_error id_pos
          "Recursive functions must have type annotations"
       | Some s -> s
      in
      let scheme_pos = Position.position scheme_located in
      let scheme_value = Position.value scheme_located in
      (* Vérifier le schéma de type dans l'environnement actuel *)
      let (Scheme (tvars, func_type) as aty_scheme), env_for_check =
       check_type_scheme env scheme_pos scheme_value
      in
      (id_value, aty_scheme, env_for_check, func_type, pattern, body, id_pos)
    in
   
    (* Extraire toutes les spécifications *)
    let funspecs = List.map check_and_extract_fundef fundefs in
   
    (* Créer l'environnement étendu avec toutes les fonctions (utiliser les
      schémas rafraîchis pour éviter tout conflit de variables de type) afin
      de permettre la récursion mutuelle. *)
    let env_with_functions =
      List.fold_left
       (fun acc_env (id_value, aty_scheme, _, _, _, _, _) ->
         HopixTypes.bind_value id_value aty_scheme acc_env)
       env funspecs
    in
   
    (* Vérifier le corps de chaque fonction dans l'environnement étendu. Forcer
      le binding des variables de type rafraîchies pour chaque schéma afin que
      la vérification du corps voie les bonnes variables de type. *)
    List.iter
      (fun (_id, aty_scheme, _env_for_check, _func_type, pattern, body, func_pos) ->
        let HopixTypes.Scheme (tvars, func_ty) = aty_scheme in
        (* Ajouter les variables de type nouvellement générées pour la
          vérification du corps de la fonction *)
        let env_with_tvars = HopixTypes.bind_type_variables func_pos env_with_functions tvars in
        (* Déconstruire le type fonctionnel *)
        let domain, codomain = HopixTypes.destruct_function_type func_pos func_ty in
        (* Vérifier le pattern (argument(s)) dans l'environnement amélioré *)
        let env_with_pattern = check_pattern env_with_tvars pattern domain in
        (* Vérifier le corps de la fonction *)
        check_expression env_with_pattern body codomain)
      funspecs;
   
    (* Retourner l'environnement avec toutes les fonctions définies *)
    env_with_functions


let synth_definition env = function
  | DefineValue vdef ->
     check_value_definition env vdef

  | DefineType (t, ts, tdef) ->
     let ts = List.map Position.value ts in
     HopixTypes.bind_type_definition (Position.value t) ts tdef env

  | DeclareExtern (x, tys) ->
     let tys, _ = Position.located_pos (check_type_scheme env) tys in
     HopixTypes.bind_value (Position.value x) tys env

let typecheck env program =
  List.fold_left
    (fun env d -> Position.located (synth_definition env) d)
    env program

type typing_environment = HopixTypes.typing_environment

let initial_typing_environment = HopixTypes.initial_typing_environment

let print_typing_environment = HopixTypes.string_of_typing_environment
