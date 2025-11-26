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


let rec check_pattern :
          HopixTypes.typing_environment ->
          HopixAST.pattern Position.located ->
          HopixTypes.aty ->
          HopixTypes.typing_environment
  = fun env Position.({ value = p; position = pos; } as pat) expected ->
  failwith "check_pattern"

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
  failwith "synth_expression"

and check_expression :
      HopixTypes.typing_environment ->
      HopixAST.expression Position.located ->
      HopixTypes.aty ->
      unit
  = fun env (Position.{ value = e; position = pos; } as exp) expected ->
  let ensure_expected given =
    check_equal_types pos ~expected ~given
  in
  let check_expected_is_unit () =
    check_equal_types pos ~expected:HopixTypes.hunit ~given:expected
  in
  match e with
  | Literal lit ->
    let given = synth_literal (Position.value lit) in
    ensure_expected given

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

  | Case (scrutinee, branches) ->
    if branches = [] then
      failwith "no branches in Case expressions"
    else 
      let scrutinee_type = synth_expression env scrutinee in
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
    ensure_expected annotated;
    check_expression env expr annotated

  | _ ->
    failwith "synth_expression"
     (* let given = synth_expression env exp in
     ensure_expected given *)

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
  | RecFunctions _ ->
     failwith "check_value_definition RecFunctions"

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
