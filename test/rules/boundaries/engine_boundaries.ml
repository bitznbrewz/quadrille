(* Inspect parsed source, including first-class uses of comparison functions. No
   dependence on line layout, comments, or the spelling of local bindings. *)
open Parsetree
module Dsl = Quadrille_rules.Cr_card_dsl
module Names = Set.Make (String)

(* Include alternate faces and generated tokens. The deck registry excludes them, but
   their literal names appear in the DSL's printed records. *)
let identities filenames =
  let names = ref Names.empty in
  let add name = names := Names.add (Dsl.normalize_name name) !names in
  List.iter
    (fun name ->
      add name;
      add (Dsl.front_face_name name);
      let def = Option.get (Dsl.lookup_by_name name) in
      match def.faces with
      | Transforming back -> add back.oracle.name
      | Split { other; _ } | Modal_spell other | Adventure other | Prepare other -> add other.name
      | Modal_land side -> add side.name
      | Single | Disguisable _ -> ())
    (Dsl.registered_card_names ());
  let base = Ast_iterator.default_iterator in
  let expr self expression =
    (match expression.pexp_desc with
     | Pexp_record (fields, _) ->
       List.iter
         (fun (id, value) ->
           match Longident.last id.Location.txt, value.pexp_desc with
           | "name", Pexp_constant { pconst_desc = Pconst_string (name, _, _); _ } -> add name
           | _ -> ())
         fields
     | _ -> ());
    base.expr self expression
  in
  let visitor = { base with expr } in
  List.iter
    (fun filename ->
      In_channel.with_open_text filename (fun ic ->
        let input = Lexing.from_channel ic in
        Location.init input filename;
        visitor.structure visitor (Parse.implementation input)))
    filenames;
  (* Public redaction of a hidden card, never a card identity. *)
  Names.remove (Dsl.normalize_name "Face-down creature") !names
;;

let rec parts = function
  | Longident.Lident s -> [ s ]
  | Ldot (prefix, field) -> parts prefix.txt @ [ field.txt ]
  | Lapply (left, right) -> parts left.txt @ parts right.txt
;;

let path = function
  | { pexp_desc = Pexp_ident name; _ } -> parts name.txt
  | _ -> []
;;

let field = function
  | { pexp_desc = Pexp_field (_, id); _ } -> Some (Longident.last id.txt)
  | _ -> None
;;

let physical_name = function
  | { pexp_desc = Pexp_apply (fn, [ _ ]); _ } ->
    path fn = [ "Cr_object"; "physical_name" ]
  | _ -> false
;;

(* Equality of two revealed cards for Gifts, duplicate stack display labels, and a
   named-token cost supplied as data. The legend rule groups by name. *)
let same_name filename left right =
  match filename with
  | "cr_engine_effects.ml" -> physical_name left && physical_name right
  | "cr_engine_stack.ml" ->
    field left = Some "card_name" && field right = Some "card_name"
  | "cr_engine_targeting.ml" -> field left = Some "name" && path right = [ "name" ]
  | _ -> false
;;

exception Violation of Location.t * string

let reject loc reason = raise (Violation (loc, reason))

let check identities filename tree =
  let base = Ast_iterator.default_iterator in
  let check_path loc names =
    if List.mem "after_choice" names || List.mem "Resume_choice" names
    then reject loc "retired closure-based continuation";
    if List.mem "has_active_perm_named" names then reject loc "named permanent lookup";
    if filename <> "cr_engine_view.ml"
       && filename <> "cr_engine_eval.ml"
       && (List.mem "For_layers_and_view" names || List.mem "For_view" names)
    then reject loc "printed characteristics escape in gameplay"
  in
  let module_expr self expression =
    (match expression.pmod_desc with
     | Pmod_ident id ->
       let path = parts id.txt in
       check_path id.loc path;
       if List.mem "String" path then reject id.loc "aliased string operations"
     | _ -> ());
    base.module_expr self expression
  in
  let constructor_declaration self ctor =
    check_path ctor.pcd_loc [ ctor.pcd_name.txt ];
    base.constructor_declaration self ctor
  in
  let pat self pattern =
    (match pattern.ppat_desc with
     | Ppat_constant { pconst_desc = Pconst_string _; _ } ->
       reject pattern.ppat_loc "string pattern dispatch"
     | Ppat_var name -> check_path name.loc [ name.txt ]
     | Ppat_construct (id, _) -> check_path id.loc (parts id.txt)
     | _ -> ());
    base.pat self pattern
  in
  let expr (self : Ast_iterator.iterator) expression =
    match expression.pexp_desc with
    | Pexp_apply (fn, [ (_, compare) ])
      when filename = "cr_engine_effects.ml"
           && path fn = [ "List"; "find_all_dups" ]
           && path compare = [ "String"; "compare" ] -> ()
    | Pexp_apply (fn, [ (_, left); (_, right) ])
      when path fn = [ "String"; "equal" ] && same_name filename left right ->
      self.expr self left;
      self.expr self right
    | Pexp_apply
        ( fn
        , [ (_, name)
          ; ( _
            , { pexp_desc =
                  Pexp_constant { pconst_desc = Pconst_string (" Token", _, _); _ }
              ; _
              } )
          ] )
      when path fn = [ "String"; "is_suffix" ] && filename = "cr_engine_zones.ml" ->
      self.expr self name
    | Pexp_construct (id, _) ->
      check_path id.loc (parts id.txt);
      base.expr self expression
    | Pexp_ident id ->
      let names = parts id.txt in
      check_path id.loc names;
      if List.mem "String" names
         && List.mem
              (Longident.last id.txt)
              [ "equal"
              ; "compare"
              ; "caseless_compare"
              ; "is_prefix"
              ; "is_suffix"
              ; "is_substring"
              ; "caseless_equal"
              ; "="
              ; "<>"
              ]
      then reject id.loc "string comparison in engine dispatch"
    | Pexp_constant { pconst_desc = Pconst_string (literal, _, _); _ }
      when Names.mem (Dsl.normalize_name literal) identities ->
      reject expression.pexp_loc ("card identity literal " ^ literal)
    | _ -> base.expr self expression
  in
  let visitor = { base with module_expr; constructor_declaration; pat; expr } in
  visitor.structure visitor tree
;;

(* Inspect declarations before PPX expansion. A constructor counts even if
   it has no registered caller. No line counting or reliance on formatting. *)
let check_language ~portable tree =
  let required =
    [ "Core_effect", 45
    ; "Special_effect", 30
    ; "Static_def", 26
    ; "Effect", 2
    ; "Trigger_event", 15
    ]
  in
  let seen = ref Names.empty in
  let check_type name limit decl =
    if decl.ptype_name.txt = "t"
    then (
      seen := Names.add name !seen;
      match decl.ptype_kind with
      | Ptype_variant constructors ->
        if name = "Core_effect" || name = "Static_def"
        then
          List.iter
            (fun c ->
              let tag = c.pcd_name.txt in
              if tag <> "Special" then portable := Names.add tag !portable)
            constructors;
        if List.length constructors > limit
        then
          reject
            decl.ptype_loc
            (Printf.sprintf
               "%s.t has %d constructors (maximum %d)"
               name
               (List.length constructors)
               limit);
        if name = "Effect"
           && List.map (fun c -> c.pcd_name.txt) constructors <> [ "Core"; "Special" ]
        then reject decl.ptype_loc "Effect.t must have exactly Core and Special"
      | _ -> reject decl.ptype_loc ("Expected a closed variant in " ^ name))
  in
  List.iter
    (fun item ->
      match item.pstr_desc with
      | Pstr_module
          { pmb_name = { txt = Some name; _ }
          ; pmb_expr = { pmod_desc = Pmod_structure items; _ }
          ; _
          } ->
        (match List.assoc_opt name required with
         | None -> ()
         | Some limit ->
           List.iter
             (fun item ->
               match item.pstr_desc with
               | Pstr_type (_, decls) -> List.iter (check_type name limit) decls
               | _ -> ())
             items)
      | _ -> ())
    tree;
  List.iter
    (fun (name, _) ->
      if not (Names.mem name !seen) then failwith ("Missing declaration of " ^ name ^ ".t"))
    required
;;

let check_state tree =
  let retired =
    [ "bauble_draws"
    ; "denial_draws"
    ; "locust_returns"
    ; "next_end_step_triggers"
    ; "emry_castable_artifacts"
    ; "great_work_access"
    ; "exiled_playable_by"
    ; "designation"
    ; "persistent_r"
    ; "approaches_cast_this_game"
    ; "teferis_protection_active"
    ; "chosen_label"
    ; "no_max_hand_size_since"
    ; "cant_block_this_turn"
    ; "cant_be_blocked_this_turn"
    ; "mantle_pump"
    ; "free_equip"
    ; "paired_damage_draw"
    ; "extra_mana_ability_colorless"
    ; "sokratic_dialogue"
    ; "can_switch_pt"
    ]
  in
  let base = Ast_iterator.default_iterator in
  let label_declaration self label =
    if List.mem label.pld_name.txt retired
    then reject label.pld_loc ("Reintroduced card state field " ^ label.pld_name.txt);
    base.label_declaration self label
  in
  let visitor = { base with label_declaration } in
  visitor.structure visitor tree
;;

(* Sexp conversion of an OCaml function can emit a placeholder. Reject
   arrow types in every state declaration, including aliases and frames in
   nested modules. Ordinary function definitions are outside this check. *)
let check_data_types tree =
  let base = Ast_iterator.default_iterator in
  let typ self ty =
    (match ty.ptyp_desc with
     | Ptyp_arrow _ -> reject ty.ptyp_loc "function in engine state"
     | _ -> ());
    base.typ self ty
  in
  let data = { base with typ } in
  let type_declaration _ decl = data.type_declaration data decl in
  let visitor = { base with type_declaration } in
  visitor.structure visitor tree
;;

let check_compiler ~constructed tree =
  let base = Ast_iterator.default_iterator in
  let check id =
    let names = parts id.Location.txt in
    if List.exists
         (fun name -> List.mem name names)
         [ "Special"; "Special_effect"; "Special_static" ]
       || List.mem "t_of_sexp" names
       || List.mem "t_of_yojson" names
    then reject id.loc "Compiler must lower directly to portable instructions"
  in
  let expr self expression =
    (match expression.pexp_desc with
     | Pexp_construct (id, _) ->
       check id;
       constructed := Names.add (Longident.last id.txt) !constructed
     | Pexp_ident id -> check id
     | _ -> ());
    base.expr self expression
  in
  let module_expr self expression =
    (match expression.pmod_desc with
     | Pmod_ident id -> check id
     | _ -> ());
    base.module_expr self expression
  in
  let visitor = { base with expr; module_expr } in
  visitor.structure visitor tree
;;

let check_validator tree =
  let base = Ast_iterator.default_iterator in
  let case self case =
    (match case.pc_lhs.ppat_desc with
     | Ppat_any -> reject case.pc_lhs.ppat_loc "Validator catch-all hides new instructions"
     | _ -> ());
    base.case self case
  in
  let visitor = { base with case } in
  visitor.structure visitor tree
;;

let is_dsl_card_source filename =
  let base = Filename.basename filename in
  base = "cr_dsl_types.ml"
  || base = "cr_card_dsl.ml"
  || String.starts_with ~prefix:"cr_cards_" base
;;

let parse identities ~portable ~constructed filename input =
  Location.init input filename;
  let tree = Parse.implementation input in
  match Filename.basename filename with
  | "cr_dsl_types.ml" -> check_language ~portable tree
  | "cr_card_dsl.ml" -> ()
  | name when String.starts_with ~prefix:"cr_cards_" name -> ()
  | "cr_types.ml" -> check_state tree
  | "cr_card_validator.ml" -> check_validator tree
  | "card_compiler_ir.ml" -> check_compiler ~constructed tree
  | "card_compiler_fast_path.ml" -> check_compiler ~constructed:(ref Names.empty) tree
  | "cr_engine_state.ml" as name ->
    check_state tree;
    check_data_types tree;
    check identities name tree
  | name -> check identities name tree
;;

let () =
  (* Fail closed if a future parser change makes these regressions invisible. *)
  let portable = ref Names.empty
  and constructed = ref Names.empty in
  (* Dune includes generated binary .pp.ml files in the glob. *)
  let sources =
    Array.to_list Sys.argv
    |> List.tl
    |> List.filter (fun filename -> not (Filename.check_suffix filename ".pp.ml"))
  in
  if sources = [] then failwith "Missing engine sources";
  let dsl_sources = List.filter is_dsl_card_source sources in
  if dsl_sources = [] then failwith "Missing DSL card sources";
  let parse = parse (identities dsl_sources) ~portable ~constructed in
  let probe = parse "cr_engine_effects.ml" in
  probe (Lexing.from_string "(* \"Wedding Ring\" *) let display ev = ev.name");
  List.iter
    (fun source ->
      match probe (Lexing.from_string source) with
      | exception Violation _ -> ()
      | () -> failwith ("Boundary checker missed " ^ source))
    [ "let bad obj = let n = obj.name in String.equal n \"Custom name\""
    ; "let after_choice t f = f ()"
    ; "let wait = State.after_choice"
    ; "let resume = State.Resume_choice 0"
    ; "let same = String.equal"
    ; "let cmp = String.compare"
    ; "module Text = String"
    ; "let same = String.(equal)"
    ; "let face = \"The Great Work\""
    ; "let token = \"Pilot Token\""
    ; "let card = \"Wedding Ring\" in let _ = is_active card in ()"
    ; "let bad = function \"Forest\" -> true | _ -> false"
    ; "module Raw = Cr_types.Printed_characteristics.For_layers_and_view"
    ; "let view = Cr_object.For_view.oracle"
    ];
  List.iter
    (fun (filename, source) ->
      match parse filename (Lexing.from_string source) with
      | exception Violation _ -> ()
      | () -> failwith ("Boundary checker missed " ^ source))
    [ "cr_types.ml", "type pool = { mutable persistent_r : int }"
    ; "cr_engine_state.ml", "type player_state = { mutable locust_returns : int }"
    ; "cr_engine_state.ml", "type choice_continuation = Resume_choice of int"
    ; "cr_engine_state.ml", "type t = { pending : (int list -> unit) option }"
    ; "cr_engine_state.ml", "module Step = struct type t = Continue of (unit -> unit) end"
    ; "cr_engine_state.ml", "type hidden = int list -> unit"
    ; "card_compiler_ir.ml", "let bad = Dsl.Effect.Special Chaos_warp"
    ; "card_compiler_fast_path.ml", "let bad = Special Prevent_damage_and_donate"
    ; "card_compiler_ir.ml", "let bad = Dsl.Effect.t_of_sexp"
    ; "card_compiler_ir.ml", "module Secret = Dsl.Special_effect"
    ; "cr_card_validator.ml", "let ignores_future_effects = function _ -> ()"
    ];
  constructed := Names.empty;
  List.iter
    (fun filename ->
      try
        In_channel.with_open_text filename (fun ic -> parse filename (Lexing.from_channel ic))
      with
      | Violation (loc, reason) ->
        Format.eprintf "%a@.Error: %s@." Location.print_loc loc reason;
        exit 1)
    sources;
  (* Catch an instruction added only for the registry. Pattern matches in the compiler's summary
     renderer do not count as lowerings. *)
  if Names.is_empty !portable then failwith "Missing core language declarations";
  let missing = Names.diff !portable !constructed in
  if not (Names.is_empty missing)
  then failwith ("Missing compiler constructors: " ^ String.concat ", " (Names.elements missing))
;;
