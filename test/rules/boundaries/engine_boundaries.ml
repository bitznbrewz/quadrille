(* Inspect parsed source, including first-class uses of comparison functions. No
   dependence on line layout, comments, or the spelling of local bindings. *)
open Parsetree
module Dsl = Quadrille_rules.Cr_card_dsl
module Names = Set.Make (String)

(* Include alternate faces and generated tokens. The deck registry excludes them, but
   their literal names appear in the DSL's printed records. *)
let identities filename =
  let names = ref Names.empty in
  let add name = names := Names.add (Dsl.normalize_name name) !names in
  List.iter
    (fun name ->
      add name;
      add (Dsl.front_face_name name))
    (Dsl.registered_card_names ());
  let base = Ast_iterator.default_iterator in
  let expr self expression =
    (match expression.pexp_desc with
     | Pexp_record (fields, _) ->
       List.iter
         (fun (id, value) ->
           match Longident.last id.Location.txt, value.pexp_desc with
           | "name", Pexp_constant { pconst_desc = Pconst_string (name, _, _); _ } ->
             add name
           | _ -> ())
         fields
     | _ -> ());
    base.expr self expression
  in
  let visitor = { base with expr } in
  In_channel.with_open_text filename (fun ic ->
    let input = Lexing.from_channel ic in
    Location.init input filename;
    visitor.structure visitor (Parse.implementation input));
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
  let pat self pattern =
    (match pattern.ppat_desc with
     | Ppat_constant { pconst_desc = Pconst_string _; _ } ->
       reject pattern.ppat_loc "string pattern dispatch"
     | Ppat_var name -> check_path name.loc [ name.txt ]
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
  let visitor = { base with module_expr; pat; expr } in
  visitor.structure visitor tree
;;

let parse identities filename input =
  Location.init input filename;
  check identities (Filename.basename filename) (Parse.implementation input)
;;

let () =
  (* Fail closed if a future parser change makes these regressions invisible. *)
  let parse = parse (identities Sys.argv.(1)) in
  let probe = parse "cr_engine_effects.ml" in
  probe (Lexing.from_string "(* \"Wedding Ring\" *) let display ev = ev.name");
  List.iter
    (fun source ->
      match probe (Lexing.from_string source) with
      | exception Violation _ -> ()
      | () -> failwith ("Boundary checker missed " ^ source))
    [ "let bad obj = let n = obj.name in String.equal n \"Custom name\""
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
  (* Dune includes generated binary .pp.ml files in the glob. *)
  let sources =
    Array.to_list Sys.argv
    |> List.tl
    |> List.tl
    |> List.filter (fun filename -> not (Filename.check_suffix filename ".pp.ml"))
  in
  if sources = [] then failwith "Missing engine sources";
  List.iter
    (fun filename ->
      try
        In_channel.with_open_text filename (fun ic ->
          parse filename (Lexing.from_channel ic))
      with
      | Violation (loc, reason) ->
        Format.eprintf "%a@.Error: %s@." Location.print_loc loc reason;
        exit 1)
    sources
;;
