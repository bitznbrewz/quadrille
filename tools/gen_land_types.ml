(* The replay protocol intentionally carries neither supertypes nor subtypes. Index the
   local printed type lines at build time, independently of mana production. No file
   access is needed during a simulation or replay. *)
open Core
open Quadrille_core

let () =
  let catalog = Catalog.load_sexp_file (Sys.get_argv ()).(1) |> Or_error.ok_exn in
  print_endline "open Core\nlet land_types = String.Caseless.Map.of_alist_exn [";
  List.iter (Catalog.all_entries catalog) ~f:(fun entry ->
    if Catalog.Entry.is_land entry
    then (
      let basic = Catalog.Entry.is_basic_land entry in
      let types =
        List.filter entry.subtypes ~f:(fun ty ->
          not (List.is_empty (Card_metadata.basic_land_type_colors [ ty ])))
      in
      if basic || not (List.is_empty types)
      then
        printf
          "  %S, (%b, [%s]);\n"
          entry.name
          basic
          (String.concat ~sep:"; " (List.map types ~f:(sprintf "%S")))));
  print_endline "]\nlet find name = Map.find land_types (String.strip name)"
;;
