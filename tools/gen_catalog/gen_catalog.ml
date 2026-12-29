open! Core

let () =
  let path = (Sys.get_argv ()).(1) in
  let source = In_channel.read_all path in
  (* Preserve input order and duplicates. Normalization and indexing are still done by
     Catalog.add, just as for any other file. *)
  let entries = Queue.create () in
  let state =
    Parsexp.Eager.State.create ~no_sexp_is_error:false (fun _ sexp ->
      match Catalog.Entry.t_of_sexp sexp with
      | entry -> Queue.enqueue entries entry
      | exception exn ->
        (* Retry failed conversions with locations, just as the streaming loader does. *)
        ignore
          (Sexp.load_sexps_conv_exn path Catalog.Entry.t_of_sexp : Catalog.Entry.t list);
        raise exn)
  in
  let stack = Parsexp.Eager.feed_string state source Parsexp.Eager.Stack.empty in
  Parsexp.Eager.feed_eoi state stack;
  let writer = Array.bin_writer_t Catalog.Entry.bin_writer_t in
  printf "let source_length = %dL\n" (String.length source);
  printf "let source_digest = %S\n" (Stdlib.Digest.BLAKE256.string source);
  printf "let entries = %S\n" (Bin_prot.Writer.to_string writer (Queue.to_array entries))
;;
