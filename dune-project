(lang dune 3.20)

(name quadrille)

(generate_opam_files false)

(authors "Aaron's EDH Playgroup")

(maintainers "Aaron's EDH Playgroup")

(license MIT)

(formatting disabled)

(package
 (name quadrille)
 (synopsis
  "Deterministic OCaml Commander (EDH) rules engine, Monte Carlo goldfish simulator, and 4-player multi-agent pod simulator")
 (description
  "Quadrille is an OCaml 5 / Jane Street Core & Async monorepo uniting a Monte Carlo
   goldfish simulator, an authoritative Commander rules engine, and a 4-player
   multi-agent tabletop simulator with hidden-information views, non-binding table
   talk, and local LLM piloting.")
 (depends
  (ocaml (>= 5.2))
  (dune (>= 3.20))
  async
  async_rpc_kernel
  async_ssl
  async_websocket
  bin_prot
  cohttp
  cohttp-async
  cohttp_async_websocket
  conduit-async
  core
  core_unix
  cryptokit
  parsexp
  ppx_jane
  ppx_yojson_conv
  ppx_yojson_conv_lib
  splittable_random
  uri
  yojson
  (expect_test_helpers_core :with-test)))
