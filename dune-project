(lang dune 3.16)

(using menhir 2.0)

(name hazel)

(generate_opam_files true)

(source
 (github hazelgrove/hazel))

(authors "Hazel Development Team")

(maintainers "Hazel Development Team")

(license MIT)

(package
 (name hazel)
 (allow_empty)
 (synopsis
  "Hazel, a live functional programming environment with typed holes")
 ;  (description "A longer description")
 ; (tags
 ; (topics "to describe" your project))
 (depends
  (ocaml
   (>= 5.4.0))
  (menhir
   (>= 2.0))
  yojson
  ; 3.16+ is needed for ppxlib 0.39 (and so the v0.18 packages); src/ppx_fuse_fun
  ; works around reasonml/reason#2949, which those versions have. The code is
  ; formatted with 3.18's refmt.
  (reason
   (>= 3.18.0))
  ppx_yojson_conv_lib
  ppx_yojson_conv
  ppx_blob
  ; pinned in hazel.opam.template: the 2.8.3 release caps ppxlib < 0.36
  bisect_ppx
  (omd
   (>= 2.0.0~alpha4))
  ezjs_idb
  ; Jane Street v0.18 preview packages (janestreet/opam-repository), the first
  ; Bonsai/virtual_dom to allow js_of_ocaml 6 (#1131). See opam-overlay/README.md.
  (bonsai
   (>= v0.18~preview))
  (bonsai_web
   (>= v0.18~preview))
  (virtual_dom
   (>= v0.18~preview))
  ; Js_of_ocaml.Promise, which the preview's `browser` library needs
  (js_of_ocaml
   (>= 6.4.0))
  ppx_deriving
  ptmap
  ; 0.9.8 caps cmdliner < 2, which js_of_ocaml >= 6.3 needs
  (uuidm
   (>= 0.9.10))
  unionFind
  ; 0.29.0 is the version opam-overlay/ patches for the v0.18 packages (0.30.0
  ; needs the same Comparator.t fix)
  (ocamlformat
   (= 0.29.0))
  (junit_alcotest
   (and
    (>= 2.2.0)
    :with-test))
  ; 1.10 swaps its log link with Unix.rename, which js_of_ocaml >= 6.0.1 has
  (alcotest
   (and
    (>= 1.10.0)
    :with-test))
  ; 1.26.1 is the version opam-overlay/ patches for the v0.18 packages
  (ocaml-lsp-server
   (>= 1.26.1))
  ocaml-index
  qcheck
  qcheck-alcotest
  ppx_deriving_qcheck
  bignum
  csv
  core
  ; bindings generated from embed/src/types (docs/patchwork-integration.md)
  gen_js_api
  ojs))

; After upgrading to opam 2.2 use with-dev https://opam.ocaml.org/blog/opam-2-2-0/

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
