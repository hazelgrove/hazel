;; bigstringaf 0.10 ships a JS runtime only. The page's URI parser
;; needs these two blits. wasm_of_ocaml already has both operations
;; with the same arguments, and represents bytes and strings alike.
(module
   (type $blit (func (param (ref eq) (ref eq) (ref eq) (ref eq) (ref eq))
                     (result (ref eq))))
   (import "env" "caml_bigstring_blit_bytes_to_ba" (func $from_bytes (type $blit)))
   (import "env" "caml_bigstring_blit_ba_to_bytes" (func $to_bytes (type $blit)))
   (export "bigstringaf_blit_from_bytes" (func $from_bytes))
   (export "bigstringaf_blit_to_bytes" (func $to_bytes)))
