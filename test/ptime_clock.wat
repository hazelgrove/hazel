;; JUnit timestamps. ptime.clock ships a JS runtime only. The Wasm
;; Unix binding reads Date.now() in seconds. Ptime wants a day since
;; the Unix epoch and the picoseconds since midnight within that day.
(module
   (import "bindings" "gettimeofday" (func $now (result f64)))
   (import "env" "caml_copy_int64" (func $int64 (param i64) (result (ref eq))))
   (type $block (array (mut (ref eq))))

   (func (export "ocaml_ptime_clock_now_d_ps") (param (ref eq)) (result (ref eq))
      (local $ms i64)
      (local.set $ms
         (i64.trunc_f64_s (f64.nearest (f64.mul (call $now) (f64.const 1000)))))
      (array.new_fixed $block 3
         (ref.i31 (i32.const 0))
         (ref.i31 (i32.wrap_i64 (i64.div_s (local.get $ms) (i64.const 86400000))))
         (call $int64
            (i64.mul (i64.rem_s (local.get $ms) (i64.const 86400000))
               (i64.const 1000000000))))))
