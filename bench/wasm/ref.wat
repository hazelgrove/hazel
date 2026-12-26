(module
  (func $f)
  (global $cached funcref (ref.func $f))
  (global $sink (mut funcref) (ref.null func))
  (func (export "direct") (param $n i32)
    (loop $again
      (global.set $sink (ref.func $f))
      (br_if $again (local.tee $n (i32.sub (local.get $n) (i32.const 1))))))
  (func (export "cached") (param $n i32)
    (loop $again
      (global.set $sink (global.get $cached))
      (br_if $again (local.tee $n (i32.sub (local.get $n) (i32.const 1)))))))
