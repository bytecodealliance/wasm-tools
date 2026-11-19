;; RUN: wast --assert default --snapshot tests/snapshots % -f gc,cm-gc,memory64

(component
  (core type $i8s (array i8))
  (core type $mut-i8s (array (mut i8)))
  (core type $i32s (array i32))
  (core type $anys (array anyref))
  (core type $eqs (array eqref))

  (core module $m
    (memory (export "mem") 1)
    (memory (export "mem64") i64 1)
    (table (export "eqs") 1 eqref)
    (table (export "eqs64") i64 1 eqref))
  (core instance $i (instantiate $m))
  (alias core export $i "mem" (core memory $mem))
  (alias core export $i "mem64" (core memory $mem64))
  (alias core export $i "eqs" (core table $eqs))
  (alias core export $i "eqs64" (core table $eqs64))

  (core func $a (canon array.new-array $i8s $i8s))
  (core func $b (canon array.new-array $i8s $mut-i8s))
  (core func $c (canon array.new-array $anys $eqs))
  (core func $d (canon array.new-memory $i32s $mem))
  (core func $e (canon array.new-memory $i8s $mem64))
  (core func $f (canon array.new-table $anys $eqs))
  (core func $g (canon array.new-table $eqs $eqs))
  (core func $h (canon array.new-table $eqs $eqs64))

  (core module $check
    (type $i8s (array i8))
    (type $mut-i8s (array (mut i8)))
    (type $i32s (array i32))
    (type $anys (array anyref))
    (type $eqs (array eqref))
    (import "" "a" (func (param (ref null $i8s) i32 i32) (result (ref $i8s))))
    (import "" "b" (func (param (ref null $mut-i8s) i32 i32) (result (ref $i8s))))
    (import "" "c" (func (param (ref null $eqs) i32 i32) (result (ref $anys))))
    (import "" "d" (func (param i32 i32) (result (ref $i32s))))
    (import "" "e" (func (param i64 i32) (result (ref $i8s))))
    (import "" "f" (func (param i32 i32) (result (ref $anys))))
    (import "" "g" (func (param i32 i32) (result (ref $eqs))))
    (import "" "h" (func (param i64 i32) (result (ref $eqs)))))
  (core instance (instantiate $check
    (with "" (instance
      (export "a" (func $a))
      (export "b" (func $b))
      (export "c" (func $c))
      (export "d" (func $d))
      (export "e" (func $e))
      (export "f" (func $f))
      (export "g" (func $g))
      (export "h" (func $h)))))))

(assert_invalid
  (component
    (core type $s (struct))
    (core type $a (array i8))
    (core func (canon array.new-array $s $a)))
  "type index 0 is not an array type")

(assert_invalid
  (component
    (core type $m (module))
    (core type $a (array i8))
    (core func (canon array.new-array $a $m)))
  "type index 0 is not an array type")

(assert_invalid
  (component
    (core type $a (array i8))
    (core func (canon array.new-array $a 1)))
  "type index out of bounds")

(assert_invalid
  (component
    (core type $i8s (array i8))
    (core type $i16s (array i16))
    (core func (canon array.new-array $i16s $i8s)))
  "source array element type `i8` is not a subtype of destination array element type `i16`")

(assert_invalid
  (component
    (core type $anys (array anyref))
    (core type $eqs (array eqref))
    (core func (canon array.new-array $eqs $anys)))
  "source array element type `anyref` is not a subtype of destination array element type `eqref`")

(assert_invalid
  (component
    (core type $a (array (mut i8)))
    (core func (canon array.new-array $a $a)))
  "destination array type must have immutable elements")

(assert_invalid
  (component
    (core type $a (array (mut i8)))
    (core module $m (memory (export "mem") 1))
    (core instance $i (instantiate $m))
    (alias core export $i "mem" (core memory $mem))
    (core func (canon array.new-memory $a $mem)))
  "destination array type must have immutable elements")

(assert_invalid
  (component
    (core type $a (array (mut anyref)))
    (core module $m (table (export "t") 1 anyref))
    (core instance $i (instantiate $m))
    (alias core export $i "t" (core table $t))
    (core func (canon array.new-table $a $t)))
  "destination array type must have immutable elements")

(assert_invalid
  (component
    (core type $a (array anyref))
    (core module $m (memory (export "mem") 1))
    (core instance $i (instantiate $m))
    (alias core export $i "mem" (core memory $mem))
    (core func (canon array.new-memory $a $mem)))
  "array element type `anyref` does not have a defined bit width")

(assert_invalid
  (component
    (core type $a (array i8))
    (core func (canon array.new-memory $a 0)))
  "unknown memory 0")

(assert_invalid
  (component
    (core type $a (array anyref))
    (core module $m (table (export "t") 1 funcref))
    (core instance $i (instantiate $m))
    (alias core export $i "t" (core table $t))
    (core func (canon array.new-table $a $t)))
  "table element type `funcref` is not a subtype of array element type `anyref`")

(assert_invalid
  (component
    (core type $a (array anyref))
    (core func (canon array.new-table $a 0)))
  "unknown table 0")
